package zoobie

import zio.Trace
import zio.ZIO
import zio.durationInt

import java.sql.Connection
import java.sql.SQLException
import java.time.Duration
import java.util.Properties
import java.util.concurrent.TimeUnit
import scala.util.control.NonFatal

private[zoobie] object JdbcConnection {

  val LoginTimeout = 30.seconds

  /**
   * Opens a connection using the supplied `socketTimeout`. If absent, limits
   * each socket read during setup to 30 seconds, then restores unlimited reads.
   * If restoring the timeout fails, closes the connection and reports the
   * error.
   *
   * Supply fresh `properties` for each attempt. This method adds the temporary
   * timeout directly to them using the driver's `socketTimeoutUnit`.
   */
  def connect[C <: Connection](
    properties: => Properties,
    socketTimeoutUnit: TimeUnit,
  )(open: Properties => C)(implicit trace: Trace): ZIO[Any, DatabaseError.Connection, C] =
    ZIO.attemptBlocking {
      val props = properties
      val temporary = !props.containsKey("socketTimeout")
      if (temporary) {
        val _ = props.setProperty("socketTimeout", socketTimeoutUnit.convert(LoginTimeout).toString)
      }
      (Option(open(props)), temporary)
    }.flatMap {
      case (None, _) => ZIO.fail(new SQLException("JDBC driver returned null connection"))
      case (Some(connection), true) =>
        ZIO.attemptBlocking(connection.setNetworkTimeout(ConnectionProxy.directExecutor, 0))
          .onError(_ => close(connection)).as(connection)
      case (Some(connection), false) => ZIO.succeed(connection)
    }.mapError(DatabaseError.Connection(_))

  /**
   * Closes the checkout proxy and returns whether the pool can reuse the
   * underlying connection. Logs any reset failure.
   */
  def reset(proxy: ConnectionProxy)(implicit trace: Trace): ZIO[Any, Nothing, Boolean] = {
    logFailure("reset connection")(ZIO.attemptBlocking(proxy.close())) *> ZIO.succeed(proxy.reusable)
  }

  private val closeTimeout = 15.seconds

  /**
   * Attempts to set a 15-second network timeout before closing the connection.
   * Proceeds with the close even if setting the timeout fails and logs any
   * failure to close.
   */
  def close(connection: Connection)(implicit trace: Trace): ZIO[Any, Nothing, Unit] = {
    logFailure("close connection")(ZIO.attemptBlocking {
      try {
        if (!connection.isClosed) {
          connection.setNetworkTimeout(ConnectionProxy.directExecutor, closeTimeout.toMillis.toInt)
        }
      } catch {
        case NonFatal(_) => ()
      }
      connection.close()
    })
  }

  private def logFailure(action: String)(effect: ZIO[Any, Throwable, Any])(implicit trace: Trace): ZIO[Any, Nothing, Unit] = {
    effect.unit.catchAllCause(ZIO.logWarningCause(s"Could not $action", _))
  }

  /**
   * Converts a duration to whole JDBC timeout units, rounding up and capping at
   * `Int.MaxValue`. Zero and negative durations become zero (no timeout).
   */
  def timeout(duration: Duration, unit: TimeUnit): Int = {
    if (duration.isNegative) {
      0
    } else {
      val whole = unit.convert(duration).min(Int.MaxValue.toLong)
      val partial = whole < Int.MaxValue && duration.compareTo(Duration.of(whole, unit.toChronoUnit)) > 0
      (if (partial) whole + 1 else whole).toInt
    }
  }
}
