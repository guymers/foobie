package zoobie

import zio.test.ZIOSpecDefault
import zio.test.ZTestLogger
import zio.test.assertTrue
import zoobie.stub.StubConnection

import java.sql.Connection
import java.sql.SQLException
import java.time.Duration
import java.util.Properties
import java.util.concurrent.Executor
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicInteger

object JdbcConnectionSpec extends ZIOSpecDefault {

  override val spec = suite("JdbcConnection")(
    suite("connect")(
      test("the default socket timeout applies only during connection creation") {
        val props = new Properties
        val connection = new StubConnection(_ => true)
        for {
          result <- JdbcConnection.connect(props, TimeUnit.MILLISECONDS) { p =>
            connection.setNetworkTimeout(ConnectionProxy.directExecutor, p.getProperty("socketTimeout").toInt)
            connection
          }
        } yield {
          assertTrue(props.getProperty("socketTimeout") == "30000") &&
          assertTrue(result.getNetworkTimeout == 0)
        }
      },
      test("an explicit socket timeout is preserved during and after connection creation") {
        val props = new Properties
        val _ = props.setProperty("socketTimeout", "7")
        for {
          result <- JdbcConnection.connect(props, TimeUnit.SECONDS) { p =>
            val connection = new StubConnection(_ => true)
            connection.setNetworkTimeout(ConnectionProxy.directExecutor, p.getProperty("socketTimeout").toInt * 1000)
            connection
          }
        } yield assertTrue(result.getNetworkTimeout == 7000)
      },
      test("a connection is closed if restoring its network timeout fails") {
        val connection = new StubConnection(_ => true) {
          override def setNetworkTimeout(executor: Executor, milliseconds: Int): Unit =
            throw new SQLException("cannot restore timeout")
        }
        for {
          result <- JdbcConnection.connect(new Properties, TimeUnit.SECONDS)(_ => connection).exit
        } yield {
          assertTrue(result.isFailure) &&
          assertTrue(connection.isClosed)
        }
      },
      test("a null connection from the driver fails") {
        @SuppressWarnings(Array("org.wartremover.warts.Null"))
        val noConnection: Connection = null
        val withTimeout = new Properties
        val _ = withTimeout.setProperty("socketTimeout", "7")
        for {
          withoutTimeout <- JdbcConnection.connect(new Properties, TimeUnit.SECONDS)(_ => noConnection).exit
          explicitTimeout <- JdbcConnection.connect(withTimeout, TimeUnit.SECONDS)(_ => noConnection).exit
        } yield {
          assertTrue(withoutTimeout.causeOption.flatMap(_.failureOption).exists(_.isInstanceOf[DatabaseError.Connection])) &&
          assertTrue(explicitTimeout.causeOption.flatMap(_.failureOption).exists(_.isInstanceOf[DatabaseError.Connection]))
        }
      },
    ),
    test("a network timeout is set on a connection before it is closed") {
      val during = new AtomicInteger(-1)
      lazy val connection: StubConnection = new StubConnection(_ => true) {
        override def close(): Unit = {
          during.set(connection.getNetworkTimeout)
          super.close()
        }
      }
      val unsupported = new StubConnection(_ => true) {
        override def setNetworkTimeout(executor: Executor, milliseconds: Int): Unit =
          throw new SQLException("not supported")
      }
      for {
        _ <- JdbcConnection.close(connection)
        // the close goes ahead without the timeout
        _ <- JdbcConnection.close(unsupported)
        logged <- ZTestLogger.logOutput
      } yield {
        assertTrue(during.get == 15000) &&
        assertTrue(connection.isClosed) &&
        assertTrue(unsupported.isClosed) &&
        assertTrue(!logged.exists(_.message() == "Could not close connection"))
      }
    },
    test("durations are rounded up and capped when converted to JDBC timeouts") {
      def t(d: Duration) = (
        JdbcConnection.timeout(d, TimeUnit.SECONDS),
        JdbcConnection.timeout(d, TimeUnit.MILLISECONDS),
      )

      assertTrue(t(Duration.ZERO) == ((0, 0))) &&
      assertTrue(t(Duration.ofMillis(-5)) == ((0, 0))) &&
      assertTrue(t(Duration.ofSeconds(-5)) == ((0, 0))) &&
      assertTrue(t(Duration.ofNanos(1)) == ((1, 1))) &&
      assertTrue(t(Duration.ofMillis(200)) == ((1, 200))) &&
      assertTrue(t(Duration.ofMillis(1500)) == ((2, 1500))) &&
      assertTrue(t(Duration.ofSeconds(Int.MaxValue.toLong / 1000 + 1)) == ((Int.MaxValue / 1000 + 1, Int.MaxValue))) &&
      assertTrue(t(Duration.ofSeconds(Long.MaxValue)) == ((Int.MaxValue, Int.MaxValue)))
    },
  )
}
