package zoobie

import java.time.Duration

/**
 * @param name
 *   name of the pool, used as the `pool` label on pool metrics.
 * @param size
 *   maximum number of connections in the pool; must be positive. Connections
 *   are created on demand. In-flight creation attempts count toward this limit
 *   until they finish (even if the caller stops waiting), so creation must not
 *   hang. Connections being closed in the background do not count.
 * @param queueSize
 *   maximum number of requests that may wait for a connection before new
 *   requests fail with [[DatabaseError.Connection.Rejected]]; must not be
 *   negative. Zero rejects requests immediately when all connections are in use
 *   or being created.
 * @param maxConnectionLifetime
 *   maximum lifetime of a connection in the pool; must be positive and at most
 *   365 days. Each connection gets a random lifetime of 90-100% of this value
 *   to avoid them all expiring together. Expired idle connections are never
 *   handed out and are closed by a background sweep every 30 seconds; an
 *   expired connection in use is closed when returned.
 * @param validationTimeout
 *   timeout for resetting a connection when returned to the pool (in
 *   milliseconds, rounded up) and for validating it after a failure or on
 *   checkout after more than 500 ms idle (in seconds, rounded up). A connection
 *   that fails to reset or validate in time is discarded. Zero or negative
 *   means validation has no timeout and reset uses the connection's existing
 *   network timeout.
 * @param alwaysInvalidateOnFailure
 *   if `true`, always discard a connection when a checkout ends in failure
 *   (error, defect, or interruption), instead of resetting and validating it
 *   for reuse.
 */
final case class ConnectionPoolConfig(
  name: String,
  size: Int,
  queueSize: Int,
  maxConnectionLifetime: Duration,
  validationTimeout: Duration,
  alwaysInvalidateOnFailure: Boolean,
) {

  private[zoobie] def errors: List[String] = List(
    Option.when(size <= 0)(s"pool size must be positive, was ${size.toString}"),
    Option.when(queueSize < 0)(s"queue size must not be negative, was ${queueSize.toString}"),
    Option.when(maxConnectionLifetime.isNegative || maxConnectionLifetime.isZero)(
      s"max connection lifetime must be positive, was ${maxConnectionLifetime.toString}",
    ),
    Option.when(maxConnectionLifetime.compareTo(Duration.ofDays(365)) > 0)(
      s"max connection lifetime must not be more than 365 days, was ${maxConnectionLifetime.toString}",
    ),
  ).flatten
}
