package zoobie

import zio.metrics.Metric
import zio.metrics.MetricLabel

private[zoobie] object ConnectionPoolMetrics {

  /**
   * Counts pending checkouts, including requests that already hold a slot while
   * waiting for backoff, validation or creation.
   */
  def waiting(pool: String) =
    Metric.gauge("zoobie_connections_waiting").tagged(MetricLabel("pool", pool))

  def inUse(pool: String) =
    Metric.gauge("zoobie_connections_in_use").tagged(MetricLabel("pool", pool))

  /**
   * Counts creation attempts in progress even after their callers stop waiting.
   */
  def creating(pool: String) =
    Metric.gauge("zoobie_connections_creating").tagged(MetricLabel("pool", pool))

  def created(pool: String) =
    Metric.counter("zoobie_connections_created").tagged(MetricLabel("pool", pool))

  def invalidated(pool: String) =
    Metric.counter("zoobie_connections_invalidated").tagged(MetricLabel("pool", pool))
}
