package zoobie

import zio.Exit
import zio.FiberId
import zio.Promise
import zio.Ref
import zio.Runtime
import zio.Scope
import zio.Trace
import zio.Unsafe
import zio.ZIO
import zio.durationInt
import zio.metrics.Metric.GaugeSyntax

import java.sql.Connection
import java.time.Duration
import java.util.concurrent.TimeUnit
import scala.collection.immutable.TreeMap

trait ConnectionPool {

  /**
   * Borrows a connection until the current scope closes. Use the connection and
   * any statements or result sets it creates only within that scope.
   *
   * Queued requests receive connections in arrival order. If all connections
   * are in use and the queue is full, checkout fails with
   * [[DatabaseError.Connection.Rejected]]. Closing the pool's scope shuts it
   * down, interrupting queued requests; subsequent requests fail with
   * [[DatabaseError.Connection.Closed]].
   */
  def get(implicit trace: Trace): ZIO[Scope, DatabaseError.Connection, Connection]
}
object ConnectionPool {

  /**
   * Creates an on-demand connection pool that shuts down when its scope closes.
   *
   * `create` is run uninterruptibly so abandoned checkouts cannot leak opened
   * connections; configure driver timeouts so it cannot hang. Failed creations
   * return the error to the caller and exponentially back off new attempts
   * while idle connections remain available.
   *
   * Closing the scope closes idle connections and waits up to 30 seconds for
   * active checkouts to finish, still closing any connections returned later.
   */
  def create(
    create: ZIO[Any, DatabaseError.Connection, Connection],
    config: ConnectionPoolConfig,
  )(implicit trace: Trace): ZIO[Scope, Nothing, ConnectionPool] = for {
    _ <- ZIO.unit
    errors = config.errors
    _ <- ZIO.die(new IllegalArgumentException(errors.mkString(", "))).when(errors.nonEmpty)
    state <- Ref.make[PoolState](PoolState.empty)
    runtime <- ZIO.runtime[Any]
    clock <- ZIO.clock
    pool = new Pool(create, config, state, runtime, clock)
    _ <- ZIO.addFinalizer(pool.shutdown)
    _ <- pool.sweep.interruptible.forkScoped
  } yield pool

  /**
   * A slot covers validation, creation, use, and check-in. Idle connections and
   * queued waiters hold no slots. Reusing the most recently returned connection
   * first lets the others expire when demand drops.
   */
  private final class Pool(
    create: ZIO[Any, DatabaseError.Connection, Connection],
    config: ConnectionPoolConfig,
    state: Ref[PoolState],
    runtime: Runtime[Any],
    clock: zio.Clock,
  ) extends ConnectionPool {

    private val waiting = ConnectionPoolMetrics.waiting(config.name)
    private val inUse = ConnectionPoolMetrics.inUse(config.name)
    private val creating = ConnectionPoolMetrics.creating(config.name)
    private val created = ConnectionPoolMetrics.created(config.name)
    private val invalidated = ConnectionPoolMetrics.invalidated(config.name)

    private val validationTimeoutSeconds = JdbcConnection.timeout(config.validationTimeout, TimeUnit.SECONDS)
    private val resetTimeoutMillis = JdbcConnection.timeout(config.validationTimeout, TimeUnit.MILLISECONDS)

    private val maxLifetimeNanos = config.maxConnectionLifetime.toNanos

    def shutdown(implicit trace: Trace): ZIO[Any, Nothing, Unit] = Promise.make[Nothing, Unit].flatMap { drained =>
      def awaitDrain(done: Promise[Nothing, Unit]) = ZIO.unlessZIO(done.isDone) {
        for {
          settled <- Promise.make[Nothing, Boolean]
          // Race draining against the timeout in detached fibers so shutdown
          // stays uninterruptible while still cancelling the losing wait.
          watcher <- forkOnPool((done.await *> settled.succeed(true)).interruptible)
          timer <- forkOnPool((ZIO.sleep(JdbcConnection.LoginTimeout) *> settled.succeed(false)).interruptible)
          finished <- settled.await.ensuring(watcher.interruptFork *> timer.interruptFork)
          _ <- ZIO.logWarning(s"Timed out waiting for connection pool ${config.name} to drain").unless(finished)
        } yield ()
      }.unit

      transition {
        case open: PoolState.Open =>
          val remaining = open.held
          val closeAll = drained.succeed(()).when(remaining == 0) *>
            ZIO.foreachDiscard(open.waiters.values)(_.interrupt) *>
            ZIO.foreachParDiscard(open.idle)(idle => close(idle.c)) *>
            awaitDrain(drained)
          (closeAll, PoolState.Closed(remaining, drained))
        case closed: PoolState.Closed => (awaitDrain(closed.drained), closed)
      }
    }.uninterruptible

    override def get(implicit trace: Trace) = ZIO.uninterruptibleMask { restore =>
      for {
        c <- acquireConnection(restore)
        _ <- inUse.increment
        proxy = new ConnectionProxy(c.connection, resetTimeoutMillis)
        _ <- ZIO.addFinalizerExit(checkin(c, proxy, _))
      } yield proxy
    }

    /**
     * Acquires a connection using a slot the caller already holds. Skips
     * expired or invalid connections without losing queue position.
     */
    @SuppressWarnings(Array("org.wartremover.warts.Recursion"))
    private def takeConnection(restore: Restore, waiterId: Option[Long], probe: Option[Backoff])(implicit trace: Trace) = {
      clock.nanoTime.flatMap { now =>
        transition {
          case pool: PoolState.Open => takeFrom(pool, now, restore, waiterId, probe)
          case closed: PoolState.Closed => (releaseSlot *> ZIO.fail(DatabaseError.Connection.Closed()), closed)
        }
      }
    }

    private def takeFrom(
      pool: PoolState.Open,
      now: Long,
      restore: Restore,
      waiterId: Option[Long],
      probe: Option[Backoff] = None,
    )(implicit trace: Trace): (Checkout, PoolState.Open) = pool.idle match {
      case idle :: rest => (takeIdle(idle, now, restore, waiterId), pool.restoreProbe(probe).copy(idle = rest))
      case Nil =>
        probe.filter(pool.hasBackoff) match {
          case Some(attempt) => (connect(restore, probe = Some(attempt)), pool)
          case None =>
            pool.backoff match {
              case None => (connect(restore), pool)
              case Some(b) if b.ready =>
                val attempt = b.retrying
                (connect(restore, probe = Some(attempt)), pool.copy(backoff = Some(attempt)))
              case Some(_) => enqueue(pool.copy(held = pool.held - 1), restore, waiterId)
            }
        }
    }

    private def takeIdle(
      idle: Idle,
      now: Long,
      restore: Restore,
      waiterId: Option[Long],
    )(implicit trace: Trace): Checkout = {
      def discard = discardInBackground(idle.c) *> takeConnection(restore, waiterId, probe = None)

      if (idle.c.expired(now)) discard
      else if (idle.withinBypassWindow(now)) Exit.succeed(idle.c)
      else validateCheckout(idle.c, restore).flatMap {
        case true => Exit.succeed(idle.c)
        case false => discard
      }
    }

    /**
     * Lets the caller stop waiting for validation. On cancellation, a cleanup
     * fiber waits for JDBC to finish before returning or discarding the
     * connection and releasing the slot.
     */
    private def validateCheckout(c: ConnectionWrapper, restore: Restore)(implicit trace: Trace) = {
      // The connection may expire while the driver is checking it.
      val check = validate(c) && withinLifetime(c)
      forkOnPool(check.uninterruptible).flatMap { checking =>
        // Avoid `join`, which would inherit FiberRefs (such as Scope) from the pool runtime.
        val result = checking.await.unexit
        restore(result).onInterrupt {
          forkOnPool(result.flatMap(valid => if (valid) returnConnection(c) else discardInBackground(c) *> releaseSlot).uninterruptible).unit
        }
      }
    }

    private def validate(c: ConnectionWrapper)(implicit trace: Trace) = {
      ZIO.attemptBlocking(c.connection.isValid(validationTimeoutSeconds)).catchAllCause {
        cause => ZIO.logWarningCause("Could not validate connection", cause).as(false)
      }
    }

    private def acquireConnection(restore: Restore)(implicit trace: Trace) = {
      clock.nanoTime.flatMap { now =>
        def counted(effect: Checkout) =
          waiting.increment *> effect.ensuring(waiting.decrement)

        transition {
          case open: PoolState.Open if open.canAcquire(config.size) =>
            open.idle match {
              case idle :: rest if !idle.c.expired(now) && idle.withinBypassWindow(now) =>
                (Exit.succeed(idle.c), open.copy(idle = rest, held = open.held + 1))
              case _ =>
                val (effect, next) = takeFrom(open.copy(held = open.held + 1), now, restore, waiterId = None)
                (counted(effect), next)
            }
          case open: PoolState.Open if open.canEnqueue(config.size, config.queueSize) =>
            val (effect, next) = enqueue(open, restore)
            (counted(effect), next)
          case open: PoolState.Open => (ZIO.fail(DatabaseError.Connection.Rejected(config.queueSize)), open)
          case closed: PoolState.Closed => (ZIO.fail(DatabaseError.Connection.Closed()), closed)
        }
      }
    }

    private def enqueue(
      pool: PoolState.Open,
      restore: Restore,
      existingId: Option[Long] = None,
    )(implicit trace: Trace): (Checkout, PoolState.Open) = {
      val id = existingId.getOrElse(pool.nextWaiter)
      val nextWaiter = if (existingId.isDefined) pool.nextWaiter else id + 1
      val waiter = newPromise[Handoff]()
      val queued = pool.copy(waiters = pool.waiters.updated(id, waiter), nextWaiter = nextWaiter)
      (awaitSlot(id, waiter, restore), queued)
    }

    private def scheduleBackoff(pending: Backoff)(implicit trace: Trace): ZIO[Any, Nothing, Unit] = {
      val wake = transition {
        // A successful creation or a later failure may have superseded this timer.
        case open: PoolState.Open if open.hasBackoff(pending) =>
          open.dequeue match {
            case Some((waiter, next)) if open.held < config.size =>
              val attempt = pending.retrying
              (waiter.succeed(Handoff.Probe(attempt)).unit, next.copy(backoff = Some(attempt), held = open.held + 1))
            case _ => (ZIO.unit, open.copy(backoff = Some(pending.enable)))
          }
        case other => (ZIO.unit, other)
      }
      forkOnPool((ZIO.sleep(pending.delay) *> wake).interruptible).unit
    }

    private def awaitSlot(
      id: Long,
      waiter: Waiter,
      restore: Restore,
    )(implicit trace: Trace): Checkout = {
      restore(waiter.await).onInterrupt(leaveQueue(id, waiter)).flatMap {
        case Handoff.Reserved(idle) => clock.nanoTime.flatMap(takeIdle(idle, _, restore, Some(id)))
        case Handoff.Slot => takeConnection(restore, Some(id), probe = None)
        case Handoff.Probe(attempt) => takeConnection(restore, Some(id), probe = Some(attempt))
      }
    }

    private def leaveQueue(id: Long, waiter: Waiter)(implicit trace: Trace) = transition {
      case open: PoolState.Open if open.waiters.contains(id) =>
        (ZIO.unit, open.copy(waiters = open.waiters.removed(id)))
      // Both handoff and shutdown remove the waiter before signaling it.
      case other =>
        val settle = waiter.await.exit.flatMap {
          case Exit.Success(Handoff.Reserved(idle)) => returnIdle(idle)
          case Exit.Success(Handoff.Slot) => releaseSlot
          case Exit.Success(Handoff.Probe(attempt)) => release(Some(attempt))
          case Exit.Failure(_) => ZIO.unit
        }
        (settle, other)
    }

    private def releaseSlot(implicit trace: Trace) = release(probe = None)

    private def release(probe: Option[Backoff])(implicit trace: Trace) = transition {
      case open: PoolState.Open =>
        val restored = open.restoreProbe(probe)
        (restored.dequeue, restored.backoff) match {
          case (Some((waiter, next)), None) => (waiter.succeed(Handoff.Slot).unit, next)
          case (Some((waiter, next)), Some(b)) if b.ready =>
            val attempt = b.retrying
            (waiter.succeed(Handoff.Probe(attempt)).unit, next.copy(backoff = Some(attempt)))
          case _ => (ZIO.unit, restored.copy(held = restored.held - 1))
        }
      case closed: PoolState.Closed =>
        (closed.drained.succeed(()).when(closed.remaining == 1).unit, closed.copy(remaining = closed.remaining - 1))
    }

    /**
     * Starts closing the connection without reserving a slot for the close. The
     * database may briefly see more than `size` connections as replacements
     * open.
     */
    private def discardInBackground(c: ConnectionWrapper)(implicit trace: Trace) = {
      invalidated.increment *> forkOnPool(close(c).uninterruptible).unit
    }

    private[ConnectionPool] def sweep(implicit trace: Trace): ZIO[Any, Nothing, Unit] = {
      sweepOnce.repeatWhile(identity).unit
    }

    private def sweepOnce(implicit trace: Trace) = clock.nanoTime.flatMap { now =>
      transition {
        case open: PoolState.Open =>
          val (expired, live) = open.idle.partition(_.c.expired(now))
          // Start closing every connection removed from the idle stack before
          // allowing shutdown to interrupt the sweep.
          val next = ZIO.foreachDiscard(expired)(idle => discardInBackground(idle.c)) *> ZIO.sleep(sweepInterval).interruptible
          (next.as(true), if (expired.isEmpty) open else open.copy(idle = live))
        case closed: PoolState.Closed => (Exit.succeed(false), closed)
      }
    }.uninterruptible

    /**
     * Starts creation in a separate fiber. If the caller stops waiting, the
     * pool takes responsibility for the result and the slot.
     */
    private def connect(restore: Restore, probe: Option[Backoff] = None)(implicit trace: Trace): Checkout = for {
      creator <- forkOnPool(open(probe).uninterruptible)
      // Await the Exit so an interruption from create itself goes through
      // releaseSlot below. Only caller cancellation needs settleAttempt.
      result <- restore(creator.await).onInterrupt {
        creator.poll.flatMap {
          case Some(exit) => settleAttempt(exit)
          case None => forkOnPool(creator.await.flatMap(settleAttempt).uninterruptible).unit
        }
      }
      connection <- result.onError(_ => releaseSlot)
    } yield connection

    private def settleAttempt(exit: Exit[DatabaseError.Connection, ConnectionWrapper])(implicit trace: Trace) = {
      exit.foldCauseZIO(
        cause => ZIO.logWarningCause("Could not create connection", cause).unless(cause.isInterruptedOnly) *> releaseSlot,
        returnConnection,
      )
    }

    private def reusable(c: ConnectionWrapper, proxy: ConnectionProxy, failed: Boolean)(implicit trace: Trace): ZIO[Any, Nothing, Boolean] = {
      if (failed && config.alwaysInvalidateOnFailure) Exit.succeed(false)
      else withinLifetime(c) && JdbcConnection.reset(proxy) && (if (failed) validate(c) else Exit.succeed(true))
    }

    private def checkin(c: ConnectionWrapper, proxy: ConnectionProxy, exit: Exit[Any, Any])(implicit trace: Trace) = {
      state.get.flatMap {
        case _: PoolState.Closed => ZIO.succeed(proxy.discard()) *> close(c) *> inUse.decrement *> releaseSlot
        case _: PoolState.Open =>
          reusable(c, proxy, exit.isFailure).flatMap { reuse =>
            if (reuse) inUse.decrement *> returnConnection(c)
            else ZIO.succeed(proxy.discard()) *> discardInBackground(c) *> inUse.decrement *> releaseSlot
          }
      }
    }

    /**
     * Hands the connection directly to the oldest queued waiter, or returns it
     * to the idle stack and releases its slot. If shutdown has begun, closes
     * the connection before releasing the slot.
     */
    private def returnConnection(c: ConnectionWrapper)(implicit trace: Trace): ZIO[Any, Nothing, Unit] = {
      clock.nanoTime.flatMap(now => returnIdle(Idle(c, now)))
    }

    private def returnIdle(idle: Idle)(implicit trace: Trace): ZIO[Any, Nothing, Unit] = transition {
      case pool: PoolState.Open =>
        pool.dequeue match {
          case Some((waiter, next)) => (waiter.succeed(Handoff.Reserved(idle)).unit, next)
          case None =>
            (ZIO.unit, pool.copy(idle = idle :: pool.idle, held = pool.held - 1))
        }
      case closed: PoolState.Closed => (close(idle.c) *> releaseSlot, closed)
    }

    /**
     * Concurrent failures share one backoff delay. Only the active probe can
     * extend it, including if the probe itself is interrupted.
     */
    private def creationFinished(exit: Exit[DatabaseError.Connection, Connection], probe: Option[Backoff])(implicit trace: Trace) = {
      def backoff(update: PoolState.Open => Boolean) = transition {
        case pool: PoolState.Open if update(pool) =>
          val pending = Backoff.afterFailure(pool.backoff)
          (scheduleBackoff(pending), pool.copy(backoff = Some(pending)))
        case other => (ZIO.unit, other)
      }

      def ownsBackoff(pool: PoolState.Open) = probe.exists(pool.hasBackoff)

      exit match {
        case Exit.Success(_) =>
          transition {
            case pool: PoolState.Open if pool.backoff.isDefined =>
              val free = (config.size - pool.held).max(0)
              val (woken, remaining) = pool.waiters.splitAt(free)
              val wake = ZIO.foreachDiscard(woken.values)(_.succeed(Handoff.Slot))
              (wake, pool.copy(backoff = None, held = pool.held + woken.size, waiters = remaining))
            case other => (ZIO.unit, other)
          }
        case Exit.Failure(cause) if !cause.isInterruptedOnly => backoff(pool => pool.backoff.isEmpty || ownsBackoff(pool))
        case Exit.Failure(_) if probe.isDefined => backoff(ownsBackoff)
        case Exit.Failure(_) => ZIO.unit
      }
    }

    private def open(probe: Option[Backoff])(implicit trace: Trace) = creating.increment *> (for {
      connection <- create.onExit(creationFinished(_, probe))
      acquired <- clock.nanoTime
      variance <- zio.Random.nextDoubleBetween(0.9, 1.0)
      c = new ConnectionWrapper(connection, acquired + (maxLifetimeNanos * variance).toLong)
      _ <- created.increment
    } yield c).ensuring(creating.decrement)

    private def close(c: ConnectionWrapper)(implicit trace: Trace) = JdbcConnection.close(c.connection)

    private def withinLifetime(c: ConnectionWrapper)(implicit trace: Trace) = clock.nanoTime.map(!c.expired(_))

    private def transition[E, A](f: PoolState => (ZIO[Any, E, A], PoolState))(implicit trace: Trace) = state.modify(f).flatten

    private def forkOnPool[E, A](effect: ZIO[Any, E, A])(implicit trace: Trace): ZIO[Any, Nothing, zio.Fiber.Runtime[E, A]] =
      ZIO.succeed(Unsafe.unsafe(implicit u => runtime.unsafe.fork(effect)))

    private def newPromise[A](): Promise[Nothing, A] = Unsafe.unsafe(implicit u => Promise.unsafe.make[Nothing, A](FiberId.None))
  }

  private type Waiter = Promise[Nothing, Handoff]
  private type Checkout = ZIO[Any, DatabaseError.Connection, ConnectionWrapper]
  private type Restore = ZIO.InterruptibilityRestorer

  private sealed trait Handoff
  private object Handoff {
    final case class Reserved(idle: Idle) extends Handoff
    case object Slot extends Handoff
    final case class Probe(attempt: Backoff) extends Handoff
  }

  private val sweepInterval = 30.seconds
  private val validationBypassNanos = 500.milliseconds.toNanos

  private final case class Idle(c: ConnectionWrapper, since: Long) {
    def withinBypassWindow(now: Long): Boolean = now - since <= validationBypassNanos
  }

  /**
   * The timer enables one probe; claiming it clears `ready`. Compared by
   * reference (`eq`), so each transition allocates a fresh instance.
   */
  private final case class Backoff(delay: Duration, ready: Boolean) {
    def enable: Backoff = copy(ready = true)
    def retrying: Backoff = copy(ready = false)
  }
  private object Backoff {
    private val initialDelay = 10.milliseconds
    private val maxDelay = 5.seconds

    def afterFailure(previous: Option[Backoff]): Backoff = {
      val delay = previous.fold(initialDelay)(b => Ordering[Duration].min(b.delay.multipliedBy(2), maxDelay))
      Backoff(delay, ready = false)
    }
  }

  private sealed trait PoolState
  private object PoolState {

    final case class Open(
      idle: List[Idle],
      backoff: Option[Backoff],
      held: Int,
      // Arrival IDs preserve FIFO order and let cancellation remove a waiter without scanning the queue.
      waiters: TreeMap[Long, Waiter],
      nextWaiter: Long,
    ) extends PoolState {
      def canAcquire(size: Int): Boolean = held < size && waiters.isEmpty

      /**
       * During backoff, queued requests may also occupy unused pool capacity.
       */
      def canEnqueue(size: Int, queueSize: Int): Boolean = held.toLong + waiters.size < size.toLong + queueSize

      def hasBackoff(b: Backoff): Boolean = backoff.exists(_ eq b)

      def restoreProbe(probe: Option[Backoff]): Open = {
        probe.filter(hasBackoff).fold(this)(b => copy(backoff = Some(b.enable)))
      }

      def dequeue: Option[(Waiter, Open)] = {
        waiters.headOption.map { case (id, waiter) => (waiter, copy(waiters = waiters.removed(id))) }
      }
    }

    /** The pool completes `drained` when no slots remain in use. */
    final case class Closed(remaining: Int, drained: Promise[Nothing, Unit]) extends PoolState

    val empty: PoolState = Open(Nil, None, held = 0, waiters = TreeMap.empty, nextWaiter = 0L)
  }

  private final class ConnectionWrapper(
    val connection: Connection,
    val expiresAt: Long,
  ) {
    def expired(now: Long): Boolean = {
      // Compare the difference because nanoTime can wrap around.
      expiresAt - now <= 0
    }
  }
}
