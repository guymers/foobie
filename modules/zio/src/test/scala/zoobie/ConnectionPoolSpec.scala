package zoobie

import zio.Chunk
import zio.Exit
import zio.Fiber
import zio.FiberRef
import zio.LogLevel
import zio.Promise
import zio.Ref
import zio.Schedule
import zio.Scope
import zio.Trace
import zio.ZEnvironment
import zio.ZIO
import zio.durationInt
import zio.test.Live
import zio.test.TestAspect
import zio.test.TestClock
import zio.test.ZIOSpecDefault
import zio.test.ZTestLogger
import zio.test.assertTrue
import zoobie.stub.StubConnection

import java.sql.Connection
import java.sql.SQLException
import java.sql.SQLTransientConnectionException
import java.time.Duration
import java.time.Instant
import java.time.ZoneId
import java.time.temporal.ChronoUnit
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.CountDownLatch
import java.util.concurrent.Executor
import java.util.concurrent.Executors
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicInteger
import java.util.concurrent.atomic.AtomicLong
import java.util.concurrent.atomic.AtomicReference

object ConnectionPoolSpec extends ZIOSpecDefault {

  private val config = ConnectionPoolConfig(
    name = "pool",
    size = 5,
    queueSize = 3,
    maxConnectionLifetime = 60.seconds,
    validationTimeout = 10.seconds,
    alwaysInvalidateOnFailure = false,
  )

  override val spec = suite("ConnectionPool")(
    suite("connection creation failures")(
      test("a failure to create a connection is returned to the request") {
        for {
          failing <- Ref.make(true)
          error = DatabaseError.Connection.Transient(new SQLTransientConnectionException)
          create = failing.get.flatMap { fail =>
            if (fail) {
              ZIO.fail(error)
            } else {
              ZIO.succeed(new StubConnection(_ => true))
            }
          }
          results <- ZIO.scoped[Any](for {
            pool <- ConnectionPool.create(create, config)
            failed <- ZIO.scoped[Any] { pool.get }.either
            _ <- failing.set(false)
            _ <- TestClock.adjust(10.millis)
            recovered <- ZIO.scoped[Any](pool.get).either
          } yield (failed, recovered))
          logged <- ZTestLogger.logOutput
        } yield {
          val (failed, recovered) = results
          assertTrue(failed == Left(error)) &&
          assertTrue(recovered.isRight) &&
          assertTrue(!logged.exists(_.message() == "Could not create connection"))
        }
      },
      test("a failure to create a connection releases pool capacity") {
        for {
          attempts <- Ref.make(0)
          create = attempts.updateAndGet(_ + 1).flatMap { i =>
            if (i <= 2) {
              ZIO.fail(DatabaseError.Connection.Transient(new SQLTransientConnectionException))
            } else {
              ZIO.succeed(new StubConnection(_ => true))
            }
          }
          pool <- ConnectionPool.create(create, config.copy(size = 1))
          retry <- ZIO.scoped[Any] {
            pool.get.retry(Schedule.recurWhile[DatabaseError.Connection] {
              case _: DatabaseError.Connection.Transient => true
              case _ => false
            })
          }.either.fork
          _ <- sleepingFor(10.millis) *> TestClock.adjust(10.millis)
          _ <- sleepingFor(20.millis) *> TestClock.adjust(20.millis)
          result <- retry.join
          numAttempts <- attempts.get
        } yield {
          assertTrue(result.isRight) &&
          assertTrue(numAttempts == 3)
        }
      },
      test("a defect while creating a connection releases pool capacity") {
        val defect = new RuntimeException("boom")
        for {
          attempts <- Ref.make(0)
          create = attempts.updateAndGet(_ + 1).flatMap { i =>
            if (i == 1) ZIO.die(defect)
            else ZIO.succeed(new StubConnection(_ => true))
          }
          pool <- ConnectionPool.create(create, config.copy(size = 1))
          failed <- ZIO.scoped[Any](pool.get).exit
          _ <- TestClock.adjust(10.millis)
          recovered <- ZIO.scoped[Any](pool.get).exit
          numAttempts <- attempts.get
          logged <- ZTestLogger.logOutput
        } yield {
          assertTrue(failed.causeOption.flatMap(_.dieOption).contains(defect)) &&
          assertTrue(recovered.isSuccess) &&
          assertTrue(numAttempts == 2) &&
          assertTrue(!logged.exists(_.message() == "Could not create connection"))
        }
      },
    ),
    suite("creation backoff")(
      test("delays double up to five seconds and a successful creation resets the delay") {
        val error = DatabaseError.Connection.Transient(new SQLTransientConnectionException)
        val delays = List(10, 20, 40, 80, 160, 320, 640, 1280, 2560, 5000, 5000)
        for {
          attempts <- Ref.make(0)
          create = attempts.updateAndGet(_ + 1).flatMap { n =>
            if (n == delays.size + 1 || n == delays.size + 3) ZIO.succeed(new StubConnection(_ => true))
            else ZIO.fail(error)
          }
          pool <- ConnectionPool.create(create, config.copy(size = 2))
          first <- pool.get.exit
          results <- ZIO.foreach(delays) { millis =>
            for {
              request <- pool.get.exit.fork
              _ <- sleepingFor(millis.millis)
              _ <- TestClock.adjust(millis.millis)
              result <- request.join
            } yield result
          }
          failed <- pool.get.exit
          next <- pool.get.exit.fork
          _ <- sleepingFor(10.millis) *> TestClock.adjust(10.millis)
          recovered <- next.join
        } yield {
          assertTrue(first == Exit.fail(error)) &&
          assertTrue(results.init.forall(_ == Exit.fail(error))) &&
          assertTrue(results.lastOption.exists(_.isSuccess)) &&
          assertTrue(failed == Exit.fail(error)) &&
          assertTrue(recovered.isSuccess)
        }
      },
      test("backoff elapses without waiters and recovery waits for demand") {
        for {
          attempts <- Ref.make(0)
          create = attempts.updateAndGet(_ + 1).flatMap {
            case 1 => ZIO.fail(DatabaseError.Connection.Transient(new SQLTransientConnectionException))
            case _ => ZIO.succeed(new StubConnection(_ => true))
          }
          pool <- ConnectionPool.create(create, config.copy(size = 1, queueSize = 0))
          _ <- pool.get.exit
          _ <- sleepingFor(10.millis) *> TestClock.adjust(10.millis)
          before <- attempts.get
          _ <- pool.get
          after <- attempts.get
        } yield {
          assertTrue(before == 1) &&
          assertTrue(after == 2)
        }
      },
      test("concurrent creation failures start a single 10 ms delay") {
        for {
          started <- Promise.make[Nothing, Unit]
          attempts <- Ref.make(0)
          create = attempts.updateAndGet(_ + 1).flatMap { n =>
            if (n <= 3) started.succeed(()).when(n == 3) *> started.await *>
              ZIO.fail(DatabaseError.Connection.Transient(new SQLTransientConnectionException))
            else ZIO.succeed(new StubConnection(_ => true))
          }
          pool <- ConnectionPool.create(create, config.copy(size = 3))
          _ <- ZIO.foreachParDiscard(List(1, 2, 3))(_ => pool.get.exit)
          next <- pool.get.fork
          _ <- sleepingFor(10.millis) *> TestClock.adjust(10.millis)
          recovered <- next.await
        } yield assertTrue(recovered.isSuccess)
      },
      test("only one request probes after a failure and success wakes the others") {
        for {
          attempts <- Ref.make(0)
          proceed <- Promise.make[Nothing, Unit]
          probing <- Promise.make[Nothing, Unit]
          create = attempts.updateAndGet(_ + 1).flatMap {
            case 1 => ZIO.fail(DatabaseError.Connection.Transient(new SQLTransientConnectionException))
            case 2 => probing.succeed(()) *> proceed.await.as(new StubConnection(_ => true))
            case _ => ZIO.succeed(new StubConnection(_ => true))
          }
          pool <- ConnectionPool.create(create, config.copy(size = 3))
          _ <- pool.get.exit
          requests <- ZIO.foreach(List(1, 2, 3))(_ => pool.get.fork)
          _ <- sleepingFor(10.millis) *> TestClock.adjust(10.millis)
          _ <- probing.await
          _ <- TestClock.adjust(5.seconds)
          during <- attempts.get
          _ <- proceed.succeed(())
          _ <- ZIO.foreachDiscard(requests)(_.join)
          total <- attempts.get
        } yield {
          assertTrue(during == 2) &&
          assertTrue(total == 4)
        }
      },
      test("backoff is interruptible and a returned connection bypasses it") {
        val name = "backoff-interrupt"
        for {
          attempts <- Ref.make(0)
          first = new StubConnection(_ => true)
          create = attempts.updateAndGet(_ + 1).flatMap { n =>
            if (n == 1) ZIO.succeed(first)
            else ZIO.fail(DatabaseError.Connection.Transient(new SQLTransientConnectionException))
          }
          pool <- ConnectionPool.create(create, config.copy(name = name, size = 2, queueSize = 0))
          holder <- ZIO.acquireRelease(Scope.make)(_.close(Exit.unit))
          _ <- holder.extend[Any](pool.get)
          _ <- pool.get.exit
          interrupted <- pool.get.fork
          _ <- queuedRequests(name, 1)
          _ <- interrupted.interrupt
          request <- pool.get.fork
          _ <- queuedRequests(name, 1)
          _ <- holder.close(Exit.unit)
          reused <- request.join
          total <- attempts.get
        } yield {
          assertTrue(total == 2) &&
          assertTrue(reused.unwrap(classOf[StubConnection]) == first)
        }
      },
      test("shutdown interrupts requests in backoff without starting another creation") {
        val name = "backoff-shutdown"
        for {
          attempts <- Ref.make(0)
          create = attempts.update(_ + 1) *> ZIO.fail(DatabaseError.Connection.Transient(new SQLTransientConnectionException))
          scope <- Scope.make
          pool <- scope.extend[Any](ConnectionPool.create(create, config.copy(name = name)))
          _ <- pool.get.exit
          request <- pool.get.fork
          _ <- queuedRequests(name, 1)
          _ <- scope.close(Exit.unit)
          result <- request.await
          total <- attempts.get
        } yield {
          assertTrue(result.isInterruptedOnly) &&
          assertTrue(total == 1)
        }
      },
      test("a request made in an uninterruptible region waits through backoff") {
        val name = "backoff-uninterruptible"
        for {
          attempts <- Ref.make(0)
          acquired <- Ref.make(false)
          create = attempts.updateAndGet(_ + 1).flatMap {
            case 1 => ZIO.fail(DatabaseError.Connection.Transient(new SQLTransientConnectionException))
            case _ => ZIO.succeed(new StubConnection(_ => true))
          }
          pool <- ConnectionPool.create(create, config.copy(name = name, size = 1))
          _ <- ZIO.scoped[Any](pool.get).exit
          request <- ZIO.scoped[Any](pool.get *> acquired.set(true)).uninterruptible.fork
          _ <- queuedRequests(name, 1)
          interrupting <- request.interrupt.fork
          _ <- (ZIO.yieldNow *> interrupting.status).repeatUntil {
            case _: Fiber.Status.Suspended => true
            case _ => false
          }
          early <- request.poll
          _ <- TestClock.adjust(10.millis)
          _ <- interrupting.join
          didAcquire <- acquired.get
          total <- attempts.get
        } yield {
          assertTrue(early.isEmpty) &&
          assertTrue(didAcquire) &&
          assertTrue(total == 2)
        }
      },
      test("an interrupted recovery attempt extends backoff instead of clearing it") {
        for {
          attempts <- Ref.make(0)
          create = attempts.updateAndGet(_ + 1).flatMap {
            case 1 => ZIO.fail(DatabaseError.Connection.Transient(new SQLTransientConnectionException))
            case 2 => ZIO.interrupt
            case _ => ZIO.succeed(new StubConnection(_ => true))
          }
          pool <- ConnectionPool.create(create, config.copy(size = 1))
          _ <- ZIO.scoped[Any](pool.get).exit
          _ <- TestClock.adjust(10.millis)
          interrupted <- ZIO.scoped[Any](pool.get).exit
          next <- ZIO.scoped[Any](pool.get).fork
          _ <- sleepingFor(20.millis) *> TestClock.adjust(20.millis)
          recovered <- next.await
          total <- attempts.get
        } yield {
          assertTrue(interrupted.isInterruptedOnly) &&
          assertTrue(recovered.isSuccess) &&
          assertTrue(total == 3)
        }
      },
      test("a returned connection goes to an earlier backoff waiter before a newer queued request") {
        val name = "backoff-fifo"
        val first = new StubConnection(_ => true)
        val error = DatabaseError.Connection.Transient(new SQLTransientConnectionException("db down"))
        for {
          attempts <- Ref.make(0)
          create = attempts.updateAndGet(_ + 1).flatMap {
            case 1 => ZIO.succeed(first)
            case _ => ZIO.fail(error)
          }
          pool <- ConnectionPool.create(create, config.copy(name = name, size = 2, queueSize = 2))
          held <- Promise.make[Nothing, Unit]
          release <- Promise.make[Nothing, Unit]
          holder <- ZIO.scoped[Any](pool.get *> held.succeed(()) *> release.await).fork
          _ <- held.await
          _ <- ZIO.scoped[Any](pool.get).exit
          order <- Ref.make(Vector.empty[Int])
          waiter1 <- ZIO.scoped[Any](pool.get.map(_.unwrap(classOf[StubConnection])).tap(_ => order.update(_ :+ 1))).fork
          _ <- queuedRequests(name, 1)
          waiter2 <- ZIO.scoped[Any](pool.get.map(_.unwrap(classOf[StubConnection])).tap(_ => order.update(_ :+ 2))).fork
          _ <- queuedRequests(name, 2)
          _ <- release.succeed(()) *> holder.join
          c1 <- waiter1.join
          c2 <- waiter2.join
          acquired <- order.get
          total <- attempts.get
        } yield {
          assertTrue(c1 == first) &&
          assertTrue(c2 == first) &&
          assertTrue(acquired == Vector(1, 2)) &&
          assertTrue(total == 2)
        }
      },
      test("a woken recovery waiter keeps its probe when another request arrives before it resumes") {
        val name = "reserved-probe"
        val first = new StubConnection(_ => true)
        val error = DatabaseError.Connection.Transient(new SQLTransientConnectionException("db down"))
        for {
          onSubmit <- ZIO.succeed(new AtomicReference(Option.empty[() => Unit]))
          tasks <- ZIO.succeed(new ConcurrentLinkedQueue[Runnable])
          executor = zio.Executor.fromJavaExecutor(task => {
            val _ = tasks.add(task)
            onSubmit.getAndSet(None).foreach(_())
          })
          attempts <- Ref.make(0)
          create = attempts.updateAndGet(_ + 1).flatMap {
            case 2 => ZIO.succeed(first)
            case _ => ZIO.fail(error)
          }
          pool <- ConnectionPool.create(create, config.copy(name = name, size = 2, queueSize = 2))
          _ <- ZIO.scoped[Any](pool.get).exit
          acquired1 <- Promise.make[Nothing, Unit]
          release1 <- Promise.make[Nothing, Unit]
          waiter1 <- ZIO.scoped[Any](
            pool.get.map(_.unwrap(classOf[StubConnection])).tap(_ => acquired1.succeed(()) *> release1.await),
          ).onExecutor(executor).fork
          _ <- (ZIO.yieldNow *> ZIO.succeed(Option(tasks.poll()).foreach(_.run())))
            .repeatUntilZIO(_ => ConnectionPoolMetrics.waiting(name).value.map(g => g.value == 1.0 && tasks.isEmpty))
          // Let the backoff timer hand the probe to waiter 1 while waiter 1 stays paused.
          _ <- sleepingFor(10.millis)
          woken <- ZIO.async[Any, Nothing, Unit] { cb =>
            onSubmit.set(Some(() => cb(ZIO.unit)))
            if (!tasks.isEmpty) onSubmit.getAndSet(None).foreach(_())
          }.fork
          adjust <- TestClock.adjust(10.millis).fork
          _ <- woken.await
          // A newcomer arrives before waiter 1 resumes and must queue instead of stealing the probe.
          waiter2 <- ZIO.scoped[Any](pool.get.map(_.unwrap(classOf[StubConnection]))).fork
          _ <- queuedRequests(name, 2)
          _ <- (ZIO.yieldNow *> ZIO.succeed(Option(tasks.poll()).foreach(_.run())))
            .repeatUntilZIO(_ => acquired1.isDone.map(_ && tasks.isEmpty))
          waiter2Result <- waiter2.await
          _ <- release1.succeed(())
          _ <- (ZIO.yieldNow *> ZIO.succeed(Option(tasks.poll()).foreach(_.run())))
            .repeatUntilZIO(_ => waiter1.poll.map(_.nonEmpty && tasks.isEmpty))
          waiter1Result <- waiter1.await
          _ <- adjust.join
        } yield {
          assertTrue(waiter1Result == Exit.succeed(first)) &&
          assertTrue(waiter2Result == Exit.fail(error))
        }
      },
      test("cancelling a woken recovery waiter passes the probe to the next waiter") {
        val name = "cancelled-probe"
        val first = new StubConnection(_ => true)
        val error = DatabaseError.Connection.Transient(new SQLTransientConnectionException("db down"))
        for {
          onSubmit <- ZIO.succeed(new AtomicReference(Option.empty[() => Unit]))
          tasks <- ZIO.succeed(new ConcurrentLinkedQueue[Runnable])
          executor = zio.Executor.fromJavaExecutor(task => {
            val _ = tasks.add(task)
            onSubmit.getAndSet(None).foreach(_())
          })
          attempts <- Ref.make(0)
          create = attempts.updateAndGet(_ + 1).flatMap {
            case 1 => ZIO.fail(error)
            case _ => ZIO.succeed(first)
          }
          pool <- ConnectionPool.create(create, config.copy(name = name, size = 1, queueSize = 2))
          _ <- ZIO.scoped[Any](pool.get).exit
          waiter1 <- ZIO.scoped[Any](pool.get.map(_.unwrap(classOf[StubConnection]))).onExecutor(executor).fork
          _ <- (ZIO.yieldNow *> ZIO.succeed(Option(tasks.poll()).foreach(_.run())))
            .repeatUntilZIO(_ => ConnectionPoolMetrics.waiting(name).value.map(g => g.value == 1.0 && tasks.isEmpty))
          waiter2 <- ZIO.scoped[Any](pool.get.map(_.unwrap(classOf[StubConnection]))).fork
          _ <- queuedRequests(name, 2)
          _ <- sleepingFor(10.millis)
          woken <- ZIO.async[Any, Nothing, Unit] { cb =>
            onSubmit.set(Some(() => cb(ZIO.unit)))
            if (!tasks.isEmpty) onSubmit.getAndSet(None).foreach(_())
          }.fork
          adjust <- TestClock.adjust(10.millis).fork
          _ <- woken.await
          // Cancel waiter 1 after the probe is handed to it; waiter 2 should probe immediately.
          _ <- waiter1.interruptFork
          _ <- (ZIO.yieldNow *> ZIO.succeed(Option(tasks.poll()).foreach(_.run())))
            .repeatUntilZIO(_ => waiter1.poll.map(_.nonEmpty && tasks.isEmpty))
          waiter1Result <- waiter1.await
          waiter2Result <- waiter2.await
          _ <- adjust.join
          total <- attempts.get
        } yield {
          assertTrue(waiter1Result.isInterruptedOnly) &&
          assertTrue(waiter2Result == Exit.succeed(first)) &&
          assertTrue(total == 2)
        }
      },
      test("the backoff timer starts on the pool executor even if the failing borrower's executor is paused") {
        val error = DatabaseError.Connection.Transient(new SQLTransientConnectionException("db down"))
        for {
          tasks <- ZIO.succeed(new ConcurrentLinkedQueue[Runnable])
          paused = zio.Executor.fromJavaExecutor(task => {
            val _ = tasks.add(task)
          })
          connecting <- Promise.make[Nothing, Unit]
          proceed <- Promise.make[Nothing, Unit]
          attempts <- Ref.make(0)
          create = attempts.updateAndGet(_ + 1).flatMap {
            case 1 => connecting.succeed(()) *> proceed.await *> ZIO.fail(error)
            case _ => ZIO.succeed(new StubConnection(_ => true))
          }
          pool <- ConnectionPool.create(create, config.copy(size = 1))
          request <- ZIO.scoped[Any](pool.get).onExecutor(paused).fork
          _ <- (ZIO.yieldNow *> ZIO.succeed(Option(tasks.poll()).foreach(_.run())))
            .repeatUntilZIO(_ => connecting.isDone.map(_ && tasks.isEmpty))
          _ <- proceed.succeed(())
          // The creator and backoff timer both run on the pool runtime even while the borrower's executor stays paused.
          _ <- sleepingFor(10.millis)
          // Finish unwinding the borrower so its slot is released, then verify recovery works.
          _ <- (ZIO.yieldNow *> ZIO.succeed(Option(tasks.poll()).foreach(_.run())))
            .repeatUntilZIO(_ => request.poll.map(_.nonEmpty && tasks.isEmpty))
          failed <- request.await
          _ <- TestClock.adjust(10.millis)
          recovered <- ZIO.scoped[Any](pool.get).exit
        } yield {
          assertTrue(failed == Exit.fail(error)) &&
          assertTrue(recovered.isSuccess)
        }
      },
      test("a stale recovery failure does not extend a newer backoff period") {
        val error = DatabaseError.Connection.Transient(new SQLTransientConnectionException("db down"))
        for {
          started1 <- Promise.make[Nothing, Unit]
          slow1 <- Promise.make[Nothing, Unit]
          held1 <- Promise.make[Nothing, Unit]
          release1 <- Promise.make[Nothing, Unit]
          startedProbe <- Promise.make[Nothing, Unit]
          finishProbe <- Promise.make[Nothing, Unit]
          attempts <- Ref.make(0)
          create = attempts.updateAndGet(_ + 1).flatMap {
            case 1 => started1.succeed(()) *> slow1.await.as(new StubConnection(_ => true))
            case 2 => ZIO.fail(error)
            case 3 => startedProbe.succeed(()) *> finishProbe.await *> ZIO.fail(error)
            case 4 => ZIO.fail(error)
            case _ => ZIO.succeed(new StubConnection(_ => true))
          }
          pool <- ConnectionPool.create(create, config.copy(size = 3))
          holder1 <- ZIO.scoped[Any](pool.get *> held1.succeed(()) *> release1.await).fork
          _ <- started1.await
          // Attempt 2 starts the first 10 ms backoff; attempt 3 probes it after 10 ms.
          _ <- ZIO.scoped[Any](pool.get).exit
          _ <- sleepingFor(10.millis) *> TestClock.adjust(10.millis)
          oldProbe <- ZIO.scoped[Any](pool.get).exit.fork
          _ <- startedProbe.await
          // Attempt 1 succeeds and clears the first backoff, then attempt 4 starts a new 10 ms backoff.
          _ <- slow1.succeed(()) *> held1.await
          _ <- ZIO.scoped[Any](pool.get).exit
          // The old probe fails after the new backoff has started and must not extend it to 20 ms.
          _ <- finishProbe.succeed(()) *> oldProbe.join
          next <- ZIO.scoped[Any](pool.get).fork
          _ <- sleepingFor(10.millis) *> TestClock.adjust(10.millis)
          recovered <- next.await
          _ <- release1.succeed(()) *> holder1.join
          total <- attempts.get
        } yield {
          assertTrue(recovered.isSuccess) &&
          assertTrue(total == 5)
        }
      },
    ),
    suite("idle validation")(
      test("the 500 ms bypass window restarts on return and uses the rounded validation timeout") {
        val timeout = new AtomicInteger(0)
        for {
          tuple <- recordingPool(config.copy(validationTimeout = 1200.millis)) { _ =>
            new StubConnection(t => { timeout.set(t); true })
          }
          (pool, created) = tuple
          _ <- ZIO.scoped[Any](pool.get *> TestClock.adjust(1.second))
          _ <- TestClock.adjust(500.millis)
          _ <- ZIO.scoped[Any](pool.get)
          recent = timeout.get
          _ <- TestClock.adjust(501.millis)
          _ <- ZIO.scoped[Any](pool.get)
          connections <- created
        } yield {
          assertTrue(recent == 0) &&
          assertTrue(timeout.get == 2) &&
          assertTrue(connections.size == 1)
        }
      },
      test("failed and throwing validations discard idle connections and retry with the same slot") {
        for {
          tuple <- recordingPool(config.copy(size = 2, queueSize = 0)) { index =>
            new StubConnection(_ => if (index == 0) throw new SQLException("dead") else index > 1)
          }
          (pool, created) = tuple
          _ <- ZIO.scoped[Any](pool.get *> pool.get)
          _ <- TestClock.adjust(1.second)
          _ <- ZIO.scoped[Any](pool.get)
          connections <- awaitClosed(created, 2)
        } yield assertTrue(connections.map(_.isClosed) == Chunk(true, true, false))
      },
      test("interrupted validation retains its slot until JDBC finishes") {
        val checking = new CountDownLatch(1)
        val proceed = new CountDownLatch(1)
        for {
          tuple <- recordingPool(config.copy(size = 1, queueSize = 0)) { _ =>
            new StubConnection(_ => {
              checking.countDown()
              proceed.await(10, TimeUnit.SECONDS)
            })
          }
          (pool, created) = tuple
          _ <- ZIO.addFinalizer(ZIO.succeed(proceed.countDown()))
          _ <- ZIO.scoped[Any](pool.get)
          _ <- TestClock.adjust(1.second)
          request <- pool.get.fork
          started <- ZIO.attemptBlocking(checking.await(10, TimeUnit.SECONDS))
          _ <- request.interrupt
          rejected <- pool.get.exit
          _ <- ZIO.succeed(proceed.countDown())
          _ <- (ZIO.yieldNow *> pool.get.exit).repeatUntil(_.isSuccess)
          connections <- created
        } yield {
          assertTrue(started) &&
          assertTrue(rejected == Exit.fail(DatabaseError.Connection.Rejected(0))) &&
          assertTrue(connections.size == 1)
        }
      },
      test("interrupted validation discards a connection that expires while checking") {
        val checking = new CountDownLatch(1)
        val proceed = new CountDownLatch(1)
        val nanos = new AtomicLong(0L)
        ZIO.clock.flatMap { base =>
          ZIO.withClock(nanoTimeClock(base, nanos))(for {
            tuple <- recordingPool(config.copy(size = 1, queueSize = 0)) { _ =>
              new StubConnection(_ => {
                checking.countDown()
                proceed.await(10, TimeUnit.SECONDS)
              })
            }
            (pool, created) = tuple
            _ <- ZIO.addFinalizer(ZIO.succeed(proceed.countDown()))
            _ <- ZIO.scoped[Any](pool.get)
            _ <- ZIO.succeed(nanos.addAndGet(1.second.toNanos))
            request <- pool.get.fork
            started <- ZIO.attemptBlocking(checking.await(10, TimeUnit.SECONDS))
            _ <- ZIO.succeed(nanos.addAndGet(config.maxConnectionLifetime.toNanos))
            _ <- request.interrupt
            _ <- ZIO.succeed(proceed.countDown())
            connections <- awaitClosed(created, 1)
            next <- (ZIO.yieldNow *> ZIO.scoped[Any](pool.get).exit).repeatUntil(_.isSuccess)
            all <- created
          } yield {
            assertTrue(started) &&
            assertTrue(connections.size == 1) &&
            assertTrue(next.isSuccess) &&
            assertTrue(all.map(_.isClosed) == Chunk(true, false))
          })
        }
      },
      test("interrupted validation settles after the borrower's executor is shut down") {
        val checking = new CountDownLatch(1)
        val proceed = new CountDownLatch(1)
        for {
          tuple <- recordingPool(config.copy(size = 1, queueSize = 0)) { _ =>
            new StubConnection(_ => {
              checking.countDown()
              proceed.await(10, TimeUnit.SECONDS)
            })
          }
          (pool, created) = tuple
          _ <- ZIO.addFinalizer(ZIO.succeed(proceed.countDown()))
          _ <- ZIO.scoped[Any](pool.get)
          _ <- TestClock.adjust(1.second)
          poolExecutor <- ZIO.acquireRelease(ZIO.succeed(Executors.newSingleThreadExecutor()))(es => ZIO.succeed(es.shutdownNow()).unit)
          borrowerExecutor = zio.Executor.fromJavaExecutor(poolExecutor)
          request <- ZIO.scoped[Any](pool.get).onExecutor(borrowerExecutor).fork
          started <- ZIO.attemptBlocking(checking.await(10, TimeUnit.SECONDS))
          gaveUp <- request.interrupt
          _ <- ZIO.succeed(poolExecutor.shutdownNow())
          terminated <- ZIO.attemptBlocking(poolExecutor.awaitTermination(10, TimeUnit.SECONDS))
          _ <- ZIO.succeed(proceed.countDown())
          next <- (ZIO.yieldNow *> ZIO.scoped[Any](pool.get).exit).repeatUntil(_.isSuccess)
          connections <- created
        } yield {
          assertTrue(started) &&
          assertTrue(gaveUp.isInterruptedOnly) &&
          assertTrue(terminated) &&
          assertTrue(next.isSuccess) &&
          assertTrue(connections.size == 1)
        }
      },
      test("checkout validation does not inherit fiber state from pool creation") {
        val create = ZIO.succeed(new StubConnection(_ => true))
        for {
          tag <- FiberRef.make("default")
          poolScope <- Scope.make
          _ <- ZIO.addFinalizer(poolScope.close(Exit.unit))
          // Create the pool in a separate fiber with its own FiberRef and Scope in the environment.
          pool <- tag.locally("pool") {
            ZIO.serviceWithZIO[Scope](_.extend[Any](ConnectionPool.create(create, config.copy(size = 1, queueSize = 0))))
          }.provideEnvironment(ZEnvironment[Scope](poolScope)).fork.flatMap(_.join)
          _ <- ZIO.scoped[Any](pool.get)
          _ <- TestClock.adjust(1.second)
          seenTag <- tag.locally("borrower") {
            ZIO.scoped[Any](pool.get *> tag.get)
          }
          // If validation overwrote the borrower's Scope with poolScope, the connection would still be checked out.
          reused <- ZIO.scoped[Any](pool.get).exit
        } yield {
          assertTrue(seenTag == "borrower") &&
          assertTrue(reused.isSuccess)
        }
      },
      test("checkout validation uses the pool's clock regardless of borrower clock overrides") {
        val poolNanos = new AtomicLong(0L)
        val borrowerNanos = new AtomicLong(0L)
        ZIO.clock.flatMap { base =>
          for {
            tuple <- ZIO.withClock(nanoTimeClock(base, poolNanos)) {
              recordingPool(config.copy(size = 1))(i => new StubConnection(_ => i != 0))
            }
            (pool, created) = tuple
            _ <- ZIO.scoped[Any](pool.get)
            _ <- ZIO.succeed(poolNanos.addAndGet(1.second.toNanos))
            // The borrower's clock stays at 0, so it would bypass validation if checkout read it.
            received <- ZIO.withClock(nanoTimeClock(base, borrowerNanos)) {
              ZIO.scoped[Any](pool.get.map(_.unwrap(classOf[StubConnection])))
            }
            connections <- awaitClosed(created, 1)
          } yield {
            assertTrue(connections.size == 2) &&
            assertTrue(connections.map(_.isClosed) == Chunk(true, false)) &&
            assertTrue(connections.lastOption.contains(received))
          }
        }
      },
    ),
    suite("shutdown")(
      test("closing the pool closes all idle connections") {
        for {
          _ <- ZIO.unit
          connections = (1 to config.size).map(_ => new StubConnection(_ => true))
          ref <- Ref.make(connections)
          create = ref.modify(conns => (conns.head, conns.drop(1)))
          numClosed <- ZIO.scoped[Any](for {
            pool <- ConnectionPool.create(create, config)
            // Check out all the connections together and return them, then do it again. the second
            // round has to reuse the connections from the first, `create` has no more to give.
            _ <- ZIO.foreachDiscard(1 to 2) { _ =>
              ZIO.scoped[Any](ZIO.foreachDiscard(1 to config.size)(_ => pool.get))
            }
          } yield {
            connections.count(_.isClosed)
          })
        } yield {
          assertTrue(numClosed == 0) &&
          assertTrue(connections.forall(_.isClosed))
        }
      },
      test("graceful shutdown waits for connections in use and interrupts waiting requests") {
        for {
          _ <- ZIO.unit
          connections = (1 to config.size).map(_ => new StubConnection(_ => true))
          ref <- Ref.make(connections)
          create = ref.modify(conns => (conns.head, conns.drop(1)))
          scope <- Scope.make
          pool <- scope.extend[Any](ConnectionPool.create(create, config.copy(name = "graceful-shutdown", size = 2)))
          held1 <- Promise.make[Nothing, Unit]
          held2 <- Promise.make[Nothing, Unit]
          running1 <- ZIO.scoped[Any] { pool.get *> held1.succeed(()) *> ZIO.sleep(1.second) }.as(1).fork
          running2 <- ZIO.scoped[Any] { pool.get *> held2.succeed(()) *> ZIO.sleep(2.seconds) }.as(2).fork
          _ <- held1.await *> held2.await
          waiting1 <- ZIO.scoped[Any] { pool.get *> ZIO.sleep(3.seconds) }.as(3).fork
          _ <- queuedRequests("graceful-shutdown", 1)
          closing <- scope.close(Exit.unit).fork
          _ <- shutdownWaiting(pool, closing)
          closeCompletedEarly <- closing.poll
          closedEarly = connections.exists(_.isClosed)
          // New requests fail while shutdown waits for connections in use.
          afterClose <- ZIO.scoped[Any](pool.get).exit
          _ <- TestClock.adjust(2.seconds)
          running1Result <- running1.await
          running2Result <- running2.await
          waiting1Result <- waiting1.await
          closingResult <- closing.await
        } yield {
          assertTrue(closeCompletedEarly.isEmpty) &&
          assertTrue(!closedEarly) &&
          assertTrue(running1Result == Exit.succeed(1)) &&
          assertTrue(running2Result == Exit.succeed(2)) &&
          assertTrue(waiting1Result.isInterruptedOnly) &&
          assertTrue(afterClose == Exit.fail(DatabaseError.Connection.Closed())) &&
          assertTrue(closingResult == Exit.unit) &&
          assertTrue(connections.take(2).forall(_.isClosed))
        }
      },
      test("shutdown waits for connection creation without interrupting it") {
        for {
          connecting <- Promise.make[Nothing, Unit]
          opened <- Promise.make[Nothing, Unit]
          interrupted <- Ref.make(false)
          connection = new StubConnection(_ => true)
          // creation could be cancelled, but the pool never interrupts it
          create = (connecting.succeed(()) *> opened.await.as(connection)).interruptible
            .onInterrupt(interrupted.set(true))
          scope <- Scope.make
          pool <- scope.extend[Any](ConnectionPool.create(create, config.copy(size = 1)))
          request <- ZIO.scoped[Any](pool.get).fork
          _ <- connecting.await
          closing <- scope.close(Exit.unit).fork
          _ <- shutdownWaiting(pool, closing)
          closeCompletedEarly <- closing.poll
          _ <- opened.succeed(())
          requestResult <- request.await
          closingResult <- closing.await
          wasInterrupted <- interrupted.get
        } yield {
          assertTrue(closeCompletedEarly.isEmpty) &&
          assertTrue(requestResult.isSuccess) &&
          assertTrue(closingResult == Exit.unit) &&
          assertTrue(!wasInterrupted) &&
          assertTrue(connection.isClosed)
        }
      },
      test("shutdown stops waiting after 30 seconds and closes an abandoned connection that arrives later") {
        for {
          connecting <- Promise.make[Nothing, Unit]
          proceed <- Promise.make[Nothing, Unit]
          connection = new StubConnection(_ => true)
          create = connecting.succeed(()) *> proceed.await.as(connection)
          scope <- Scope.make
          pool <- scope.extend[Any](ConnectionPool.create(create, config.copy(size = 1)))
          request <- ZIO.scoped[Any](pool.get).fork
          _ <- connecting.await
          _ <- request.interrupt
          closing <- scope.close(Exit.unit).uninterruptible.fork
          _ <- shutdownWaiting(pool, closing)
          _ <- sleepingFor(30.seconds)
          _ <- TestClock.adjust(30.seconds)
          finished <- Live.live(closing.await.timeout(3.seconds))
          _ <- proceed.succeed(())
          _ <- eventually(connection.isClosed)
          result <- ZIO.scoped[Any](pool.get).exit
        } yield {
          assertTrue(finished.contains(Exit.unit)) &&
          assertTrue(result == Exit.fail(DatabaseError.Connection.Closed()))
        }
      },
      test("shutdown waits for connections in use even if the closing fiber is interrupted") {
        val connection = new StubConnection(_ => true)
        for {
          scope <- Scope.make
          pool <- scope.extend[Any](ConnectionPool.create(ZIO.succeed(connection), config.copy(size = 1)))
          held <- Promise.make[Nothing, Unit]
          release <- Promise.make[Nothing, Unit]
          holder <- ZIO.scoped[Any](pool.get *> held.succeed(()) *> release.await).fork
          _ <- held.await
          closing <- scope.close(Exit.unit).fork
          _ <- shutdownWaiting(pool, closing)
          interrupting <- closing.interrupt.fork
          _ <- (ZIO.yieldNow *> interrupting.status).repeatUntil {
            case _: Fiber.Status.Suspended => true
            case _ => false
          }
          early <- closing.poll
          closedEarly = connection.isClosed
          _ <- release.succeed(()) *> holder.join
          _ <- interrupting.join
        } yield {
          assertTrue(early.isEmpty) &&
          assertTrue(!closedEarly) &&
          assertTrue(connection.isClosed)
        }
      },
      suite("blocking")({
        def blockingConnectShutdown(abandonRequest: Boolean) = {
          val connecting = new CountDownLatch(1)
          val proceed = new CountDownLatch(1)
          val closed = new AtomicInteger(0)
          val connection = new StubConnection(_ => true) {
            override def close(): Unit = {
              val _ = closed.incrementAndGet()
              super.close()
            }
          }
          for {
            scope <- ZIO.acquireRelease(Scope.make)(_.close(Exit.unit))
            _ <- ZIO.addFinalizer(ZIO.succeed(proceed.countDown()))
            // Match the built-in JDBC drivers: no explicit interruption mask around connect.
            create = ZIO.attemptBlocking {
              connecting.countDown()
              if (!proceed.await(10, TimeUnit.SECONDS)) throw new SQLException("connect gate timed out")
              connection
            }.mapError(DatabaseError.Connection(_))
            pool <- scope.extend[Any](ConnectionPool.create(create, config.copy(size = 1)))
            acquired <- Ref.make(false)
            request <- ZIO.scoped[Any](pool.get *> acquired.set(true)).fork
            started <- ZIO.attemptBlocking(connecting.await(10, TimeUnit.SECONDS))
            _ <- request.interrupt.when(abandonRequest)
            closing <- scope.close(Exit.unit).fork
            _ <- shutdownWaiting(pool, closing)
            closeCompletedEarly <- closing.poll
            afterClose <- ZIO.scoped[Any](pool.get).exit
            _ <- ZIO.succeed(proceed.countDown())
            requestResult <- request.await
            closingResult <- closing.await
            received <- acquired.get
          } yield {
            assertTrue(started) &&
            assertTrue(closeCompletedEarly.isEmpty) &&
            assertTrue(afterClose == Exit.fail(DatabaseError.Connection.Closed())) &&
            assertTrue(requestResult.isInterruptedOnly == abandonRequest) &&
            assertTrue(received == !abandonRequest) &&
            assertTrue(closingResult == Exit.unit) &&
            assertTrue(connection.isClosed) &&
            assertTrue(closed.get() == 1)
          }
        }

        test("shutdown preserves a blocking connect until its connection is returned") {
          blockingConnectShutdown(abandonRequest = false)
        } ::
        test("shutdown closes a blocking connect's connection after its request is interrupted") {
          blockingConnectShutdown(abandonRequest = true)
        } :: Nil
      }),
      test("a request to a closed pool fails with a typed error") {
        for {
          scope <- Scope.make
          pool <- scope.extend[Any](ConnectionPool.create(ZIO.succeed(new StubConnection(_ => true)), config))
          _ <- scope.close(Exit.unit)
          result <- ZIO.scoped[Any](pool.get).exit
        } yield {
          assertTrue(result == Exit.fail(DatabaseError.Connection.Closed()))
        }
      },
      test("shutdown interrupts a nested request waiting for a permit its own fiber holds") {
        for {
          holding <- Promise.make[Nothing, Unit]
          scope <- Scope.make
          pool <- scope.extend[Any](ConnectionPool.create(ZIO.succeed(new StubConnection(_ => true)), config.copy(name = "nested-request", size = 1)))
          // the nested request can only get a permit once the outer one is returned
          nested <- ZIO.scoped[Any](pool.get *> holding.succeed(()) *> ZIO.scoped[Any](pool.get)).fork
          _ <- holding.await *> queuedRequests("nested-request", 1)
          closingResult <- scope.close(Exit.unit).exit
          nestedResult <- nested.await
        } yield {
          assertTrue(closingResult == Exit.unit) &&
          assertTrue(nestedResult.isInterruptedOnly)
        }
      },
      test("shutdown logs an idle close failure and continues closing connections") {
        val closeAttempts = new AtomicInteger(0)
        val connections = (0 until 3).map { i =>
          new StubConnection(_ => true) {
            override def close(): Unit = {
              val _ = closeAttempts.incrementAndGet()
              if (i == 0) throw new SQLException("close failed")
              super.close()
            }
          }
        }
        for {
          remaining <- Ref.make(connections)
          create = remaining.modify(conns => (conns.head, conns.tail))
          scope <- Scope.make
          pool <- scope.extend[Any](ConnectionPool.create(create, config.copy(size = connections.size)))
          _ <- ZIO.scoped[Any](ZIO.foreachDiscard(connections)(_ => pool.get))
          result <- scope.close(Exit.unit).exit
          logged <- ZTestLogger.logOutput
        } yield {
          val closeFailureLogged = logged.exists { entry =>
            entry.message() == "Could not close connection" &&
            entry.cause.failureOption.exists { error =>
              error.isInstanceOf[SQLException] && error.asInstanceOf[SQLException].getMessage == "close failed"
            }
          }
          assertTrue(result.isSuccess) &&
          assertTrue(closeAttempts.get == connections.size) &&
          assertTrue(connections.tail.forall(_.isClosed)) &&
          assertTrue(closeFailureLogged)
        }
      },
      test("check-in during shutdown closes the connection without resetting or validating it") {
        val resets = new AtomicInteger(0)
        val validations = new AtomicInteger(0)
        val connection = new StubConnection(_ => {
          val _ = validations.incrementAndGet()
          true
        }) {
          override def clearWarnings(): Unit = {
            val _ = resets.incrementAndGet()
          }
        }
        for {
          scope <- Scope.make
          pool <- scope.extend[Any](ConnectionPool.create(ZIO.succeed(connection), config.copy(size = 1)))
          held <- Promise.make[Nothing, Unit]
          release <- Promise.make[Nothing, Unit]
          leakedRef <- Ref.make(Option.empty[Connection])
          holder <- ZIO.scoped[Any] {
            pool.get.flatMap { c =>
              c.setAutoCommit(false)
              leakedRef.set(Some(c)) *> held.succeed(()) *> release.await *> ZIO.fail(new RuntimeException("boom"))
            }
          }.exit.fork
          _ <- held.await
          closing <- scope.close(Exit.unit).fork
          _ <- shutdownWaiting(pool, closing)
          _ <- release.succeed(())
          _ <- holder.join
          closingResult <- closing.await
          leaked <- leakedRef.get
        } yield {
          assertTrue(closingResult == Exit.unit) &&
          assertTrue(connection.isClosed) &&
          assertTrue(leaked.exists(_.isClosed)) &&
          assertTrue(resets.get == 0) &&
          assertTrue(connection.numRollbacks == 0) &&
          assertTrue(validations.get == 0)
        }
      },
      test("a request whose idle connection fails validation does not open a new one after shutdown") {
        val checking = new CountDownLatch(1)
        val proceed = new CountDownLatch(1)
        for {
          attempts <- Ref.make(0)
          create = attempts.update(_ + 1).as(new StubConnection(_ => {
            checking.countDown()
            val _ = proceed.await(10, TimeUnit.SECONDS)
            false
          }))
          scope <- ZIO.acquireRelease(Scope.make)(_.close(Exit.unit))
          _ <- ZIO.addFinalizer(ZIO.succeed(proceed.countDown()))
          pool <- scope.extend[Any](ConnectionPool.create(create, config.copy(size = 1)))
          _ <- ZIO.scoped[Any](pool.get)
          _ <- TestClock.adjust(1.second)
          request <- ZIO.scoped[Any](pool.get).fork
          started <- ZIO.attemptBlocking(checking.await(10, TimeUnit.SECONDS))
          closing <- scope.close(Exit.unit).fork
          _ <- shutdownWaiting(pool, closing)
          _ <- ZIO.succeed(proceed.countDown())
          requestResult <- request.await
          closingResult <- closing.await
          total <- attempts.get
        } yield {
          assertTrue(started) &&
          assertTrue(requestResult == Exit.fail(DatabaseError.Connection.Closed())) &&
          assertTrue(closingResult == Exit.unit) &&
          assertTrue(total == 1)
        }
      },
    ),
    test("requests wait for a connection until the queue is full") {
      val create = ZIO.succeed(new StubConnection(_ => true))
      for {
        pool <- ConnectionPool.create(create, config)
        _ <- ZIO.foreachDiscard((1 until config.size).toList)(_ => pool.get)

        // acquire the last available connection
        c0 <- for {
          acquired <- Promise.make[Nothing, Unit]
          c <- ZIO.scoped[Any] {
            pool.get.tap(_ => acquired.succeed(())).flatMap(_ => ZIO.sleep(10.seconds))
          }.fork
          _ <- acquired.await
        } yield c

        // queue three requests
        acquiredRef <- Ref.make(Set.empty[Int])
        c1 <- ZIO.scoped[Any](pool.get.flatMap(_ => acquiredRef.update(_ + 1))).fork
        c2 <- ZIO.scoped[Any](pool.get.flatMap(_ => acquiredRef.update(_ + 2))).fork
        c3 <- ZIO.scoped[Any](pool.get.flatMap(_ => acquiredRef.update(_ + 3))).fork

        _ <- TestClock.adjust(5.seconds)
        c4 <- ZIO.scoped[Any](pool.get.flatMap(_ => acquiredRef.update(_ + 4))).fork
        c4Rejected <- c4.await
        _ <- c2.interrupt
        _ <- TestClock.adjust(5.seconds)
        _ <- c0.join <&> c1.join <&> c3.join

        _ <- ZIO.scoped[Any](pool.get.flatMap(_ => acquiredRef.update(_ + 11)))

        acquired <- acquiredRef.get
      } yield {
        assertTrue(acquired == Set(1, 3, 11)) &&
        assertTrue(c4Rejected == Exit.fail(DatabaseError.Connection.Rejected(3))) &&
        assertTrue(
          DatabaseError.Connection.Rejected(3).getMessage ==
            "No connection available, all connections are in use or being created and the queue of 3 waiting requests is full",
        )
      }
    },
    test("connections are refreshed after lifetime") {
      val secondTime = zio.Clock.nanoTime.map(_ / 1_000_000_000).map(_.toInt)

      for {
        createdRef <- Ref.Synchronized.make(Chunk.empty[StubConnection])
        create = createdRef.modifyZIO { created =>
          secondTime.map { now =>
            val invalidAfter = now + config.maxConnectionLifetime.toSeconds
            val c = new StubConnection(timeout => {
              timeout == config.validationTimeout.toMillis || timeout <= invalidAfter
            })
            (c, created :+ c)
          }
        }
        pool <- ConnectionPool.create(create, config)

        _ <- ZIO.scoped[Any](ZIO.foreachDiscard((1 to config.size).toList)(_ => pool.get))
        createdInitial <- createdRef.get

        _ <- TestClock.adjust(config.maxConnectionLifetime)
        _ <- TestClock.adjust(1.second)
        validAfterAllExceedMaxLifetime <- ZIO.scoped[Any] {
          for {
            c <- pool.get
            now <- secondTime
          } yield c.isValid(now)
        }

        _ <- ZIO.scoped[Any](ZIO.foreachDiscard((1 to config.size).toList)(_ => pool.get))
        createdRefreshed <- createdRef.get
        // expired connections are closed without the request waiting
        _ <- eventually(createdInitial.forall(_.isClosed))
      } yield {
        assertTrue(createdInitial.size == 5) &&
        assertTrue(createdInitial.forall(_.isClosed)) &&
        assertTrue(validAfterAllExceedMaxLifetime) &&
        assertTrue(createdRefreshed.size == 10)
      }
    },
    test("checkout skips expired idle connections before attempting creation") {
      // Advance nanoTime without adjusting the test clock so the sweeper does
      // not remove the expired connection before checkout runs.
      val nanos = new AtomicLong(0L)
      ZIO.clock.flatMap { base =>
        ZIO.withClock(nanoTimeClock(base, nanos))(for {
          attempts <- Ref.make(0)
          older = new StubConnection(_ => true)
          younger = new StubConnection(_ => true)
          error = DatabaseError.Connection.Transient(new SQLTransientConnectionException)
          create = attempts.updateAndGet(_ + 1).flatMap {
            case 1 => ZIO.succeed(older)
            case 2 => ZIO.succeed(younger)
            case _ => ZIO.fail(error)
          }
          pool <- ConnectionPool.create(create, config.copy(size = 2))
          _ <- sleepingFor(30.seconds)
          olderScope <- ZIO.acquireRelease(Scope.make)(_.close(Exit.unit))
          youngerScope <- ZIO.acquireRelease(Scope.make)(_.close(Exit.unit))
          _ <- olderScope.extend[Any](pool.get)
          _ <- ZIO.succeed(nanos.addAndGet(30.seconds.toNanos))
          _ <- youngerScope.extend[Any](pool.get)
          // Return the older connection last so it is on top of the idle stack.
          _ <- youngerScope.close(Exit.unit)
          _ <- olderScope.close(Exit.unit)
          _ <- ZIO.succeed(nanos.addAndGet(31.seconds.toNanos))
          olderClosedBeforeCheckout = older.isClosed
          next <- ZIO.scoped[Any](pool.get.map(_.unwrap(classOf[StubConnection]))).either
          attempts <- attempts.get
          _ <- eventually(older.isClosed)
        } yield {
          assertTrue(!olderClosedBeforeCheckout) &&
          assertTrue(next == Right(younger)) &&
          assertTrue(attempts == 2) &&
          assertTrue(!younger.isClosed)
        })
      }
    },
    test("the most recently returned connection is reused first") {
      for {
        tuple <- recordingPool(config.copy(size = 2))(_ => new StubConnection(_ => true))
        (pool, created) = tuple
        first <- ZIO.acquireRelease(Scope.make)(_.close(Exit.unit))
        second <- ZIO.acquireRelease(Scope.make)(_.close(Exit.unit))
        _ <- first.extend[Any](pool.get)
        _ <- second.extend[Any](pool.get)
        _ <- first.close(Exit.unit)
        _ <- second.close(Exit.unit)
        reused <- ZIO.scoped[Any](pool.get.map(_.unwrap(classOf[StubConnection])))
        created <- created
      } yield {
        assertTrue(created.size == 2) &&
        assertTrue(created.lastOption.contains(reused))
      }
    },
    test("a connection expires when the clock's nanoTime wraps around during its lifetime") {
      val nanos = new AtomicLong(Long.MaxValue - 1.second.toNanos)
      ZIO.clock.flatMap { base =>
        ZIO.withClock(nanoTimeClock(base, nanos))(for {
          tuple <- recordingPool()(_ => new StubConnection(_ => true))
          (pool, created) = tuple
          _ <- ZIO.scoped[Any](pool.get)
          beforeLifetime <- created.map(_.map(_.isClosed))
          // past the lifetime and past Long.MaxValue, so nanoTime is now negative
          _ <- ZIO.succeed(nanos.addAndGet(config.maxConnectionLifetime.toNanos))
          _ <- ZIO.scoped[Any](pool.get)
          created <- awaitClosed(created, 1)
        } yield {
          assertTrue(nanos.get < 0) &&
          assertTrue(beforeLifetime == Chunk(false)) &&
          assertTrue(created.map(_.isClosed) == Chunk(true, false))
        })
      }
    },
    suite("connection check-in")(
      test("alwaysInvalidateOnFailure controls invalidation after a request failure") {
        def run(alwaysInvalidateOnFailure: Boolean) = for {
          tuple <- recordingPool(config.copy(alwaysInvalidateOnFailure = alwaysInvalidateOnFailure)) { _ =>
            new StubConnection(_ => true)
          }
          (pool, created) = tuple
          result <- ZIO.scoped[Any] {
            pool.get *> ZIO.fail(new RuntimeException("boom"))
          }.either
          created <- awaitClosed(created, if (alwaysInvalidateOnFailure) 1 else 0)
        } yield {
          (result, created.count(_.isClosed))
        }

        for {
          runWithFlag <- run(alwaysInvalidateOnFailure = true)
          (resultWithFlag, numClosedWithFlag) = runWithFlag
          runWithoutFlag <- run(alwaysInvalidateOnFailure = false)
          (resultWithoutFlag, numClosedWithoutFlag) = runWithoutFlag
        } yield {
          assertTrue(resultWithFlag.isLeft) &&
          assertTrue(numClosedWithFlag == 1) &&
          assertTrue(resultWithoutFlag.isLeft) &&
          assertTrue(numClosedWithoutFlag == 0)
        }
      },
      test("connection state is reset when returned to the pool") {
        for {
          _ <- ZIO.unit
          create = ZIO.succeed(new StubConnection(_ => true))
          pool <- ConnectionPool.create(create, config.copy(size = 1))
          _ <- ZIO.scoped[Any] {
            pool.get.map { c =>
              c.setAutoCommit(false)
              c.setReadOnly(true)
            }
          }
          state <- ZIO.scoped[Any] {
            pool.get.map(c => (c.getAutoCommit, c.isReadOnly))
          }
        } yield {
          assertTrue(state == ((true, false)))
        }
      },
      test("connection is invalidated if state cannot be reset") {
        def run(closeEarly: Boolean) = for {
          tuple <- recordingPool() { i =>
            if (i == 0) StubConnection.failingReset() else new StubConnection(_ => true)
          }
          (pool, created) = tuple
          closed <- ZIO.scoped[Any](pool.get.flatMap(c => ZIO.attempt(c.close()).either.when(closeEarly)))
          _ <- ZIO.scoped[Any](pool.get)
          created <- awaitClosed(created, 1)
        } yield (closed, created.map(_.isClosed))

        for {
          notClosed <- run(closeEarly = false)
          (notClosedResult, notClosedConnections) = notClosed
          closedEarly <- run(closeEarly = true)
          (closedEarlyResult, closedEarlyConnections) = closedEarly
        } yield {
          assertTrue(notClosedResult.isEmpty) &&
          assertTrue(notClosedConnections == Chunk(true, false)) &&
          assertTrue(closedEarlyResult.exists(_.isLeft)) &&
          assertTrue(closedEarlyConnections == Chunk(true, false))
        }
      },
      test("an aborted connection is invalidated") {
        for {
          tuple <- recordingPool() { _ =>
            new StubConnection(_ => true) {
              override def abort(executor: Executor): Unit = ()
            }
          }
          (pool, created) = tuple
          _ <- ZIO.scoped[Any](pool.get.map(_.abort((r: Runnable) => r.run())))
          _ <- ZIO.scoped[Any](pool.get)
          created <- awaitClosed(created, 1)
        } yield {
          assertTrue(created.map(_.isClosed) == Chunk(true, false))
        }
      },
      test("connection cannot be used after it is returned to the pool") {
        for {
          tuple <- recordingPool()(_ => new StubConnection(_ => true))
          (pool, _) = tuple
          leaked <- ZIO.scoped[Any](pool.get)
          result <- ZIO.attempt(leaked.prepareStatement("SELECT 1")).exit
        } yield {
          assertTrue(leaked.isClosed) &&
          assertTrue(result.isFailure)
        }
      },
      test("an open transaction is rolled back when returned to the pool") {
        def run(fail: Boolean) = for {
          tuple <- recordingPool()(_ => new StubConnection(_ => true))
          (pool, created) = tuple
          _ <- ZIO.scoped[Any] {
            pool.get.flatMap { c =>
              c.setAutoCommit(false)
              ZIO.fail(new RuntimeException("boom")).when(fail)
            }
          }.either
          created <- created
        } yield created

        for {
          onSuccess <- run(fail = false)
          onFailure <- run(fail = true)
        } yield {
          assertTrue(onSuccess.size == 1) &&
          assertTrue(onFailure.size == 1) &&
          assertTrue((onSuccess ++ onFailure).forall(c => c.numRollbacks == 1 && c.numCommits == 0))
        }
      },
      test("a connection that times out while being reset is replaced") {
        for {
          tuple <- recordingPool(config.copy(size = 1, validationTimeout = 200.millis)) { i =>
            lazy val dead: StubConnection = new StubConnection(_ => true) {
              // a dead connection only fails a call once the network timeout passes. without the
              // timeout this returns, so the connection would be reused and the test fails
              override def rollback(): Unit = {
                if (dead.getNetworkTimeout == 200) throw new SQLException("timed out")
                super.rollback()
              }
            }
            if (i == 0) dead else new StubConnection(_ => true)
          }
          (pool, created) = tuple
          returned <- ZIO.scoped[Any](pool.get.map(_.setAutoCommit(false))).exit
          next <- ZIO.scoped[Any](pool.get).exit
          created <- awaitClosed(created, 1)
        } yield {
          assertTrue(returned.isSuccess) &&
          assertTrue(next.isSuccess) &&
          assertTrue(created.map(_.isClosed) == Chunk(true, false))
        }
      },
      test("after a request failure the connection is validated once it has been reset") {
        def run(valid: Boolean) = for {
          rolledBackBeforeValidation <- ZIO.succeed(new AtomicReference(Option.empty[Boolean]))
          tuple <- recordingPool() { _ =>
            lazy val connection: StubConnection = new StubConnection(_ => true) {
              override def isValid(timeout: Int): Boolean = {
                rolledBackBeforeValidation.set(Some(connection.numRollbacks == 1))
                valid
              }
            }
            connection
          }
          (pool, created) = tuple
          _ <- ZIO.scoped[Any] {
            pool.get.flatMap { c =>
              c.setAutoCommit(false)
              ZIO.fail(new RuntimeException("boom"))
            }
          }.either
          _ <- ZIO.scoped[Any](pool.get)
          order = rolledBackBeforeValidation.get
          created <- awaitClosed(created, if (valid) 0 else 1)
        } yield (order, created.map(_.isClosed))

        for {
          whenValid <- run(valid = true)
          whenInvalid <- run(valid = false)
        } yield {
          assertTrue(whenValid == ((Some(true), Chunk(false)))) &&
          assertTrue(whenInvalid == ((Some(true), Chunk(true, false))))
        }
      },
      test("a successful request discards a connection past its lifetime") {
        for {
          tuple <- recordingPool()(_ => new StubConnection(_ => true))
          (pool, created) = tuple
          _ <- ZIO.scoped[Any] {
            pool.get *> TestClock.adjust(config.maxConnectionLifetime.plusSeconds(1))
          }
          _ <- ZIO.scoped[Any](pool.get)
          created <- awaitClosed(created, 1)
        } yield {
          assertTrue(created.map(_.isClosed) == Chunk(true, false))
        }
      },
      test("a borrower defect is propagated after the connection is checked in") {
        val defect = new RuntimeException("boom")
        for {
          tuple <- recordingPool()(_ => new StubConnection(_ => true))
          (pool, created) = tuple
          failed <- ZIO.scoped[Any](pool.get *> ZIO.die(defect)).exit
          next <- ZIO.scoped[Any](pool.get).exit
          created <- created
        } yield {
          assertTrue(failed.causeOption.flatMap(_.dieOption).contains(defect)) &&
          assertTrue(next.isSuccess) &&
          assertTrue(created.map(_.isClosed) == Chunk(false))
        }
      },
    ),
    suite("boundary values")(
      test("a validation timeout of zero resets with the existing network timeout") {
        val during = new AtomicInteger(-1)
        for {
          tuple <- recordingPool(config.copy(size = 1, validationTimeout = 0.seconds)) { _ =>
            lazy val connection: StubConnection = new StubConnection(_ => true) {
              override def rollback(): Unit = {
                during.set(connection.getNetworkTimeout)
                super.rollback()
              }
            }
            connection.setNetworkTimeout((r: Runnable) => r.run(), 5000)
            connection
          }
          (pool, created) = tuple
          _ <- ZIO.scoped[Any](pool.get.map(_.setAutoCommit(false)))
          _ <- ZIO.scoped[Any](pool.get)
          created <- created
        } yield {
          assertTrue(during.get == 5000) &&
          assertTrue(created.size == 1) &&
          assertTrue(created.forall(_.getNetworkTimeout == 5000))
        }
      },
      test("an Int.MaxValue queue size does not overflow pool capacity") {
        for {
          _ <- ZIO.unit
          create = ZIO.succeed(new StubConnection(_ => true))
          pool <- ConnectionPool.create(create, config.copy(size = 1, queueSize = Int.MaxValue))
          acquired <- ZIO.scoped[Any](pool.get).exit
        } yield {
          assertTrue(acquired.isSuccess)
        }
      },
      test("a connection past its lifetime is discarded after a failure without being validated") {
        val validations = new AtomicInteger(0)
        for {
          tuple <- recordingPool() { _ =>
            new StubConnection(_ => {
              val _ = validations.incrementAndGet()
              true
            })
          }
          (pool, created) = tuple
          // a failure validates a connection that is going back into the pool, one past its
          // lifetime is not going back
          _ <- ZIO.scoped[Any] {
            pool.get *> TestClock.adjust(config.maxConnectionLifetime.plusSeconds(1)) *> ZIO.fail(new RuntimeException("boom"))
          }.either
          created <- awaitClosed(created, 1)
        } yield {
          assertTrue(validations.get == 0) &&
          assertTrue(created.map(_.isClosed) == Chunk(true))
        }
      },
    ),
    test("a request made in an uninterruptible region can wait for a connection") {
      for {
        pool <- ConnectionPool.create(
          ZIO.succeed(new StubConnection(_ => true)),
          config.copy(name = "uninterruptible-wait", size = 1),
        )
        holding <- Promise.make[Nothing, Unit]
        release <- Promise.make[Nothing, Unit]
        holder <- ZIO.scoped[Any](pool.get *> holding.succeed(()) *> release.await).fork
        _ <- holding.await
        waiter <- ZIO.scoped[Any](pool.get).uninterruptible.fork
        _ <- queuedRequests("uninterruptible-wait", 1)
        _ <- release.succeed(())
        _ <- holder.join
        result <- waiter.await
      } yield {
        assertTrue(result.isSuccess)
      }
    },
    suite("queueing")(
      test("a queue size of zero rejects requests only when every connection is in use") {
        for {
          _ <- ZIO.unit
          create = ZIO.succeed(new StubConnection(_ => true))
          pool <- ConnectionPool.create(create, config.copy(size = 1, queueSize = 0))
          acquired <- pool.get.exit
          rejected <- ZIO.scoped[Any](pool.get).exit
        } yield {
          assertTrue(acquired.isSuccess) &&
          assertTrue(rejected == Exit.fail(DatabaseError.Connection.Rejected(0))) &&
          assertTrue(
            DatabaseError.Connection.Rejected(0).getMessage ==
              "No connection available, all connections are in use or being created",
          )
        }
      },
      test("a full queue only rejects requests that would have to wait") {
        for {
          _ <- ZIO.unit
          create = ZIO.succeed(new StubConnection(_ => true))
          pool <- ConnectionPool.create(create, config.copy(name = "full-queue", size = 2, queueSize = 1))
          _ <- pool.get
          _ <- pool.get
          rejected <- requestWithQueueFull(pool, "full-queue")
        } yield {
          assertTrue(rejected == Exit.fail(DatabaseError.Connection.Rejected(1)))
        }
      },
      test("a request can get a connection after another was rejected") {
        for {
          _ <- ZIO.unit
          create = ZIO.succeed(new StubConnection(_ => true))
          pool <- ConnectionPool.create(create, config.copy(name = "after-rejection", size = 1, queueSize = 1))
          _ <- ZIO.scoped[Any](pool.get)
          _ <- ZIO.scoped[Any](pool.get)
          held <- Promise.make[Nothing, Unit]
          done <- Promise.make[Nothing, Unit]
          holder <- ZIO.scoped[Any](pool.get *> held.succeed(()) *> done.await).fork
          _ <- held.await
          rejected <- requestWithQueueFull(pool, "after-rejection")
          _ <- done.succeed(())
          _ <- holder.join
          acquired <- ZIO.scoped[Any](pool.get).exit
        } yield {
          assertTrue(rejected == Exit.fail(DatabaseError.Connection.Rejected(1))) &&
          assertTrue(acquired.isSuccess)
        }
      },
      test("queued requests receive connections in arrival order") {
        val name = "fifo-queue"
        for {
          pool <- ConnectionPool.create(
            ZIO.succeed(new StubConnection(_ => true)),
            config.copy(name = name, size = 1, queueSize = 3),
          )
          held <- Promise.make[Nothing, Unit]
          release <- Promise.make[Nothing, Unit]
          holder <- ZIO.scoped[Any](pool.get *> held.succeed(()) *> release.await).fork
          _ <- held.await
          order <- Ref.make(Vector.empty[Int])
          waiters <- ZIO.foreach(List(1, 2, 3)) { id =>
            for {
              fiber <- ZIO.scoped[Any](pool.get *> order.update(_ :+ id)).fork
              _ <- queuedRequests(name, id)
            } yield fiber
          }
          _ <- release.succeed(())
          _ <- holder.join
          _ <- ZIO.foreachDiscard(waiters)(_.join)
          acquired <- order.get
        } yield assertTrue(acquired == Vector(1, 2, 3))
      },
      test("a returned connection is reserved for the oldest queued request") {
        val name = "reserved-handoff"
        val error = DatabaseError.Connection.Transient(new SQLTransientConnectionException("db down"))
        val first = new StubConnection(_ => true)
        val second = new StubConnection(_ => true)
        for {
          tasks <- ZIO.succeed(new ConcurrentLinkedQueue[Runnable])
          executor = zio.Executor.fromJavaExecutor(task => {
            val _ = tasks.add(task)
          })
          attempts <- Ref.make(0)
          create = attempts.updateAndGet(_ + 1).flatMap {
            case 1 => ZIO.succeed(first)
            case 2 => ZIO.succeed(second)
            case _ => ZIO.fail(error)
          }
          pool <- ConnectionPool.create(
            create,
            config.copy(name = name, size = 2, queueSize = 2, alwaysInvalidateOnFailure = true),
          )
          held1 <- Promise.make[Nothing, Unit]
          held2 <- Promise.make[Nothing, Unit]
          release1 <- Promise.make[Nothing, Unit]
          release2 <- Promise.make[Nothing, Unit]
          holder1 <- ZIO.scoped[Any](pool.get *> held1.succeed(()) *> release1.await).fork
          _ <- held1.await
          holder2 <- ZIO.scoped[Any](pool.get *> held2.succeed(()) *> release2.await *> ZIO.fail("boom")).exit.fork
          _ <- held2.await
          // Queue waiter 1 on a paused executor so it stays suspended after handoff.
          waiter1 <- ZIO.scoped[Any](pool.get.map(_.unwrap(classOf[StubConnection]))).onExecutor(executor).fork
          _ <- (ZIO.yieldNow *> ZIO.succeed(Option(tasks.poll()).foreach(_.run())))
            .repeatUntilZIO(_ => ConnectionPoolMetrics.waiting(name).value.map(g => g.value == 1.0 && tasks.isEmpty))
          waiter2 <- ZIO.scoped[Any](pool.get.map(_.unwrap(classOf[StubConnection]))).fork
          _ <- queuedRequests(name, 2)
          // Return a reusable connection (for waiter 1), then discard the other (for waiter 2).
          _ <- release1.succeed(()) *> holder1.join
          _ <- release2.succeed(()) *> holder2.join
          // Waiter 2 runs before waiter 1 resumes and must not take the reserved connection.
          waiter2Result <- waiter2.await
          _ <- (ZIO.yieldNow *> ZIO.succeed(Option(tasks.poll()).foreach(_.run())))
            .repeatUntilZIO(_ => waiter1.poll.map(_.nonEmpty && tasks.isEmpty))
          waiter1Result <- waiter1.await
        } yield {
          assertTrue(waiter1Result == Exit.succeed(first)) &&
          assertTrue(waiter2Result == Exit.fail(error))
        }
      },
      test("cancelling a queued request after handoff passes its reserved connection to the next waiter") {
        val name = "cancelled-handoff"
        val error = DatabaseError.Connection.Transient(new SQLTransientConnectionException("db down"))
        val first = new StubConnection(_ => true)
        for {
          tasks <- ZIO.succeed(new ConcurrentLinkedQueue[Runnable])
          executor = zio.Executor.fromJavaExecutor(task => {
            val _ = tasks.add(task)
          })
          attempts <- Ref.make(0)
          create = attempts.updateAndGet(_ + 1).flatMap {
            case 1 => ZIO.succeed(first)
            case _ => ZIO.fail(error)
          }
          pool <- ConnectionPool.create(create, config.copy(name = name, size = 1, queueSize = 2))
          held <- Promise.make[Nothing, Unit]
          release <- Promise.make[Nothing, Unit]
          holder <- ZIO.scoped[Any](pool.get *> held.succeed(()) *> release.await).fork
          _ <- held.await
          waiter1 <- ZIO.scoped[Any](pool.get.map(_.unwrap(classOf[StubConnection]))).onExecutor(executor).fork
          _ <- (ZIO.yieldNow *> ZIO.succeed(Option(tasks.poll()).foreach(_.run())))
            .repeatUntilZIO(_ => ConnectionPoolMetrics.waiting(name).value.map(g => g.value == 1.0 && tasks.isEmpty))
          waiter2 <- ZIO.scoped[Any](pool.get.map(_.unwrap(classOf[StubConnection]))).fork
          _ <- queuedRequests(name, 2)
          // Hand the connection to waiter 1, then cancel waiter 1 before it resumes.
          _ <- release.succeed(()) *> holder.join
          _ <- waiter1.interruptFork
          _ <- (ZIO.yieldNow *> ZIO.succeed(Option(tasks.poll()).foreach(_.run())))
            .repeatUntilZIO(_ => waiter1.poll.map(_.nonEmpty && tasks.isEmpty))
          waiter1Result <- waiter1.await
          waiter2Result <- waiter2.await
          total <- attempts.get
        } yield {
          assertTrue(waiter1Result.isInterruptedOnly) &&
          assertTrue(waiter2Result == Exit.succeed(first)) &&
          assertTrue(total == 1)
        }
      },
      test("a queued request discards a reserved connection that expired during check-in") {
        val name = "expired-handoff"
        val validating = new CountDownLatch(1)
        val proceed = new CountDownLatch(1)
        val nanos = new AtomicLong(0L)
        ZIO.clock.flatMap { base =>
          ZIO.withClock(nanoTimeClock(base, nanos))(for {
            _ <- ZIO.addFinalizer(ZIO.succeed(proceed.countDown()))
            tuple <- recordingPool(config.copy(name = name, size = 1, queueSize = 1)) { i =>
              new StubConnection(_ => {
                if (i == 0) {
                  validating.countDown()
                  proceed.await(10, TimeUnit.SECONDS)
                } else true
              })
            }
            (pool, created) = tuple
            // Failure forces check-in validation after the lifetime check has passed.
            holder <- ZIO.scoped[Any](pool.get *> ZIO.fail("boom")).exit.fork
            started <- ZIO.attemptBlocking(validating.await(10, TimeUnit.SECONDS))
            waiter <- ZIO.scoped[Any](pool.get.map(_.unwrap(classOf[StubConnection]))).fork
            _ <- queuedRequests(name, 1)
            // Expire the connection while it is still being validated on check-in.
            _ <- ZIO.succeed(nanos.addAndGet(config.maxConnectionLifetime.toNanos))
            _ <- ZIO.succeed(proceed.countDown())
            _ <- holder.join
            received <- waiter.join
            connections <- awaitClosed(created, 1)
          } yield {
            assertTrue(started) &&
            assertTrue(connections.size == 2) &&
            assertTrue(connections.map(_.isClosed) == Chunk(true, false)) &&
            assertTrue(connections.lastOption.contains(received))
          })
        }
      },
      test("a queued request validates a reserved connection after a delayed handoff") {
        val name = "delayed-handoff-validation"
        val nanos = new AtomicLong(0L)
        ZIO.clock.flatMap { base =>
          ZIO.withClock(nanoTimeClock(base, nanos))(for {
            tasks <- ZIO.succeed(new ConcurrentLinkedQueue[Runnable])
            executor = zio.Executor.fromJavaExecutor(task => {
              val _ = tasks.add(task)
            })
            tuple <- recordingPool(config.copy(name = name, size = 1, queueSize = 1)) { i =>
              new StubConnection(_ => i != 0)
            }
            (pool, created) = tuple
            held <- Promise.make[Nothing, Unit]
            release <- Promise.make[Nothing, Unit]
            holder <- ZIO.scoped[Any](pool.get *> held.succeed(()) *> release.await).fork
            _ <- held.await
            waiter <- ZIO.scoped[Any](pool.get.map(_.unwrap(classOf[StubConnection]))).onExecutor(executor).fork
            _ <- (ZIO.yieldNow *> ZIO.succeed(Option(tasks.poll()).foreach(_.run())))
              .repeatUntilZIO(_ => ConnectionPoolMetrics.waiting(name).value.map(g => g.value == 1.0 && tasks.isEmpty))
            // Hand the connection to the waiter, then delay past the 500 ms bypass window before it resumes.
            _ <- release.succeed(()) *> holder.join
            _ <- ZIO.succeed(nanos.addAndGet(1.second.toNanos))
            _ <- (ZIO.yieldNow *> ZIO.succeed(Option(tasks.poll()).foreach(_.run())))
              .repeatUntilZIO(_ =>
                waiter.poll.zipWith(created)((done, conns) => done.nonEmpty && conns.headOption.exists(_.isClosed) && tasks.isEmpty),
              )
            received <- waiter.join
            connections <- created
          } yield {
            assertTrue(connections.size == 2) &&
            assertTrue(connections.map(_.isClosed) == Chunk(true, false)) &&
            assertTrue(connections.lastOption.contains(received))
          })
        }
      },
    ),
    test("a newly created connection is not discarded before its first checkout") {
      val clock = steppingClock(2L)
      ZIO.withClock(clock)(for {
        createdRef <- Ref.make(0)
        create = createdRef.update(_ + 1).as(new StubConnection(_ => true))
        pool <- ConnectionPool.create(
          create,
          config.copy(size = 1, maxConnectionLifetime = Duration.ofNanos(1)),
        )
        result <- ZIO.scoped[Any](pool.get).exit
        created <- createdRef.get
      } yield {
        assertTrue(result.isSuccess) &&
        assertTrue(created == 1)
      })
    },
    suite("check-in concurrency")(
      test("a connection occupies pool capacity until check-in completes") {
        val validating = new CountDownLatch(1)
        val proceed = new CountDownLatch(1)
        val create = ZIO.succeed(new StubConnection(_ => {
          validating.countDown()
          val _ = proceed.await(10, TimeUnit.SECONDS)
          true
        }))
        for {
          pool <- ConnectionPool.create(create, config.copy(name = "check-in-capacity", size = 1, queueSize = 1))
          // a failure validates the connection before it is returned to the pool
          holder <- ZIO.scoped[Any](pool.get *> ZIO.fail(new RuntimeException("boom"))).exit.fork
          validatingStarted <- ZIO.attemptBlocking(validating.await(10, TimeUnit.SECONDS))
          rejected <- requestWithQueueFull(pool, "check-in-capacity")
          _ <- ZIO.succeed(proceed.countDown())
          _ <- holder.join
          acquired <- ZIO.scoped[Any](pool.get).exit
        } yield {
          assertTrue(validatingStarted) &&
          assertTrue(rejected == Exit.fail(DatabaseError.Connection.Rejected(1))) &&
          assertTrue(acquired.isSuccess)
        }
      },
      test("a connection is reset before it is returned when finalizers run in parallel") {
        val resetting = new CountDownLatch(1)
        val proceed = new CountDownLatch(1)
        val create = ZIO.succeed(new StubConnection(_ => true) {
          override def clearWarnings(): Unit = {
            resetting.countDown()
            val _ = proceed.await(10, TimeUnit.SECONDS)
          }
        })
        for {
          pool <- ConnectionPool.create(create, config.copy(name = "parallel-finalizers", size = 1, queueSize = 1))
          holder <- ZIO.scoped[Any](ZIO.parallelFinalizers(pool.get)).fork
          resettingStarted <- ZIO.attemptBlocking(resetting.await(10, TimeUnit.SECONDS))
          // can only get the connection once the reset has finished
          next <- ZIO.scoped[Any](pool.get).fork
          _ <- queuedRequests("parallel-finalizers", 1)
          early <- next.poll
          _ <- ZIO.succeed(proceed.countDown())
          _ <- holder.join
          _ <- next.join
        } yield {
          assertTrue(resettingStarted) &&
          assertTrue(early.isEmpty)
        }
      },
    ),
    suite("interruption")(
      test("a connection invalidated by an interrupted request is replaced for the next request") {
        for {
          createdRef <- Ref.make(0)
          create = createdRef.update(_ + 1).as(new StubConnection(_ => true))
          pool <- ConnectionPool.create(create, config.copy(size = 1, alwaysInvalidateOnFailure = true))
          held <- Promise.make[Nothing, Unit]
          holder <- ZIO.scoped[Any](pool.get *> held.succeed(()) *> ZIO.never).fork
          _ <- held.await
          _ <- holder.interrupt
          next <- ZIO.scoped[Any](pool.get).exit
          created <- createdRef.get
        } yield {
          assertTrue(next.isSuccess) &&
          assertTrue(created == 2)
        }
      },
      test("a request interrupted while waiting does not interrupt the next request") {
        for {
          _ <- ZIO.unit
          create = ZIO.succeed(new StubConnection(_ => true))
          pool <- ConnectionPool.create(create, config.copy(name = "interrupted-waiter", size = 1, alwaysInvalidateOnFailure = true))
          held <- Promise.make[Nothing, Unit]
          finish <- Promise.make[Nothing, Unit]
          holder <- ZIO.scoped[Any](pool.get *> held.succeed(()) *> finish.await *> ZIO.fail(new RuntimeException("boom"))).exit.fork
          _ <- held.await
          waiter <- ZIO.scoped[Any](pool.get).fork
          _ <- queuedRequests("interrupted-waiter", 1)
          _ <- waiter.interrupt
          _ <- finish.succeed(())
          _ <- holder.join
          next <- ZIO.scoped[Any](pool.get).exit
        } yield {
          assertTrue(next.isSuccess)
        }
      },
      test("interrupted requests do not leak connections or demand") {
        for {
          _ <- ZIO.unit
          create = ZIO.succeed(new StubConnection(_ => true))
          pool <- ConnectionPool.create(create, config.copy(size = 1))
          _ <- ZIO.foreachDiscard(1 to 500) { _ =>
            ZIO.scoped[Any](pool.get *> ZIO.never).fork.flatMap(f => ZIO.yieldNow *> f.interrupt)
          }
          acquired <- ZIO.scoped[Any](pool.get).exit
        } yield {
          assertTrue(acquired.isSuccess)
        }
      },
      test("interrupting an active request returns a valid connection to the pool") {
        val validations = new AtomicInteger(0)
        for {
          tuple <- recordingPool() { _ =>
            new StubConnection(_ => {
              val _ = validations.incrementAndGet()
              true
            })
          }
          (pool, created) = tuple
          acquired <- Promise.make[Nothing, Unit]
          holder <- ZIO.scoped[Any](pool.get *> acquired.succeed(()) *> ZIO.never).fork
          _ <- acquired.await
          interrupted <- holder.interrupt
          next <- ZIO.scoped[Any](pool.get).exit
          created <- created
        } yield {
          assertTrue(interrupted.isInterruptedOnly) &&
          assertTrue(next.isSuccess) &&
          assertTrue(validations.get == 1) &&
          assertTrue(created.map(_.isClosed) == Chunk(false))
        }
      },
    ),
    test("connections are only created for a request that needs one") {
      for {
        createdRef <- Ref.make(0)
        create = createdRef.update(_ + 1).as(new StubConnection(_ => true))
        pool <- ConnectionPool.create(create, config)
        createdUpFront <- createdRef.get
        _ <- ZIO.scoped[Any](pool.get)
        _ <- ZIO.scoped[Any](pool.get)
        created <- createdRef.get
      } yield {
        assertTrue(createdUpFront == 0) &&
        assertTrue(created == 1)
      }
    },
    test("validation and close failures during check-in are logged") {
      for {
        tuple <- recordingPool() { _ =>
          new StubConnection(_ => true) {
            override def isValid(timeout: Int): Boolean = throw new SQLException("validation failed")
            override def close(): Unit = throw new SQLException("close failed")
          }
        }
        (pool, _) = tuple
        // a failure validates the connection, which fails, so it is discarded and closing it fails
        _ <- ZIO.scoped[Any](pool.get *> ZIO.fail(new RuntimeException("boom"))).either
        // the close runs in the background
        logged <- (ZIO.yieldNow *> ZTestLogger.logOutput).repeatUntil(_.exists(_.message() == "Could not close connection"))
      } yield {
        def failedWith(cause: zio.Cause[Any], message: String) = cause.failureOption.exists { error =>
          error.isInstanceOf[Throwable] && error.asInstanceOf[Throwable].getMessage == message
        }
        val warnings = logged.filter(_.logLevel == LogLevel.Warning)
        assertTrue(warnings.exists(e => e.message() == "Could not validate connection" && failedWith(e.cause, "validation failed"))) &&
        assertTrue(warnings.exists(e => e.message() == "Could not close connection" && failedWith(e.cause, "close failed")))
      }
    },
    suite("connection creation interruption")(
      test("requests waiting for connection creation are counted until checkout completes") {
        val name = "waiting-for-connection-creation"
        for {
          connecting <- Promise.make[Nothing, Unit]
          opened <- Promise.make[Nothing, Unit]
          acquired <- Promise.make[Nothing, Unit]
          finish <- Promise.make[Nothing, Unit]
          create = connecting.succeed(()) *> opened.await.as(new StubConnection(_ => true))
          pool <- ConnectionPool.create(create, config.copy(name = name, size = 1))
          request <- ZIO.scoped[Any](pool.get *> acquired.succeed(()) *> finish.await).fork
          _ <- connecting.await
          waitingDuringCreation <- ConnectionPoolMetrics.waiting(name).value
          inUseDuringCreation <- ConnectionPoolMetrics.inUse(name).value
          _ <- opened.succeed(()) *> acquired.await
          waitingAfterCheckout <- ConnectionPoolMetrics.waiting(name).value
          inUseAfterCheckout <- ConnectionPoolMetrics.inUse(name).value
          _ <- finish.succeed(()) *> request.join
          waitingAfterReturn <- ConnectionPoolMetrics.waiting(name).value
          inUseAfterReturn <- ConnectionPoolMetrics.inUse(name).value
        } yield {
          assertTrue(waitingDuringCreation.value == 1.0) &&
          assertTrue(inUseDuringCreation.value == 0.0) &&
          assertTrue(waitingAfterCheckout.value == 0.0) &&
          assertTrue(inUseAfterCheckout.value == 1.0) &&
          assertTrue(waitingAfterReturn.value == 0.0) &&
          assertTrue(inUseAfterReturn.value == 0.0)
        }
      },
      test("an interrupted request leaves connection creation running for the next request") {
        for {
          connecting <- Promise.make[Nothing, Unit]
          opened <- Promise.make[Nothing, Unit]
          createdRef <- Ref.make(0)
          create = connecting.succeed(()) *> opened.await *> createdRef.update(_ + 1).as(new StubConnection(_ => true))
          pool <- ConnectionPool.create(create, config.copy(name = "abandoned-creation", size = 1, queueSize = 1))
          request <- ZIO.scoped[Any](pool.get).fork
          _ <- connecting.await
          // does not wait for the connection to be created
          gaveUp <- request.interrupt
          // the attempt still holds the only connection
          rejected <- requestWithQueueFull(pool, "abandoned-creation")
          _ <- opened.succeed(())
          next <- ZIO.scoped[Any](pool.get).exit
          created <- createdRef.get
        } yield {
          assertTrue(gaveUp.isInterruptedOnly) &&
          assertTrue(rejected == Exit.fail(DatabaseError.Connection.Rejected(1))) &&
          assertTrue(
            DatabaseError.Connection.Rejected(1).getMessage ==
              "No connection available, all connections are in use or being created and the queue of 1 waiting request is full",
          ) &&
          assertTrue(next.isSuccess) &&
          assertTrue(created == 1)
        }
      },
      test("a connection creation is counted as creating until it finishes, also once abandoned") {
        val name = "abandoned-creation-creating"
        for {
          connecting <- Promise.make[Nothing, Unit]
          opened <- Promise.make[Nothing, Unit]
          create = connecting.succeed(()) *> opened.await.as(new StubConnection(_ => true))
          pool <- ConnectionPool.create(create, config.copy(name = name, size = 1))
          request <- ZIO.scoped[Any](pool.get).fork
          _ <- connecting.await
          creatingWaited <- ConnectionPoolMetrics.creating(name).value
          _ <- request.interrupt
          waitingAbandoned <- ConnectionPoolMetrics.waiting(name).value
          inUseAbandoned <- ConnectionPoolMetrics.inUse(name).value
          creatingAbandoned <- ConnectionPoolMetrics.creating(name).value
          _ <- opened.succeed(())
          next <- ZIO.scoped[Any](pool.get).exit
          creatingSettled <- ConnectionPoolMetrics.creating(name).value
        } yield {
          assertTrue(creatingWaited.value == 1.0) &&
          assertTrue(waitingAbandoned.value == 0.0) &&
          assertTrue(inUseAbandoned.value == 0.0) &&
          assertTrue(creatingAbandoned.value == 1.0) &&
          assertTrue(next.isSuccess) &&
          assertTrue(creatingSettled.value == 0.0)
        }
      },
      test("a timeout while creating a connection is returned to the request") {
        val timedOut = DatabaseError.Connection.Transient(new SQLTransientConnectionException("timed out"))
        for {
          _ <- ZIO.unit
          create = ZIO.never.interruptible.timeoutFail(timedOut)(1.second)
          pool <- ConnectionPool.create(create, config.copy(size = 1))
          // the timeout can only fire if it can interrupt the attempt
          timeOut = ZIO.scoped[Any](pool.get).fork.flatMap { request =>
            sleepingFor(1.second) *> TestClock.adjust(1.second) *> request.await
          }
          result <- timeOut
          _ <- TestClock.adjust(10.millis)
          next <- timeOut
        } yield {
          assertTrue(result == Exit.fail(timedOut)) &&
          assertTrue(next == Exit.fail(timedOut))
        }
      },
      test("an interruption from connection creation releases its slot before the request returns") {
        for {
          attempts <- Ref.make(0)
          create = attempts.updateAndGet(_ + 1).flatMap { attempt =>
            if (attempt == 1) ZIO.interrupt else ZIO.succeed(new StubConnection(_ => true))
          }
          pool <- ConnectionPool.create(create, config.copy(size = 1, queueSize = 0))
          first <- ZIO.scoped[Any](pool.get).exit
          // with no queue, this is rejected unless the slot is already free
          next <- ZIO.scoped[Any](pool.get).exit
          logged <- ZTestLogger.logOutput
        } yield {
          assertTrue(first.isInterruptedOnly) &&
          assertTrue(next.isSuccess) &&
          assertTrue(!logged.exists(_.message() == "Could not create connection"))
        }
      },
      test("a creation failure that carries an interruption is returned to the request without being logged") {
        val error = DatabaseError.Connection.Transient(new SQLTransientConnectionException("failed"))
        val cause = zio.Cause.fail(error) ++ zio.Cause.interrupt(zio.FiberId.None)
        for {
          attempts <- Ref.make(0)
          create = attempts.updateAndGet(_ + 1).flatMap { attempt =>
            if (attempt == 1) ZIO.failCause(cause) else ZIO.succeed(new StubConnection(_ => true))
          }
          pool <- ConnectionPool.create(create, config.copy(size = 1, queueSize = 0))
          first <- ZIO.scoped[Any](pool.get).exit
          _ <- TestClock.adjust(10.millis)
          // with no queue, this is rejected unless the slot is already free
          next <- ZIO.scoped[Any](pool.get).exit
          logged <- ZTestLogger.logOutput
        } yield {
          assertTrue(first.causeOption.exists(c => c.failureOption.contains(error) && c.isInterrupted)) &&
          assertTrue(next.isSuccess) &&
          assertTrue(!logged.exists(_.message() == "Could not create connection"))
        }
      },
      test("a failure or defect after interruption is logged and releases pool capacity") {
        def run(
          first: ZIO[Any, DatabaseError.Connection, Connection],
        ): ZIO[
          Scope,
          Nothing,
          (Exit[DatabaseError.Connection, Connection], Exit[DatabaseError.Connection, Connection], Int),
        ] = for {
          connecting <- Promise.make[Nothing, Unit]
          proceed <- Promise.make[Nothing, Unit]
          attempts <- Ref.make(0)
          create = attempts.updateAndGet(_ + 1).flatMap { attempt =>
            if (attempt == 1) connecting.succeed(()) *> proceed.await *> first
            else ZIO.succeed(new StubConnection(_ => true))
          }
          pool <- ConnectionPool.create(create, config.copy(size = 1))
          request <- ZIO.scoped[Any](pool.get).fork
          _ <- connecting.await
          interrupted <- request.interrupt
          _ <- proceed.succeed(())
          retry <- ZIO.scoped[Any](pool.get).exit.fork
          _ <- sleepingFor(10.millis) *> TestClock.adjust(10.millis)
          next <- retry.join
          attempts <- attempts.get
        } yield (interrupted, next, attempts)

        val error = DatabaseError.Connection.Transient(new SQLTransientConnectionException("failed"))
        val defect = new RuntimeException("boom")
        for {
          failed <- run(ZIO.fail(error))
          (failedInterruption, failedNext, failedAttempts) = failed
          defective <- run(ZIO.die(defect))
          (defectInterruption, defectNext, defectAttempts) = defective
          logged <- ZTestLogger.logOutput
        } yield {
          val warnings = logged.filter(_.message() == "Could not create connection")
          assertTrue(failedInterruption.isInterruptedOnly) &&
          assertTrue(defectInterruption.isInterruptedOnly) &&
          assertTrue(failedNext.isSuccess) &&
          assertTrue(defectNext.isSuccess) &&
          assertTrue(failedAttempts == 2) &&
          assertTrue(defectAttempts == 2) &&
          assertTrue(warnings.exists(_.cause.failureOption.contains(error))) &&
          assertTrue(warnings.exists(_.cause.dieOption.contains(defect)))
        }
      },
      test("a failure or defect published just before interruption is logged and releases pool capacity") {
        def run(first: ZIO[Any, DatabaseError.Connection, Connection]) = for {
          tasks <- ZIO.succeed(new ConcurrentLinkedQueue[Runnable])
          executor = zio.Executor.fromJavaExecutor(task => {
            val _ = tasks.add(task)
          })
          connecting <- Promise.make[Nothing, Unit]
          proceed <- Promise.make[Nothing, Unit]
          attempts <- Ref.make(0)
          create = attempts.updateAndGet(_ + 1).flatMap { attempt =>
            if (attempt == 1) connecting.succeed(()) *> proceed.await *> first
            else ZIO.succeed(new StubConnection(_ => true))
          }
          pool <- ConnectionPool.create(create, config.copy(size = 1))
          request <- ZIO.scoped[Any](pool.get).onExecutor(executor).fork
          // Run the request and creator fibers until both are suspended on their promises.
          _ <- (ZIO.yieldNow *> ZIO.succeed(Option(tasks.poll()).foreach(_.run())))
            .repeatUntilZIO(_ => connecting.isDone.map(_ && tasks.isEmpty))
          _ <- proceed.succeed(())
          // Let the creator publish its failure while the request's continuation
          // stays queued on the paused executor, then interrupt the request.
          _ <- eventually(!tasks.isEmpty)
          _ <- request.interruptFork
          _ <- (ZIO.yieldNow *> ZIO.succeed(Option(tasks.poll()).foreach(_.run())))
            .repeatUntilZIO(_ => request.poll.map(_.nonEmpty && tasks.isEmpty))
          interrupted <- request.await
          retry <- ZIO.scoped[Any](pool.get).exit.fork
          _ <- sleepingFor(10.millis) *> TestClock.adjust(10.millis)
          next <- retry.join
          attempts <- attempts.get
        } yield (interrupted, next, attempts)

        val error = DatabaseError.Connection.Transient(new SQLTransientConnectionException("late failure"))
        val defect = new RuntimeException("late defect")
        for {
          failed <- run(ZIO.fail(error))
          (failedInterruption, failedNext, failedAttempts) = failed
          defective <- run(ZIO.die(defect))
          (defectInterruption, defectNext, defectAttempts) = defective
          logged <- ZTestLogger.logOutput
        } yield {
          val warnings = logged.filter(e => e.logLevel == LogLevel.Warning && e.message() == "Could not create connection")
          assertTrue(failedInterruption.isInterruptedOnly) &&
          assertTrue(defectInterruption.isInterruptedOnly) &&
          assertTrue(failedNext.isSuccess) &&
          assertTrue(defectNext.isSuccess) &&
          assertTrue(failedAttempts == 2) &&
          assertTrue(defectAttempts == 2) &&
          assertTrue(warnings.count(_.cause.failureOption.contains(error)) == 1) &&
          assertTrue(warnings.count(_.cause.dieOption.contains(defect)) == 1)
        }
      },
      test("abandoned connection creation settles after the borrower's executor is shut down") {
        val first = new StubConnection(_ => true)
        for {
          connecting <- Promise.make[Nothing, Unit]
          proceed <- Promise.make[Nothing, Unit]
          attempts <- Ref.make(0)
          create = attempts.updateAndGet(_ + 1).flatMap {
            case 1 => connecting.succeed(()) *> proceed.await.as(first)
            case _ => ZIO.succeed(new StubConnection(_ => true))
          }
          pool <- ConnectionPool.create(create, config.copy(size = 1, queueSize = 0))
          service <- ZIO.acquireRelease(ZIO.succeed(Executors.newSingleThreadExecutor()))(es => ZIO.succeed(es.shutdownNow()).unit)
          borrowerExecutor = zio.Executor.fromJavaExecutor(service)
          request <- ZIO.scoped[Any](pool.get).onExecutor(borrowerExecutor).fork
          _ <- connecting.await
          gaveUp <- request.interrupt
          _ <- ZIO.succeed(service.shutdownNow())
          terminated <- ZIO.attemptBlocking(service.awaitTermination(10, TimeUnit.SECONDS))
          _ <- proceed.succeed(())
          next <- (ZIO.yieldNow *> ZIO.scoped[Any](pool.get.map(_.unwrap(classOf[StubConnection]))).exit).repeatUntil(_.isSuccess)
          total <- attempts.get
        } yield {
          assertTrue(gaveUp.isInterruptedOnly) &&
          assertTrue(terminated) &&
          assertTrue(next == Exit.succeed(first)) &&
          assertTrue(total == 1)
        }
      },
    ),
    test("neither checkout nor shutdown waits for an expired connection to close") {
      val closing = new CountDownLatch(1)
      val proceed = new CountDownLatch(1)
      // The lifetime ends by moving nanoTime, adjusting the test clock would
      // wait for the blocked close.
      val nanos = new AtomicLong(0L)
      ZIO.clock.flatMap { base =>
        ZIO.withClock(nanoTimeClock(base, nanos))(for {
          scope <- ZIO.acquireRelease(Scope.make)(_.close(Exit.unit))
          _ <- ZIO.addFinalizer(ZIO.succeed(proceed.countDown()))
          tuple <- scope.extend[Any](recordingPool() { i =>
            if (i == 0) blockingClose(closing, proceed) else new StubConnection(_ => true)
          })
          (pool, created) = tuple
          _ <- ZIO.scoped[Any](pool.get)
          _ <- ZIO.succeed(nanos.addAndGet(config.maxConnectionLifetime.toNanos))
          // checkout discards the expired connection, the close holds no slot,
          // so a connection is created in the only slot while it runs
          next <- ZIO.scoped[Any](pool.get).exit
          closeStarted <- ZIO.attemptBlocking(closing.await(10, TimeUnit.SECONDS))
          // Use live time because the JDBC close is blocked on a real thread.
          shutdown <- Live.live(scope.close(Exit.unit).timeout(5.seconds))
          created <- created
        } yield {
          assertTrue(next.isSuccess) &&
          assertTrue(closeStarted) &&
          assertTrue(shutdown.isDefined) &&
          assertTrue(created.size == 2) &&
          // the expired connection is still closing, shutdown closed the idle one
          assertTrue(created.map(_.isClosed) == Chunk(false, true))
        })
      }
    },
    test("neither check-in nor shutdown waits for an invalidated connection to close") {
      val name = "invalidated-background-close"
      val closing = new CountDownLatch(1)
      val proceed = new CountDownLatch(1)
      for {
        scope <- ZIO.acquireRelease(Scope.make)(_.close(Exit.unit))
        _ <- ZIO.addFinalizer(ZIO.succeed(proceed.countDown()))
        tuple <- scope.extend[Any](recordingPool(config.copy(name = name, size = 1, alwaysInvalidateOnFailure = true)) { i =>
          if (i == 0) blockingClose(closing, proceed) else new StubConnection(_ => true)
        })
        (pool, created) = tuple
        // the failure invalidates the connection, check-in returns while it closes
        failed <- ZIO.scoped[Any](pool.get *> ZIO.fail("boom")).exit
        invalidatedCount <- ConnectionPoolMetrics.invalidated(name).value
        closeStarted <- ZIO.attemptBlocking(closing.await(10, TimeUnit.SECONDS))
        // the close holds no slot, so the only slot is free for the next request
        next <- ZIO.scoped[Any](pool.get).exit
        // Use live time because the JDBC close is blocked on a real thread.
        shutdown <- Live.live(scope.close(Exit.unit).timeout(5.seconds))
        created <- created
      } yield {
        assertTrue(failed == Exit.fail("boom")) &&
        assertTrue(invalidatedCount.count == 1.0) &&
        assertTrue(closeStarted) &&
        assertTrue(next.isSuccess) &&
        assertTrue(shutdown.isDefined) &&
        assertTrue(created.size == 2) &&
        // the invalidated connection is still closing, shutdown closed the idle one
        assertTrue(created.map(_.isClosed) == Chunk(false, true))
      }
    },
    suite("idle expiry")(
      test("an idle connection is closed when its lifetime ends") {
        for {
          tuple <- recordingPool()(_ => new StubConnection(_ => true))
          (pool, created) = tuple
          _ <- ZIO.scoped[Any](pool.get)
          // every lifetime is at least 90% of the maximum
          _ <- TestClock.adjust(config.maxConnectionLifetime.multipliedBy(8).dividedBy(10))
          beforeLifetime <- created.map(_.map(_.isClosed))
          _ <- TestClock.adjust(config.maxConnectionLifetime)
          afterLifetime <- awaitClosed(created, 1).map(_.map(_.isClosed))
          next <- ZIO.scoped[Any](pool.get).exit
          created <- created
        } yield {
          assertTrue(beforeLifetime == Chunk(false)) &&
          assertTrue(afterLifetime == Chunk(true)) &&
          assertTrue(next.isSuccess) &&
          assertTrue(created.map(_.isClosed) == Chunk(true, false))
        }
      },
      test("an expired idle connection is closed by the next sweep, 30 seconds after the last") {
        val nanos = new AtomicLong(0L)
        ZIO.clock.flatMap { base =>
          ZIO.withClock(nanoTimeClock(base, nanos))(for {
            tuple <- recordingPool()(_ => new StubConnection(_ => true))
            (pool, created) = tuple
            _ <- ZIO.scoped[Any](pool.get)
            // the first sweep has run, the sweeper sleeps until the next
            _ <- sleepingFor(30.seconds)
            _ <- ZIO.succeed(nanos.addAndGet(config.maxConnectionLifetime.toNanos))
            _ <- TestClock.adjust(29.seconds)
            beforeSweep <- created.map(_.map(_.isClosed))
            _ <- TestClock.adjust(1.second)
            afterSweep <- awaitClosed(created, 1).map(_.map(_.isClosed))
          } yield {
            assertTrue(beforeSweep == Chunk(false)) &&
            assertTrue(afterSweep == Chunk(true))
          })
        }
      },
      test("a connection in use when its lifetime ends is closed at check-in") {
        for {
          tuple <- recordingPool()(_ => new StubConnection(_ => true))
          (pool, created) = tuple
          inUse <- ZIO.scoped[Any] {
            pool.get *> TestClock.adjust(config.maxConnectionLifetime) *> created.map(_.map(_.isClosed))
          }
          created <- awaitClosed(created, 1)
        } yield {
          assertTrue(inUse == Chunk(false)) &&
          assertTrue(created.map(_.isClosed) == Chunk(true))
        }
      },
      test("a connection whose lifetime ends during check-in is closed once idle") {
        val validating = new CountDownLatch(1)
        val proceed = new CountDownLatch(1)
        // The lifetime ends by moving nanoTime, adjusting the test clock would
        // wait for the blocked validation.
        val nanos = new AtomicLong(0L)
        ZIO.clock.flatMap { base =>
          ZIO.withClock(nanoTimeClock(base, nanos))(for {
            _ <- ZIO.addFinalizer(ZIO.succeed(proceed.countDown()))
            tuple <- recordingPool() { _ =>
              new StubConnection(_ => {
                validating.countDown()
                proceed.await(10, TimeUnit.SECONDS)
              })
            }
            (pool, created) = tuple
            // the first sweep has run, the sweeper sleeps until the next
            _ <- sleepingFor(30.seconds)
            // the failure makes check-in validate the connection, which blocks
            request <- ZIO.scoped[Any](pool.get *> ZIO.fail("boom")).exit.fork
            validated <- ZIO.attemptBlocking(validating.await(10, TimeUnit.SECONDS))
            // the age check has passed, the lifetime ends while validating
            _ <- ZIO.succeed(nanos.addAndGet(config.maxConnectionLifetime.toNanos))
            _ <- ZIO.succeed(proceed.countDown())
            failed <- request.join
            idle <- created.map(_.map(_.isClosed))
            // the sweeper closes it the next time it runs
            _ <- TestClock.adjust(30.seconds)
            created <- awaitClosed(created, 1)
          } yield {
            assertTrue(validated) &&
            assertTrue(failed == Exit.fail("boom")) &&
            assertTrue(idle == Chunk(false)) &&
            assertTrue(created.map(_.isClosed) == Chunk(true))
          })
        }
      },
    ),
    test("invalid config is rejected") {
      val create = ZIO.succeed(new StubConnection(_ => true))
      def isIllegalArgument(exit: Exit[Nothing, ConnectionPool]) =
        exit.causeOption.flatMap(_.dieOption).exists(_.isInstanceOf[IllegalArgumentException])
      for {
        size <- ZIO.scoped[Any](ConnectionPool.create(create, config.copy(size = 0))).exit
        queueSize <- ZIO.scoped[Any](ConnectionPool.create(create, config.copy(queueSize = -1))).exit
        lifetimes <- ZIO.foreach(List(Duration.ZERO, Duration.ofSeconds(-1), Duration.ofDays(365).plusNanos(1))) { d =>
          ZIO.scoped[Any](ConnectionPool.create(create, config.copy(maxConnectionLifetime = d))).exit
        }
        longest <- ZIO.scoped[Any](ConnectionPool.create(create, config.copy(maxConnectionLifetime = Duration.ofDays(365)))).exit
      } yield {
        assertTrue(longest.isSuccess) &&
        assertTrue(isIllegalArgument(size)) &&
        assertTrue(isIllegalArgument(queueSize)) &&
        assertTrue(lifetimes.forall(isIllegalArgument))
      }
    },
  ) @@ TestAspect.timeout(15.seconds)

  /**
   * Waits until `pool` reports exactly `n` waiting requests.
   *
   * Use a unique pool name because pools with the same name share a gauge. The
   * gauge counts requests until checkout completes. To measure queue length,
   * keep all slots occupied by requests that have finished checkout or stopped
   * waiting.
   */
  private def queuedRequests(pool: String, n: Int) = {
    (ZIO.yieldNow *> ConnectionPoolMetrics.waiting(pool).value).repeatUntil(_.value == n.toDouble)
  }

  /**
   * Waits for new checkouts to fail with `Closed` and for the shutdown fiber
   * `closing` to suspend.
   *
   * Keep every slot occupied and leave no idle connections. This prevents the
   * probe from acquiring a connection and rules out shutdown waiting for idle
   * connections to close.
   */
  private def shutdownWaiting(pool: ConnectionPool, closing: Fiber.Runtime[Any, Any]) = {
    val closed = Exit.fail(DatabaseError.Connection.Closed())
    ZIO.scoped[Any](pool.get).fork.flatMap(_.await).repeatUntil(_ == closed) *>
      (ZIO.yieldNow *> closing.status).repeatUntil {
        case _: Fiber.Status.Suspended => true
        case _ => false
      }
  }

  /**
   * Waits for any fiber to schedule a wake-up exactly `duration` after the test
   * clock's current time. Use before advancing the test clock.
   */
  private def sleepingFor(duration: Duration) = for {
    now <- zio.Clock.instant
    _ <- (ZIO.yieldNow *> TestClock.sleeps).repeatUntil(_.contains(now.plus(duration)))
  } yield ()

  /**
   * Returns a connection whose `close()` signals `closing`, then waits up to 10
   * seconds for `proceed` before closing.
   */
  private def blockingClose(closing: CountDownLatch, proceed: CountDownLatch) = new StubConnection(_ => true) {
    override def close(): Unit = {
      closing.countDown()
      val _ = proceed.await(10, TimeUnit.SECONDS)
      super.close()
    }
  }

  /**
   * Fills the queue with one request and returns the `Exit` of a second
   * request. Interrupts the queued request as part of cleanup.
   *
   * Pass the pool's unique `name`, set `queueSize = 1`, and keep all slots
   * occupied so the second request is rejected.
   */
  private def requestWithQueueFull(pool: ConnectionPool, name: String) = for {
    queued <- ZIO.scoped[Any](pool.get).fork
    _ <- queuedRequests(name, 1)
    result <- ZIO.scoped[Any](pool.get).exit
    _ <- queued.interrupt
  } yield result

  /**
   * Waits until at least `n` connections are closed and returns all connections
   * in `created`.
   */
  private def awaitClosed(created: ZIO[Any, Nothing, Chunk[StubConnection]], n: Int) = {
    (ZIO.yieldNow *> created).repeatUntil(_.count(_.isClosed) >= n)
  }

  private def eventually(condition: => Boolean) = {
    (ZIO.yieldNow *> ZIO.succeed(condition)).repeatUntil(identity)
  }

  private def steppingClock(stepNanos: Long): zio.Clock = {
    val nanos = new AtomicLong(0L)
    zio.Clock.ClockJava(new java.time.Clock {
      override def getZone = java.time.ZoneOffset.UTC
      override def withZone(zone: ZoneId) = this
      override def instant() = Instant.ofEpochSecond(0L, nanos.getAndAdd(stepNanos))
    })
  }

  private def nanoTimeClock(base: zio.Clock, nanos: AtomicLong) = new zio.Clock {
    override def currentTime(unit: => TimeUnit)(using Trace) = base.currentTime(unit)
    override def currentTime(unit: => ChronoUnit)(using Trace, DummyImplicit) = base.currentTime(unit)
    override def currentDateTime(using Trace) = base.currentDateTime
    override def instant(using Trace) = base.instant
    override def javaClock(using Trace) = base.javaClock
    override def localDateTime(using Trace) = base.localDateTime
    override def nanoTime(using Trace) = ZIO.succeed(nanos.get)
    override def scheduler(using Trace) = base.scheduler
    override def sleep(duration: => Duration)(using Trace) = base.sleep(duration)
  }

  private def recordingPool(poolConfig: ConnectionPoolConfig = config.copy(size = 1))(connection: Int => StubConnection) = for {
    createdRef <- Ref.make(Chunk.empty[StubConnection])
    create = createdRef.modify { created =>
      val c = connection(created.size)
      (c, created :+ c)
    }
    pool <- ConnectionPool.create(create, poolConfig)
  } yield (pool, createdRef.get)
}
