// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package doobie

import cats.effect.kernel.Resource
import cats.effect.kernel.Sync
import cats.syntax.show.*
import doobie.free.KleisliInterpreter
import doobie.free.connection.ConnectionIO
import doobie.util.transactor.Strategy
import doobie.util.transactor.Transactor
import org.h2.jdbcx.JdbcConnectionPool
import zio.Chunk
import zio.Task
import zio.ZIO
import zio.ZLayer
import zio.durationInt
import zio.test.TestAspect
import zio.test.ZIOSpec

abstract class H2DatabaseSpec extends ZIOSpec[Transactor[Task]] { self =>
  protected implicit val instance: Sync[Task] = H2DatabaseSpec.instance

  def transact[A](io: ConnectionIO[A]): ZIO[Transactor[Task], Throwable, A] = {
    ZIO.serviceWithZIO[Transactor[Task]](_.trans(instance)(io))
  }

  implicit class ConnectionIOExtension[A](c: ConnectionIO[A]) {
    def transact: ZIO[Transactor[Task], Throwable, A] = self.transact(c)
  }

  override val bootstrap = H2DatabaseSpec.layer

  override def aspects = super.aspects ++ Chunk(
    TestAspect.samples(50), // default is 200
    TestAspect.timed,
    TestAspect.timeout(60.seconds),
    TestAspect.withLiveEnvironment,
  )
}

object H2DatabaseSpec {
  private val instance: Sync[Task] = zio.interop.catz.asyncInstance[Any]

  private val availableProcessors = Runtime.getRuntime.availableProcessors
  private val maxConnections = (availableProcessors * 2).max(4)

  val layer = ZLayer.scoped[Any](create("test_core"))

  private def create(database: String) = {
    import zio.interop.catz.zioResourceSyntax
    inMemoryPooled(database, maxConnections = maxConnections)(instance).toScopedZIO
  }

  private def inMemoryPooled[M[_]](
    database: String,
    maxConnections: Int,
    strategy: Strategy = Strategy.default,
  )(implicit M: Sync[M]): Resource[M, Transactor[M]] = {

    def createPool = {
      val pool = JdbcConnectionPool.create(show"jdbc:h2:mem:$database", "sa", "")
      pool.setMaxConnections(maxConnections)
      pool
    }

    for {
      pool <- Resource.make(M.delay(createPool)) { pool => M.delay(pool.dispose()) }
      conn = Resource.fromAutoCloseable(M.blocking { pool.getConnection })
      // keep a connection open, when all connections are closed the database will be shutdown
      _ <- conn
    } yield Transactor[M, Unit]((), _ => conn, KleisliInterpreter[M].ConnectionInterpreter, strategy)
  }
}
