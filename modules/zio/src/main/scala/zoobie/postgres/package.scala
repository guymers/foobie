package zoobie.postgres

import zio.Scope
import zio.ZIO
import zoobie.ConnectionPool
import zoobie.ConnectionPoolConfig
import zoobie.DatabaseError
import zoobie.JdbcConnection

import java.util.Properties
import java.util.concurrent.TimeUnit

def pool(
  config: PostgreSQLConnectionConfig,
  poolConfig: ConnectionPoolConfig,
): ZIO[Scope, Nothing, ConnectionPool] = {
  ConnectionPool.create(createConnection(config), poolConfig)
}

def postgis(
  config: PostgreSQLConnectionConfig,
  poolConfig: ConnectionPoolConfig,
): ZIO[Scope, Nothing, ConnectionPool] = {

  val create = createConnection(config).flatMap { conn =>
    ZIO.attempt {
      // see net.postgis.jdbc.DriverWrapper.TypesAdder80
      conn.addDataType("box2d", classOf[net.postgis.jdbc.PGbox2d])
      conn.addDataType("box3d", classOf[net.postgis.jdbc.PGbox3d])
      conn.addDataType("geometry", classOf[net.postgis.jdbc.PGgeometryLW])
      conn.addDataType("geography", classOf[net.postgis.jdbc.PGgeographyLW])
      conn
    }.mapError(DatabaseError.Connection(_)).onError(_ => JdbcConnection.close(conn))
  }

  ConnectionPool.create(create, poolConfig)
}

private[postgres] def hostSpec(props: Properties) = new org.postgresql.util.HostSpec(
  org.postgresql.PGProperty.PG_HOST.getOrDefault(props),
  org.postgresql.PGProperty.PG_PORT.getInt(props),
  org.postgresql.PGProperty.LOCAL_SOCKET_ADDRESS.getOrDefault(props),
)

private def createConnection(config: PostgreSQLConnectionConfig) =
  JdbcConnection.connect(config.props, TimeUnit.SECONDS) { props =>
    new org.postgresql.jdbc.PgConnection(Array(hostSpec(props)), props, config.url)
  }
