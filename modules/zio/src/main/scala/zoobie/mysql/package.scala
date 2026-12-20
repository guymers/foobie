package zoobie.mysql

import zio.Scope
import zio.ZIO
import zoobie.ConnectionPool
import zoobie.ConnectionPoolConfig
import zoobie.JdbcConnection

import java.util.concurrent.TimeUnit

def pool(
  config: MySQLConnectionConfig,
  poolConfig: ConnectionPoolConfig,
): ZIO[Scope, Nothing, ConnectionPool] = for {
  driver <- ZIO.succeed(new com.mysql.cj.jdbc.NonRegisteringDriver())
  // Connector/J only supports a JVM-wide login timeout via DriverManager.
  createConnection = JdbcConnection.connect(config.props, TimeUnit.MILLISECONDS)(driver.connect(config.url, _))
  pool <- ConnectionPool.create(createConnection, poolConfig)
} yield pool
