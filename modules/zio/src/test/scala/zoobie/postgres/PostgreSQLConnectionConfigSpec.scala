package zoobie.postgres

import org.postgresql.PGProperty
import zio.test.ZIOSpecDefault
import zio.test.assertTrue
import zoobie.Password

object PostgreSQLConnectionConfigSpec extends ZIOSpecDefault {

  private val config = PostgreSQLConnectionConfig(
    host = "localhost",
    database = "db",
    username = "user",
    password = Password("password"),
    applicationName = "test",
  )

  override val spec = suite("PostgreSQLConnectionConfig")(
    test("preserves special characters in the database name") {
      val withSlash = config.copy(database = "my/db").props
      val withQuery = config.copy(database = "my?db").props
      assertTrue(PGProperty.PG_DBNAME.getOrDefault(withSlash) == "my/db") &&
      assertTrue(PGProperty.PG_DBNAME.getOrDefault(withQuery) == "my?db")
    },
    test("supplied properties take precedence over the defaults") {
      val props = config.copy(
        readOnly = true,
        properties = Map(
          PGProperty.PG_HOST.getName -> "db.internal",
          PGProperty.PG_PORT.getName -> "6432",
          PGProperty.PG_DBNAME.getName -> "override_db",
          PGProperty.READ_ONLY.getName -> "false",
        ),
      ).props
      val host = hostSpec(props)
      assertTrue(host.getHost == "db.internal") &&
      assertTrue(host.getPort == 6432) &&
      assertTrue(PGProperty.PG_DBNAME.getOrDefault(props) == "override_db") &&
      assertTrue(PGProperty.READ_ONLY.getOrDefault(props) == "false")
    },
    test("does not include password in toString") {
      val cfg = config.copy(password = Password("super-secret"))
      assertTrue(!cfg.toString.contains("super-secret")) &&
      assertTrue(PGProperty.PASSWORD.getOrDefault(cfg.props) == "super-secret")
    },
  )
}
