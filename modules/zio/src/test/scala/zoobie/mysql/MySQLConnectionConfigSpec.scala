package zoobie.mysql

import zio.test.ZIOSpecDefault
import zio.test.assertTrue
import zoobie.Password

object MySQLConnectionConfigSpec extends ZIOSpecDefault {

  private val config = MySQLConnectionConfig(
    host = "localhost",
    database = "db",
    username = "user",
    password = Password("password"),
    sslMode = MySQLConnectionConfig.SslMode.VerifyIdentity,
  )

  override val spec = suite("MySQLConnectionConfig")(
    test("sets sslMode from sslMode") {
      val results = MySQLConnectionConfig.SslMode.values.toList.map { mode =>
        val value = config.copy(sslMode = mode).props.getProperty("sslMode")
        (value, com.mysql.cj.conf.PropertyDefinitions.SslMode.valueOf(value).name)
      }
      assertTrue(results == MySQLConnectionConfig.SslMode.values.toList.map(m => (m.value, m.value)))
    },
    test("does not enable local transaction state by default") {
      assertTrue(!config.props.containsKey("useLocalTransactionState"))
    },
    test("uses a 10 second connect timeout by default") {
      assertTrue(config.props.getProperty("connectTimeout") == "10000")
    },
    test("supplied properties take precedence over the defaults") {
      val props = config.copy(
        properties = Map(
          "useLocalTransactionState" -> "true",
          "connectTimeout" -> "5000",
          "sslMode" -> "REQUIRED",
        ),
      ).props
      assertTrue(props.getProperty("useLocalTransactionState") == "true") &&
      assertTrue(props.getProperty("connectTimeout") == "5000") &&
      assertTrue(props.getProperty("sslMode") == "REQUIRED")
    },
    test("does not include password in toString") {
      val cfg = config.copy(password = Password("super-secret"))
      assertTrue(!cfg.toString.contains("super-secret")) &&
      assertTrue(cfg.props.getProperty("password") == "super-secret")
    },
  )
}
