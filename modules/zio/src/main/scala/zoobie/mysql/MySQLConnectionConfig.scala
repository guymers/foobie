package zoobie.mysql

import zoobie.Password

import java.util.Properties

/**
 * @param sslMode
 *   TLS policy for the connection. Use
 *   [[MySQLConnectionConfig.SslMode.VerifyIdentity]] for remote connections
 *   where the server certificate can be verified.
 * @param properties
 *   additional driver properties, these override any defaults
 */
case class MySQLConnectionConfig(
  host: String,
  port: Int = 3306,
  database: String,
  username: String,
  password: Password,
  sslMode: MySQLConnectionConfig.SslMode,
  properties: Map[String, String] = Map.empty,
) {
  val url = s"jdbc:mysql://$host:${port.toString}/$database"

  @SuppressWarnings(Array("org.wartremover.warts.NonUnitStatements"))
  def props: Properties = {
    val p = new java.util.Properties
    p.setProperty("user", username)
    p.setProperty("password", password.value)
    p.setProperty("sslMode", sslMode.value)

    // By default, the driver sends every commit() and rollback() to the server. With this set it
    // uses the transaction state the server reports and skips them when no transaction is open.
    // ConnectionProxy rolls back every connection returned to the pool with auto-commit off, so
    // this avoids a round trip on return when that connection has no open transaction.
    p.setProperty("useLocalTransactionState", "true")

    // The driver default of 0 waits forever for the socket to connect, while the attempt holds
    // a pool slot and a blocking thread. Matches the PostgreSQL driver default of 10 seconds.
    p.setProperty("connectTimeout", "10000") // milliseconds

    properties.foreachEntry { case (k, v) => p.setProperty(k, v) }

    p
  }
}

object MySQLConnectionConfig {

  enum SslMode(val value: String) {

    /**
     * Establish an unencrypted connection.
     */
    case Disabled extends SslMode("DISABLED")

    /**
     * Use TLS if the server supports it without verifying the server
     * certificate; otherwise fall back to an unencrypted connection.
     */
    case Preferred extends SslMode("PREFERRED")

    /**
     * Require TLS, without verifying the server certificate or hostname.
     */
    case Required extends SslMode("REQUIRED")

    /**
     * Require TLS and verify that the server certificate is signed by a trusted
     * CA, without verifying the hostname.
     */
    case VerifyCA extends SslMode("VERIFY_CA")

    /**
     * Require TLS and verify both the server certificate against a trusted CA
     * and the server hostname.
     */
    case VerifyIdentity extends SslMode("VERIFY_IDENTITY")
  }
}
