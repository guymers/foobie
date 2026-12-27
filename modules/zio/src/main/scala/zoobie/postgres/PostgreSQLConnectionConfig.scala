package zoobie.postgres

import zoobie.Password

import java.util.Properties

/**
 * @param sslMode
 *   TLS policy for the connection. Use
 *   [[PostgreSQLConnectionConfig.SslMode.VerifyFull]] for remote connections
 *   where the server certificate can be verified.
 * @param properties
 *   additional driver properties, these override any defaults
 */
case class PostgreSQLConnectionConfig(
  host: String,
  port: Int = 5432,
  database: String,
  username: String,
  password: Password,
  applicationName: String,
  sslMode: PostgreSQLConnectionConfig.SslMode,
  readOnly: Boolean = false,
  properties: Map[String, String] = Map.empty,
) {
  val url = s"jdbc:postgresql://$host:${port.toString}/$database"

  def props: Properties = {
    val p = new java.util.Properties
    org.postgresql.PGProperty.PG_HOST.set(p, host)
    org.postgresql.PGProperty.PG_PORT.set(p, port)
    org.postgresql.PGProperty.PG_DBNAME.set(p, database)
    org.postgresql.PGProperty.USER.set(p, username)
    org.postgresql.PGProperty.PASSWORD.set(p, password.value)
    org.postgresql.PGProperty.APPLICATION_NAME.set(p, applicationName)
    org.postgresql.PGProperty.SSL_MODE.set(p, sslMode.value)

    if (readOnly) {
      org.postgresql.PGProperty.READ_ONLY.set(p, true)
      org.postgresql.PGProperty.READ_ONLY_MODE.set(p, "always")
    }

    properties.foreachEntry { case (k, v) => p.setProperty(k, v) }

    p
  }
}

object PostgreSQLConnectionConfig {

  enum SslMode(val value: String) {

    /** Only try a non-TLS connection. */
    case Disable extends SslMode("disable")

    /**
     * Try a non-TLS connection first; if that fails, try TLS without verifying
     * the server certificate.
     */
    case Allow extends SslMode("allow")

    /**
     * Try TLS first without verifying the server certificate; if that fails,
     * fall back to a non-TLS connection.
     */
    case Prefer extends SslMode("prefer")

    /**
     * Require TLS, without verifying the server certificate or hostname.
     */
    case Require extends SslMode("require")

    /**
     * Require TLS and verify that the server certificate is signed by a trusted
     * CA, without verifying the hostname.
     */
    case VerifyCA extends SslMode("verify-ca")

    /**
     * Require TLS and verify both the server certificate against a trusted CA
     * and the server hostname.
     */
    case VerifyFull extends SslMode("verify-full")
  }
}
