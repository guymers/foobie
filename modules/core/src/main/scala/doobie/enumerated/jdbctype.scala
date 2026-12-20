// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package doobie.enumerated

import cats.Show
import cats.kernel.Order
import cats.kernel.instances.int.*

import java.sql.Types.*
import java.util.Locale

/** @group Types */
enum JdbcType(val toInt: Int) {
  case Array extends JdbcType(ARRAY)
  case BigInt extends JdbcType(BIGINT)
  case Binary extends JdbcType(BINARY)
  case Bit extends JdbcType(BIT)
  case Blob extends JdbcType(BLOB)
  case Boolean extends JdbcType(BOOLEAN)
  case Char extends JdbcType(CHAR)
  case Clob extends JdbcType(CLOB)
  case DataLink extends JdbcType(DATALINK)
  case Date extends JdbcType(DATE)
  case Decimal extends JdbcType(DECIMAL)
  case Distinct extends JdbcType(DISTINCT)
  case Double extends JdbcType(DOUBLE)
  case Float extends JdbcType(FLOAT)
  case Integer extends JdbcType(INTEGER)
  case JavaObject extends JdbcType(JAVA_OBJECT)
  case LongnVarChar extends JdbcType(LONGNVARCHAR)
  case LongVarBinary extends JdbcType(LONGVARBINARY)
  case LongVarChar extends JdbcType(LONGVARCHAR)
  case NChar extends JdbcType(NCHAR)
  case NClob extends JdbcType(NCLOB)
  case Null extends JdbcType(NULL)
  case Numeric extends JdbcType(NUMERIC)
  case NVarChar extends JdbcType(NVARCHAR)
  case Other extends JdbcType(OTHER)
  case Real extends JdbcType(REAL)
  case Ref extends JdbcType(REF)
  case RefCursor extends JdbcType(REF_CURSOR)
  case RowId extends JdbcType(ROWID)
  case SmallInt extends JdbcType(SMALLINT)
  case SqlXml extends JdbcType(SQLXML)
  case Struct extends JdbcType(STRUCT)
  case Time extends JdbcType(TIME)
  case TimeWithTimezone extends JdbcType(TIME_WITH_TIMEZONE)
  case Timestamp extends JdbcType(TIMESTAMP)
  case TimestampWithTimezone extends JdbcType(TIMESTAMP_WITH_TIMEZONE)
  case TinyInt extends JdbcType(TINYINT)
  case VarBinary extends JdbcType(VARBINARY)
  case VarChar extends JdbcType(VARCHAR)

  /** MS-SQL Specific */
  case MsSqlDateTimeOffset extends JdbcType(-155)

  /** MS-SQL Specific */
  case MsSqlVariant extends JdbcType(-150)

  /**
   * A catch-all constructor for JDBC type constants outside the specification
   * and known extensions.
   */
  case Unknown(override val toInt: Int) extends JdbcType(toInt)
}

/** @group Modules */
object JdbcType {

  def fromInt(n: Int): JdbcType =
    n match {
      case ARRAY => Array
      case BIGINT => BigInt
      case BINARY => Binary
      case BIT => Bit
      case BLOB => Blob
      case BOOLEAN => Boolean
      case CHAR => Char
      case CLOB => Clob
      case DATALINK => DataLink
      case DATE => Date
      case DECIMAL => Decimal
      case DISTINCT => Distinct
      case DOUBLE => Double
      case FLOAT => Float
      case INTEGER => Integer
      case JAVA_OBJECT => JavaObject
      case LONGNVARCHAR => LongnVarChar
      case LONGVARBINARY => LongVarBinary
      case LONGVARCHAR => LongVarChar
      case NCHAR => NChar
      case NCLOB => NClob
      case NULL => Null
      case NUMERIC => Numeric
      case NVARCHAR => NVarChar
      case OTHER => Other
      case REAL => Real
      case REF => Ref
      case REF_CURSOR => RefCursor
      case ROWID => RowId
      case SMALLINT => SmallInt
      case SQLXML => SqlXml
      case STRUCT => Struct
      case TIME => Time
      case TIME_WITH_TIMEZONE => TimeWithTimezone
      case TIMESTAMP => Timestamp
      case TIMESTAMP_WITH_TIMEZONE => TimestampWithTimezone
      case TINYINT => TinyInt
      case VARBINARY => VarBinary
      case VARCHAR => VarChar

      // MS-SQL Specific values, sigh
      case -155 => MsSqlDateTimeOffset
      case -150 => MsSqlVariant

      // Gets a little iffy here. H2 reports NVarChar as -10 rather than -9 ... no idea. It's
      // definitely not in the spec. So let's just accept it here and call it good. What's the
      // worst thing that could happen? heh-heh
      case -10 => NVarChar

      // In the case of an unknown value we construct a catch-all
      case n => Unknown(n)

    }

  given OrderJdbcType: Order[JdbcType] =
    Order.by(_.toInt)

  given ShowJdbcType: Show[JdbcType] = {
    val s = Show.fromToString[JdbcType]
    Show.show(t => s.show(t).toUpperCase(Locale.ROOT))
  }

}
