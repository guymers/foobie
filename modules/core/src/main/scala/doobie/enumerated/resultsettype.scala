// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package doobie.enumerated

import cats.ApplicativeError
import cats.kernel.Eq
import cats.kernel.instances.int.*
import doobie.util.invariant.*

import java.sql.ResultSet.*

/** @group Types */
enum ResultSetType(val toInt: Int) {
  case TypeForwardOnly extends ResultSetType(TYPE_FORWARD_ONLY)
  case TypeScrollInsensitive extends ResultSetType(TYPE_SCROLL_INSENSITIVE)
  case TypeScrollSensitive extends ResultSetType(TYPE_SCROLL_SENSITIVE)
}

/** @group Modules */
object ResultSetType {

  def fromInt(n: Int): Option[ResultSetType] =
    Some(n) collect {
      case TYPE_FORWARD_ONLY => TypeForwardOnly
      case TYPE_SCROLL_INSENSITIVE => TypeScrollInsensitive
      case TYPE_SCROLL_SENSITIVE => TypeScrollSensitive
    }

  def fromIntF[F[_]](n: Int)(using ApplicativeError[F, Throwable]): F[ResultSetType] =
    ApplicativeError.liftFromOption(fromInt(n), InvalidOrdinal[ResultSetType](n))

  given EqResultSetType: Eq[ResultSetType] =
    Eq.by(_.toInt)
}
