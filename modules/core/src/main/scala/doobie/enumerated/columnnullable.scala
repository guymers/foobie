// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package doobie.enumerated

import cats.ApplicativeError
import cats.kernel.Eq
import doobie.util.invariant.*

import java.sql.ResultSetMetaData.*

/** @group Types */
enum ColumnNullable(val toInt: Int) {
  case NoNulls extends ColumnNullable(columnNoNulls)
  case Nullable extends ColumnNullable(columnNullable)
  case NullableUnknown extends ColumnNullable(columnNullableUnknown)

  def toNullability: Nullability =
    Nullability.fromColumnNullable(this)
}

/** @group Modules */
object ColumnNullable {

  def fromInt(n: Int): Option[ColumnNullable] =
    Some(n) collect {
      case `columnNoNulls` => NoNulls
      case `columnNullable` => Nullable
      case `columnNullableUnknown` => NullableUnknown
    }

  def fromNullability(n: Nullability): ColumnNullable =
    n match {
      case Nullability.NoNulls => NoNulls
      case Nullability.Nullable => Nullable
      case Nullability.NullableUnknown => NullableUnknown
    }

  def fromIntF[F[_]](n: Int)(using ApplicativeError[F, Throwable]): F[ColumnNullable] =
    ApplicativeError.liftFromOption(fromInt(n), InvalidOrdinal[ColumnNullable](n))

  given EqColumnNullable: Eq[ColumnNullable] =
    Eq.by(_.toInt)

}
