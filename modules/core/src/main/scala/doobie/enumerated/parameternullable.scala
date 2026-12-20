// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package doobie.enumerated

import cats.ApplicativeError
import cats.kernel.Eq
import cats.kernel.instances.int.*
import doobie.util.invariant.*

import java.sql.ParameterMetaData.*

/** @group Types */
enum ParameterNullable(val toInt: Int) {
  case NoNulls extends ParameterNullable(parameterNoNulls)
  case Nullable extends ParameterNullable(parameterNullable)
  case NullableUnknown extends ParameterNullable(parameterNullableUnknown)

  def toNullability: Nullability =
    Nullability.fromParameterNullable(this)
}

/** @group Modules */
object ParameterNullable {

  def fromInt(n: Int): Option[ParameterNullable] =
    Some(n) collect {
      case `parameterNoNulls` => NoNulls
      case `parameterNullable` => Nullable
      case `parameterNullableUnknown` => NullableUnknown
    }

  def fromNullability(n: Nullability): ParameterNullable =
    n match {
      case Nullability.NoNulls => NoNulls
      case Nullability.Nullable => Nullable
      case Nullability.NullableUnknown => NullableUnknown
    }

  def fromIntF[F[_]](n: Int)(using ApplicativeError[F, Throwable]): F[ParameterNullable] =
    ApplicativeError.liftFromOption(fromInt(n), InvalidOrdinal[ParameterNullable](n))

  given EqParameterNullable: Eq[ParameterNullable] =
    Eq.by(_.toInt)

}
