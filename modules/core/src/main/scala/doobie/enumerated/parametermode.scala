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
enum ParameterMode(val toInt: Int) {
  case ModeIn extends ParameterMode(parameterModeIn)
  case ModeOut extends ParameterMode(parameterModeOut)
  case ModeInOut extends ParameterMode(parameterModeInOut)
  case ModeUnknown extends ParameterMode(parameterModeUnknown)
}

/** @group Modules */
object ParameterMode {

  def fromInt(n: Int): Option[ParameterMode] =
    Some(n) collect {
      case `parameterModeIn` => ModeIn
      case `parameterModeOut` => ModeOut
      case `parameterModeInOut` => ModeInOut
      case `parameterModeUnknown` => ModeUnknown
    }

  def fromIntF[F[_]](n: Int)(using ApplicativeError[F, Throwable]): F[ParameterMode] =
    ApplicativeError.liftFromOption(fromInt(n), InvalidOrdinal[ParameterMode](n))

  given EqParameterMode: Eq[ParameterMode] =
    Eq.by(_.toInt)
}
