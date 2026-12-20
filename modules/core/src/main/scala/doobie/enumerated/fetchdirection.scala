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
enum FetchDirection(val toInt: Int) {
  case Forward extends FetchDirection(FETCH_FORWARD)
  case Reverse extends FetchDirection(FETCH_REVERSE)
  case Unknown extends FetchDirection(FETCH_UNKNOWN)
}

/** @group Modules */
object FetchDirection {

  def fromInt(n: Int): Option[FetchDirection] =
    Some(n) collect {
      case FETCH_FORWARD => Forward
      case FETCH_REVERSE => Reverse
      case FETCH_UNKNOWN => Unknown
    }

  def fromIntF[F[_]](n: Int)(using ApplicativeError[F, Throwable]): F[FetchDirection] =
    ApplicativeError.liftFromOption(fromInt(n), InvalidOrdinal[FetchDirection](n))

  given EqFetchDirection: Eq[FetchDirection] =
    Eq.by(_.toInt)

}
