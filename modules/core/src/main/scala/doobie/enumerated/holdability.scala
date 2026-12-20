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
enum Holdability(val toInt: Int) {
  case HoldCursorsOverCommit extends Holdability(HOLD_CURSORS_OVER_COMMIT)
  case CloseCursorsAtCommit extends Holdability(CLOSE_CURSORS_AT_COMMIT)
}

/** @group Modules */
object Holdability {

  def fromInt(n: Int): Option[Holdability] =
    Some(n) collect {
      case HOLD_CURSORS_OVER_COMMIT => HoldCursorsOverCommit
      case CLOSE_CURSORS_AT_COMMIT => CloseCursorsAtCommit
    }

  def fromIntF[F[_]](n: Int)(using ApplicativeError[F, Throwable]): F[Holdability] =
    ApplicativeError.liftFromOption(fromInt(n), InvalidOrdinal[Holdability](n))

  given EqHoldability: Eq[Holdability] =
    Eq.by(_.toInt)

}
