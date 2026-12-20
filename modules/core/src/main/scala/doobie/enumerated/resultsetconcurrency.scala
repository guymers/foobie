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
enum ResultSetConcurrency(val toInt: Int) {
  case ConcurReadOnly extends ResultSetConcurrency(CONCUR_READ_ONLY)
  case ConcurUpdatable extends ResultSetConcurrency(CONCUR_UPDATABLE)
}

/** @group Modules */
object ResultSetConcurrency {

  def fromInt(n: Int): Option[ResultSetConcurrency] =
    Some(n) collect {
      case CONCUR_READ_ONLY => ConcurReadOnly
      case CONCUR_UPDATABLE => ConcurUpdatable
    }

  def fromIntF[F[_]](n: Int)(using ApplicativeError[F, Throwable]): F[ResultSetConcurrency] =
    ApplicativeError.liftFromOption(fromInt(n), InvalidOrdinal[ResultSetConcurrency](n))

  given EqResultSetConcurrency: Eq[ResultSetConcurrency] =
    Eq.by(_.toInt)

}
