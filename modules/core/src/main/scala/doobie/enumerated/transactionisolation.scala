// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package doobie.enumerated

import cats.ApplicativeError
import cats.Show
import cats.kernel.Eq
import cats.kernel.instances.int.*
import doobie.util.invariant.*

import java.sql.Connection.*

/** @group Types */
enum TransactionIsolation(val toInt: Int) {
  case TransactionNone extends TransactionIsolation(TRANSACTION_NONE)
  case TransactionReadUncommitted extends TransactionIsolation(TRANSACTION_READ_UNCOMMITTED)
  case TransactionReadCommitted extends TransactionIsolation(TRANSACTION_READ_COMMITTED)
  case TransactionRepeatableRead extends TransactionIsolation(TRANSACTION_REPEATABLE_READ)
  case TransactionSerializable extends TransactionIsolation(TRANSACTION_SERIALIZABLE)
}

/** @group Modules */
object TransactionIsolation {

  def fromInt(n: Int): Option[TransactionIsolation] =
    Some(n) collect {
      case TRANSACTION_NONE => TransactionNone
      case TRANSACTION_READ_UNCOMMITTED => TransactionReadUncommitted
      case TRANSACTION_READ_COMMITTED => TransactionReadCommitted
      case TRANSACTION_REPEATABLE_READ => TransactionRepeatableRead
      case TRANSACTION_SERIALIZABLE => TransactionSerializable
    }

  def fromIntF[F[_]](n: Int)(using ApplicativeError[F, Throwable]): F[TransactionIsolation] =
    ApplicativeError.liftFromOption(fromInt(n), InvalidOrdinal[TransactionIsolation](n))

  given EqTransactionIsolation: Eq[TransactionIsolation] =
    Eq.by(_.toInt)

  given TransactionIsolationShow: Show[TransactionIsolation] = {
    case TransactionIsolation.TransactionNone => "TRANSACTION_NONE"
    case TransactionIsolation.TransactionReadUncommitted =>
      "TRANSACTION_READ_UNCOMMITTED"
    case TransactionIsolation.TransactionReadCommitted =>
      "TRANSACTION_READ_COMMITTED"
    case TransactionIsolation.TransactionRepeatableRead =>
      "TRANSACTION_REPEATABLE_READ"
    case TransactionIsolation.TransactionSerializable =>
      "TRANSACTION_SERIALIZABLE"
  }

}
