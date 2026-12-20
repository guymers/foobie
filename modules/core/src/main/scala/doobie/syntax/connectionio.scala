// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package doobie.syntax

import cats.data.EitherT
import cats.data.Kleisli
import cats.data.OptionT
import cats.effect.kernel.MonadCancelThrow
import cats.syntax.functor.*
import doobie.HC
import doobie.free.connection.ConnectionIO
import doobie.util.transactor.Transactor

trait ToConnectionIOOps {
  extension [A](ma: ConnectionIO[A]) {
    def transact[M[_]](xa: Transactor[M])(using MonadCancelThrow[M]): M[A] = xa.trans.apply(ma)
  }

  extension [A](ma: OptionT[ConnectionIO, A]) {
    def transact[M[_]: MonadCancelThrow](xa: Transactor[M]): OptionT[M, A] =
      OptionT(
        xa.trans.apply(ma.orElseF(HC.rollback.as(None)).value),
      )
  }

  extension [E, A](ma: EitherT[ConnectionIO, E, A]) {
    def transact[M[_]: MonadCancelThrow](xa: Transactor[M]): EitherT[M, E, A] =
      EitherT(
        xa.trans.apply(ma.leftSemiflatMap(HC.rollback.as(_)).value),
      )
  }

  extension [A, B](ma: Kleisli[ConnectionIO, A, B]) {
    def transact[M[_]: MonadCancelThrow](xa: Transactor[M]): Kleisli[M, A, B] =
      ma.mapK(xa.trans)
  }
}

object connectionio extends ToConnectionIOOps
