// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package doobie.syntax

import cats.data.Kleisli
import cats.effect.kernel.MonadCancelThrow
import doobie.free.connection.ConnectionIO
import doobie.util.transactor.Transactor
import fs2.Stream

@SuppressWarnings(Array("org.wartremover.warts.ImplicitConversion"))
trait ToStreamOps {
  implicit final class StreamOps[F[_], A](private val fa: Stream[F, A]) {
    def transact[M[_]: MonadCancelThrow](xa: Transactor[M])(using
      ev: Stream[F, A] =:= Stream[ConnectionIO, A],
    ): Stream[M, A] = xa.transP.apply(ev(fa))
  }

  implicit final class KleisliStreamOps[A, B](private val fa: Stream[[X] =>> Kleisli[ConnectionIO, A, X], B]) {
    def transact[M[_]: MonadCancelThrow](xa: Transactor[M]): Stream[[X] =>> Kleisli[M, A, X], B] =
      xa.transPK[A].apply(fa)
  }
}

object stream extends ToStreamOps
