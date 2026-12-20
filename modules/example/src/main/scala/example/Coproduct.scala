// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package example

import cats.InjectK
import cats.data.EitherK
import cats.data.Kleisli
import cats.effect.IO
import cats.effect.IOApp
import cats.free.Free
import cats.syntax.traverse.*
import cats.~>
import doobie.free.KleisliInterpreter
import doobie.free.connection.ConnectionOp
import doobie.syntax.string.*
import doobie.util.transactor.Transactor

import java.sql.Connection
import scala.io.StdIn

object Coproduct extends IOApp.Simple {

  // This is merged in cats
  extension [F[_], A](fa: Free[F, A]) {
    def inject[G[_]](using ev: InjectK[F, G]): Free[G, A] =
      fa.compile {
        new (F ~> G) {
          def apply[T](fa: F[T]) = ev.inj(fa)
        }
      }
  }

  // This is kind of eh … we need to interpret into Kleisli so this is helpful
  extension [F[_], G[_]](nat: F ~> G) {
    def liftK[E]: F ~> ([A] =>> Kleisli[G, E, A]) = new (F ~> ([A] =>> Kleisli[G, E, A])) {
      def apply[A](fa: F[A]) = Kleisli(_ => nat(fa))
    }
  }

  // A console algebra
  sealed trait ConsoleOp[A]
  case object ReadLn extends ConsoleOp[String]
  case class PrintLn(s: String) extends ConsoleOp[Unit]

  // A module of ConsoleOp constructors, parameterized over a coproduct
  class ConsoleOps[F[_]](using InjectK[ConsoleOp, F]) {
    val readLn = Free.liftInject[F](ReadLn)
    def printLn(s: String) = Free.liftInject[F](PrintLn(s))
  }
  object ConsoleOps {
    given [F[_]](using InjectK[ConsoleOp, F]): ConsoleOps[F] = new ConsoleOps
  }

  // An interpreter into IO
  val consoleInterp =
    new (ConsoleOp ~> IO) {
      def apply[A](fa: ConsoleOp[A]) =
        fa match {
          case ReadLn => IO(StdIn.readLine())
          case PrintLn(s) => IO(Console.println(s))
        }
    }

  // A module of ConnectionOp programs, parameterized over a coproduct. The trick here is that these
  // are domain-specific operations that are injected as programs, not as constructors (which would
  // work but is too low-level to be useful).
  class ConnectionOps[F[_]](using InjectK[ConnectionOp, F]) {
    def select(pat: String): Free[F, List[String]] =
      sql"select name from country where name like $pat".query[String].to[List].inject[F]
  }
  object ConnectionOps {
    given [F[_]](using InjectK[ConnectionOp, F]): ConnectionOps[F] = new ConnectionOps
  }

  // A program
  def prog[F[_]](using ev1: ConsoleOps[F], ev2: ConnectionOps[F]): Free[F, Unit] = {
    import ev1.*
    import ev2.*
    for {
      _ <- printLn("Enter a pattern:")
      pat <- readLn
      ns <- select(pat)
      _ <- ns.traverse(printLn)
    } yield ()
  }

  // Our coproduct
  type Cop[A] = EitherK[ConsoleOp, ConnectionOp, A]

  // Our interpreter must be parameterized over a connection so we can add transaction boundaries
  // before and after.
  val interp: Cop ~> ([A] =>> Kleisli[IO, Connection, A]) = {
    consoleInterp.liftK[Connection].or(KleisliInterpreter[IO].ConnectionInterpreter)
  }

  // Our interpreted program
  val iprog: Kleisli[IO, Connection, Unit] = prog[Cop].foldMap(interp)

  val xa = Transactor.fromDriverManager[IO](
    "org.postgresql.Driver",
    "jdbc:postgresql:world",
    "postgres",
    "password",
  )

  // Exec it!
  def run: IO[Unit] =
    xa.exec.apply(iprog)

  // Enter a pattern:
  // U%
  // United Arab Emirates
  // United Kingdom
  // Uganda
  // Ukraine
  // Uruguay
  // Uzbekistan
  // United States
  // United States Minor Outlying Islands

}
