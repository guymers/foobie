// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package doobie.weaver

import cats.effect.kernel.Sync
import cats.syntax.functor.*
import doobie.syntax.connectionio.*
import doobie.util.Colors
import doobie.util.query.Query
import doobie.util.query.Query0
import doobie.util.testing.AnalysisArgs
import doobie.util.testing.Analyzable
import doobie.util.testing.analyze
import doobie.util.testing.formatReport
import doobie.util.transactor.Transactor
import org.tpolecat.typename.TypeName
import org.tpolecat.typename.typeName
import weaver.Expectations
import weaver.Expectations.Helpers.*
import weaver.SourceLocation

/**
 * Module with a mix-in trait for specifications that enables checking of doobie
 * `Query` and `Update` values.
 *
 * {{{
 * object ExampleSuite extends IOSuite with IOChecker {
 *
 *   override type Res = Transactor[IO]
 *   override def sharedResource: Resource[IO, Res] =
 *     // The transactor to use for the tests.
 *     Resource.pure(Transactor.fromDriverManager[IO](...))
 *
 *   // Now just mention the queries. Arguments are not used.
 *   test("findByNameAndAge") { transactor => given Transactor[IO] = transactor; check(MyDaoModule.findByNameAndAge(null, 0)) }
 *   test("allWoozles") { transactor => given Transactor[IO] = transactor; check(MyDaoModule.allWoozles) }
 *
 * }
 * }}}
 */
trait Checker[M[_]] {
  def check[A: Analyzable](a: A)(using Sync[M], SourceLocation, Transactor[M]): M[Expectations] =
    checkImpl(Analyzable.unpack(a))

  def checkOutput[A: TypeName](q: Query0[A])(using
    Sync[M],
    SourceLocation,
    Transactor[M],
  ): M[Expectations] =
    checkImpl(AnalysisArgs(
      s"Query0[${typeName[A]}]",
      q.pos,
      q.sql,
      q.outputAnalysis,
    ))

  def checkOutput[A: TypeName, B: TypeName](q: Query[A, B])(using
    Sync[M],
    SourceLocation,
    Transactor[M],
  ): M[Expectations] =
    checkImpl(AnalysisArgs(
      s"Query[${typeName[A]}, ${typeName[B]}]",
      q.pos,
      q.sql,
      q.outputAnalysis,
    ))

  private def checkImpl(args: AnalysisArgs)(using M: Sync[M], pos: SourceLocation, transactor: Transactor[M]) = {
    analyze(args).transact(transactor).map { report =>
      if (!report.succeeded)
        failure(formatReport(args, report, Colors.Ansi)
          .padLeft("  ")
          .toString)
      else success
    }
  }
}
