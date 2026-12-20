// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package doobie.weaver

import cats.effect.IO
import cats.effect.kernel.Resource
import doobie.syntax.string.*
import doobie.util.Read
import doobie.util.transactor.Transactor
import weaver.IOSuite

object CheckerTests extends IOSuite with IOChecker {

  override type Res = Transactor[IO]
  override def sharedResource: Resource[IO, Res] =
    Resource.pure(
      Transactor.fromDriverManager[IO](
        "org.h2.Driver",
        "jdbc:h2:mem:queryspec;DB_CLOSE_DELAY=-1",
        "sa",
        "",
      ),
    )

  test("trivial") { transactor =>
    given Transactor[IO] = transactor
    check(sql"select 1".query[Int])
  }

  test("fail") { transactor =>
    given Transactor[IO] = transactor
    check(sql"select 1".query[String]).map(expectation =>
      expectation.xor(success),
    )
  }

  case class Foo(x: Int) derives Read

  test("trivial case-class") { transactor =>
    given Transactor[IO] = transactor
    check(sql"select 1".query[Foo])
  }

}
