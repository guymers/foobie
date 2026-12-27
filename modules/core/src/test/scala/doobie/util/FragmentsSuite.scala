// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package doobie.util

import cats.data.NonEmptyList
import doobie.H2DatabaseSpec
import doobie.syntax.string.*
import doobie.util.meta.Meta
import zio.test.assertTrue

object FragmentsSuite extends H2DatabaseSpec {
  import doobie.util.fragments.*

  private val nel = NonEmptyList.of(1, 2, 3)
  private val fs = List(1, 2, 3).map(n => fr"$n")
  private val ofs = List(1, 2, 3).map(n => Some(fr"$n").filter(_ => n % 2 != 0))

  given Put[Array[Int]] = Meta.Advanced.array[Integer]("INT", "ARRAY").put
    .contramap(arr => arr.map(i => i: Integer))

  override val spec = suite("Fragments")(
    test("any") {
      assertTrue(any(nel).query[Unit].sql == "ANY(?) ")
    },
    test("commas for one column") {
      assertTrue(commas(NonEmptyList.one(1)).query[Unit].sql == "?") &&
      assertTrue(commas(NonEmptyList.of(1, 2)).query[Unit].sql == "?, ?") &&
      assertTrue(commas(NonEmptyList.of(1, 2, 3)).query[Unit].sql == "?, ?, ?")
    },
    test("commas for two columns") {
      assertTrue(commas(NonEmptyList.one((1, true))).query[Unit].sql == "(?,?)") &&
      assertTrue(commas(NonEmptyList.of((1, true), (2, false))).query[Unit].sql == "(?,?), (?,?)") &&
      assertTrue(commas(NonEmptyList.of((1, true), (2, false), (3, true))).query[Unit].sql == "(?,?), (?,?), (?,?)")
    },
    test("commas preserves parameter order and values") {
      val frag = fr"SELECT ${commas(NonEmptyList.of(1, 2, 3))}"
      frag.query[(Int, Int, Int)].unique.transact.map { result =>
        assertTrue(result == (1, 2, 3))
      }
    },
    test("commas for zero columns (Unit)") {
      assertTrue(commas(NonEmptyList.one(())).query[Unit].sql == "()") &&
      assertTrue(commas(NonEmptyList.of((), ())).query[Unit].sql == "(), ()")
    },
    test("commasId") {
      assertTrue(commasId(1).internals.sql == "?") &&
      assertTrue(commasId(1).internals.elements == List(1)) &&
      assertTrue(commasId((1, true)).internals.sql == "(?,?)") &&
      assertTrue(commasId((1, true)).internals.elements == List(1, true))
    },
    test("commas scales linearly for large inputs") {
      val n = 100000
      val values = (1 to n).toList
      val nel = NonEmptyList.fromListUnsafe(values)
      val frag = fr"SELECT id FROM t WHERE id IN (${commas(nel)})"
      val expectedSql = "SELECT id FROM t WHERE id IN (" + Iterator.fill(n)("?").mkString(", ") + ") "
      val internals = frag.internals
      assertTrue(internals.sql == expectedSql) &&
      assertTrue(internals.elements == values)
    },
    test("and/or scale linearly for large inputs") {
      val n = 50000
      val frags = List.tabulate(n)(i => fr"a = $i")
      val combined = and(frags*)
      val expectedSql = Iterator.fill(n)("(a = ? )").mkString(" AND ") + " "
      val internals = combined.internals
      assertTrue(internals.sql == expectedSql) &&
      assertTrue(internals.elements == (0 until n).toList)
    },
    suite("and")(
      test("many") {
        assertTrue(and(fs*).query[Unit].sql == "(? ) AND (? ) AND (? ) ")
      },
      test("single") {
        assertTrue(and(fs(0)).query[Unit].sql == "(? ) ")
      },
      test("empty") {
        assertTrue(and().query[Unit].sql == "")
      },
    ),
    suite("andOpt")(
      test("many") {
        assertTrue(andOpt(ofs*).query[Unit].sql == "(? ) AND (? ) ")
      },
      test("one") {
        assertTrue(andOpt(ofs(0)).query[Unit].sql == "(? ) ")
      },
      test("none") {
        assertTrue(andOpt(None, None).query[Unit].sql == "")
      },
    ),
    test("or (many)") {
      assertTrue(or(fs*).query[Unit].sql == "(? ) OR (? ) OR (? ) ")
    },
    test("or (single)") {
      assertTrue(or(fs(0)).query[Unit].sql == "(? ) ")
    },
    test("or (empty)") {
      assertTrue(or().query[Unit].sql == "")
    },
    test("orOpt (many)") {
      assertTrue(orOpt(ofs*).query[Unit].sql == "(? ) OR (? ) ")
    },
    test("orOpt (one)") {
      assertTrue(orOpt(ofs(0)).query[Unit].sql == "(? ) ")
    },
    test("orOpt (none)") {
      assertTrue(orOpt(None, None).query[Unit].sql == "")
    },
    test("whereAnd (many)") {
      assertTrue(whereAnd(fs*).query[Unit].sql == "WHERE (? ) AND (? ) AND (? ) ")
    },
    test("whereAnd (single)") {
      assertTrue(whereAnd(fs(0)).query[Unit].sql == "WHERE (? ) ")
    },
    test("whereAnd (empty)") {
      assertTrue(whereAnd().query[Unit].sql == "")
    },
    test("whereAndOpt (many)") {
      assertTrue(whereAndOpt(ofs*).query[Unit].sql == "WHERE (? ) AND (? ) ")
    },
    test("whereAndOpt (one)") {
      assertTrue(whereAndOpt(ofs(0)).query[Unit].sql == "WHERE (? ) ")
    },
    test("whereAndOpt (none)") {
      assertTrue(whereAndOpt(None, None).query[Unit].sql == "")
    },
    test("whereOr (many)") {
      assertTrue(whereOr(fs*).query[Unit].sql == "WHERE (? ) OR (? ) OR (? ) ")
    },
    test("whereOr (single)") {
      assertTrue(whereOr(fs(0)).query[Unit].sql == "WHERE (? ) ")
    },
    test("whereOr (empty)") {
      assertTrue(whereOr().query[Unit].sql == "")
    },
    test("whereOrOpt (many)") {
      assertTrue(whereOrOpt(ofs*).query[Unit].sql == "WHERE (? ) OR (? ) ")
    },
    test("whereOrOpt (one)") {
      assertTrue(whereOrOpt(ofs(0)).query[Unit].sql == "WHERE (? ) ")
    },
    test("whereOrOpt (none)") {
      assertTrue(whereOrOpt(None, None).query[Unit].sql == "")
    },
    test("values (1)") {
      val c = Contact(Person("Bob", 42), Some("addr"))
      val f = fr"select ${values(c)}"
      f.query[Contact].unique.transact.map { result =>
        assertTrue(result == c)
      }
    },
    test("values (2)") {
      val c = Contact(Person("Bob", 42), None)
      val f = fr"select ${values(c)}"
      f.query[Contact].unique.transact.map { result =>
        assertTrue(result == c)
      }
    },
  )

  case class Person(name: String, age: Int) derives Read, Write

  case class Contact(person: Person, address: Option[String]) derives Read, Write

}
