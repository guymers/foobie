// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package doobie.util

import cats.syntax.apply.*
import doobie.H2DatabaseSpec
import doobie.enumerated.Nullability
import doobie.syntax.string.*
import doobie.test.illTyped
import doobie.util.meta.Meta
import zio.test.assertCompletes
import zio.test.assertTrue

import java.sql.ResultSet
import java.util.concurrent.atomic.AtomicInteger
import scala.collection.immutable.ArraySeq

object ReadSuite extends H2DatabaseSpec {

  case class LenStr1(n: Int, s: String) derives Read

  case class LenStr2(n: Int, s: String)
  object LenStr2 {
    given Meta[LenStr2] = Meta[String].timap(s => LenStr2(s.length, s))(_.s)
  }

  case class Widget(n: Int, w: Widget.Inner)
  object Widget {
    case class Inner(n: Int, s: String)
  }

  case class Nested(a: String, b: Option[NoneOptional], c: Boolean, d: Option[AllOptional]) derives Read

  case class NoneOptional(a: String, b: Int) derives Read

  case class AllOptional(a: Option[String], b: Option[Int]) derives Read

  case class Woozle(a: (String, Int), b: (Int, String), c: Boolean) derives Read

  override val spec = suite("Read")(
    test("tuples derive") {
      val _ = Read[Int]
      val _ = Read[(Int, Int)]
      val _ = Read[(Int, Int, String)]
      val _ = Read[(Int, (Int, String))]
      assertCompletes
    },
    test("does not auto derive nested types without an import") {
      val _ = illTyped("Read.derived[Widget]")
      assertCompletes
    },
    test("can be manually derived") {
      assertTrue(Read.derived[LenStr1].length == 2)
    },
    test("exist for Unit") {
      assertTrue(Read[Unit].length == 0) &&
      assertTrue(Read[(Int, Unit)].length == 1)
    },
    test("option tuples derive") {
      val _ = Read[Option[Int]]
      val _ = Read[Option[(Int, Int)]]
      val _ = Read[Option[(Int, Int, String)]]
      val _ = Read[Option[(Int, (Int, String))]]
      val _ = Read[Option[(Int, Option[(Int, String)])]]
      assertCompletes
    },
    test("exist for option of Unit") {
      assertTrue(Read[Option[Unit]].length == 0) &&
      assertTrue(Read[Option[(Int, Unit)]].length == 1)
    },
    test("select multi-column instance by default") {
      assertTrue(Read[LenStr1].length == 2)
    },
    test("select 1-column instance when available") {
      assertTrue(Read[LenStr2].length == 1)
    },
    test("exist for some fancy types") {
      val _ = Read[Woozle]
      val _ = Read[(Woozle, String)]
      val _ = Read[(Int, (Woozle, Woozle, String))]
      assertCompletes
    },
    test("exist for option of some fancy types") {
      val _ = Read[Option[Woozle]]
      val _ = Read[Option[(Woozle, String)]]
      val _ = Read[Option[(Int, (Woozle, Woozle, String))]]
      assertCompletes
    },
    test(".product should product the correct ordering of gets") {
      val readInt = Read[Int]
      val readString = Read[String]

      val p = readInt.product(readString)

      assertTrue(p.gets == readInt.gets ++ readString.gets)
    },
    test("select correct columns when combined with `ap`") {
      val r = Read[Int]
      val c = (r, r, r, r, r).tupled
      fr"SELECT 1, 2, 3, 4, 5".query(using c).to[List].transact.map { result =>
        assertTrue(result == List((1, 2, 3, 4, 5)))
      }
    },
    test("select correct columns when combined with `product`") {
      val r = Read[Int].product(Read[Int].product(Read[Int]))

      fr"SELECT 1, 2, 3".query(using r).to[List].transact.map { result =>
        assertTrue(result == List((1, (2, 3))))
      }
    },
    test("select correct columns when combined with `productL`") {
      val r = Read[Int].productL(Read[Int])

      fr"SELECT 1, 2".query(using r).to[List].transact.map { result =>
        assertTrue(result == List(1))
      }
    },
    test("select correct columns when combined with `productR`") {
      val r = Read[Int].productR(Read[Int])

      fr"SELECT 1, 2".query(using r).to[List].transact.map { result =>
        assertTrue(result == List(2))
      }
    },
    test("handles optional nested types") {
      for {
        a <- fr"SELECT 'a', 'a1', 1, false, 'a2', 2".query[Nested].unique.transact
        b <- fr"SELECT 'a', 'a1', 1, false, NULL, NULL".query[Nested].unique.transact
        c <- fr"SELECT 'a', NULL, 1, false, NULL, NULL".query[Nested].unique.transact
        d <- fr"SELECT 'a', 'a1', NULL, false, NULL, 2".query[Nested].unique.transact
      } yield {
        assertTrue(a == Nested("a", Some(NoneOptional("a1", 1)), false, Some(AllOptional(Some("a2"), Some(2))))) &&
        assertTrue(b == Nested("a", Some(NoneOptional("a1", 1)), false, None)) &&
        assertTrue(c == Nested("a", None, false, None)) &&
        assertTrue(d == Nested("a", None, false, Some(AllOptional(None, Some(2)))))
      }
    },
    test("derives") {
      case class Foo(a: String, b: Int) derives Read
      assertCompletes
    },
    test("does not auto derive") {
      val _ = illTyped("""
        case class Foo(a: String, b: Int)
        case class Bar(a: String, foo: Foo) derives Read
      """)
      assertCompletes
    },
    test("Read.optional decodes each column via Get.map at most once") {
      val decodes = new AtomicInteger(0)
      given Get[Int] = Meta[Int].get.map { n =>
        val _ = decodes.incrementAndGet()
        n
      }
      case class Pair(a: Int, b: Int) derives Read
      for {
        some <- fr"SELECT 1, 2".query[Option[Pair]].unique.transact
        afterSome = decodes.get()
        none <- fr"SELECT 1, NULL".query[Option[Pair]].unique.transact
        afterNone = decodes.get()
      } yield {
        assertTrue(some == Some(Pair(1, 2))) &&
        assertTrue(afterSome == 2) &&
        assertTrue(none == None) &&
        assertTrue(afterNone == 2)
      }
    },
    test("Read.optional preserves non-null tracking across nested optional reads") {
      for {
        a <- fr"SELECT NULL, 1, NULL".query[Option[(Option[(Int, Int)], Option[Int])]].unique.transact
        b <- fr"SELECT NULL, NULL, NULL".query[Option[(Option[(Int, Int)], Option[Int])]].unique.transact
        c <- fr"SELECT 1, NULL, NULL".query[Option[(Option[(Int, Int)], Option[Int])]].unique.transact
        d <- fr"SELECT 99, NULL, 1, NULL".query[Option[(Int, Option[(Option[(Int, Int)], Option[Int])])]].unique.transact
      } yield {
        assertTrue(a == Some((None, None))) &&
        assertTrue(b == None) &&
        assertTrue(c == Some((None, None))) &&
        assertTrue(d == Some((99, Some((None, None)))))
      }
    },
    test("Read.optional does not invoke map on all-null rows") {
      case class Domain(value: Int)
      given Read[Domain] = Read[Option[Int]].map {
        case Some(v) => Domain(v)
        case None => throw new IllegalStateException("unexpected None")
      }
      case class Wrapper(domain: Domain, label: Option[String]) derives Read
      for {
        absent <- fr"SELECT NULL".query[Option[Domain]].unique.transact
        present <- fr"SELECT 42".query[Option[Domain]].unique.transact
        absentWrapper <- fr"SELECT NULL, NULL".query[Option[Wrapper]].unique.transact
        presentWrapper <- fr"SELECT 42, NULL".query[Option[Wrapper]].unique.transact
        nestedAbsent <- fr"SELECT NULL, 1".query[Option[(Option[Domain], Option[Int])]].unique.transact
      } yield {
        assertTrue(absent == None) &&
        assertTrue(present == Some(Domain(42))) &&
        assertTrue(absentWrapper == None) &&
        assertTrue(presentWrapper == Some(Wrapper(Domain(42), None))) &&
        assertTrue(nestedAbsent == Some((None, Some(1))))
      }
    },
    test("Read.optional allows all-null and zero-column custom reads inside present products") {
      case class NullableText(value: Option[String])
      given Read[NullableText] = new Read[NullableText] {
        override val gets = ArraySeq((Get[String], Nullability.Nullable))
        override def unsafeGet(rs: ResultSet, i: Int) = NullableText(Get[String].unsafeGetNullable(rs, i))
      }
      case object Marker
      given Read[Marker.type] = new Read[Marker.type] {
        override val gets = ArraySeq.empty
        override def unsafeGet(rs: ResultSet, i: Int) = Marker
      }
      for {
        presentNullable <- fr"SELECT NULL, 1".query[Option[(NullableText, Int)]].unique.transact
        absentNullable <- fr"SELECT NULL, NULL".query[Option[(NullableText, Option[Int])]].unique.transact
        presentZero <- fr"SELECT 1".query[Option[(Marker.type, Int)]].unique.transact
        absentZero <- fr"SELECT 1".query[Option[Marker.type]].unique.transact
      } yield {
        assertTrue(presentNullable == Some((NullableText(None), 1))) &&
        assertTrue(absentNullable == None) &&
        assertTrue(presentZero == Some((Marker, 1))) &&
        assertTrue(absentZero == None)
      }
    },
  )

}
