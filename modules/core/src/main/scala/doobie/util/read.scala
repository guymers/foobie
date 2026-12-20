// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package doobie.util

import cats.Apply
import cats.syntax.apply.*
import doobie.FRS
import doobie.enumerated.Nullability
import doobie.enumerated.Nullability.*
import doobie.free.resultset.ResultSetIO

import java.sql.ResultSet
import scala.annotation.implicitNotFound
import scala.collection.immutable.ArraySeq
import scala.collection.mutable

@implicitNotFound("""
Cannot find or construct a Read instance for type:

  ${A}

This can happen for a few reasons, but the most common case is that a data
member somewhere within this type doesn't have a Get instance in scope. Here are
some debugging hints:

- For Option types, ensure that a Read instance is in scope for the non-Option version.
- For types you expect to map to a single column ensure that a Get instance is in scope.
- For case classes and tuples ensure that each element has a Read instance in scope.
- Lather, rinse, repeat, recursively until you find the problematic bit.

You can check that an instance exists for Read in the REPL or in your code:

  scala> Read[Foo]

and similarly with Get:

  scala> Get[Foo]

And find the missing instance and construct it as needed. Refer to Chapter 12
of the book of doobie for more information.
""")
trait Read[A] { self =>
  def gets: ArraySeq[(Get[?], NullabilityKnown)]
  def length: Int = gets.length

  def unsafeGet(rs: ResultSet, i: Int): A

  @SuppressWarnings(Array("org.wartremover.warts.Var", "org.wartremover.warts.While"))
  private[doobie] def unsafeGetOpt(rs: ResultSet, i: Int, tracker: Read.NullTracker): Option[() => A] = {
    var allNull = true
    var nonNullableIsNull = false
    var _i = i
    val iterator = gets.iterator
    while (iterator.hasNext && (!nonNullableIsNull || (tracker.needScan && allNull))) {
      val (get, n) = iterator.next()
      get.unsafeGetNullable(rs, _i) match {
        case None =>
          if (n == Nullability.NoNulls) nonNullableIsNull = true
        case Some(_) =>
          allNull = false
      }
      _i = _i + 1
    }
    if (!allNull) tracker.sawNonNull = true
    if (nonNullableIsNull) None else Some(() => unsafeGet(rs, i))
  }

  final def get: ResultSetIO[A] = FRS.raw(unsafeGet(_, 1))

  final def map[B](f: A => B): Read[B] = new Read[B] {
    override val gets = self.gets
    override def unsafeGet(rs: ResultSet, i: Int) = f(self.unsafeGet(rs, i))
    override private[doobie] def unsafeGetOpt(rs: ResultSet, i: Int, tracker: Read.NullTracker) =
      self.unsafeGetOpt(rs, i, tracker).map(a => () => f(a()))
  }

  final def ap[B](ff: Read[A => B]): Read[B] = new Read[B] {
    override val gets = ff.gets ++ self.gets
    override def unsafeGet(rs: ResultSet, i: Int) = ff.unsafeGet(rs, i)(self.unsafeGet(rs, i + ff.gets.size))
    override private[doobie] def unsafeGetOpt(rs: ResultSet, i: Int, tracker: Read.NullTracker) =
      ff.unsafeGetOpt(rs, i, tracker) match {
        case Some(f) =>
          self.unsafeGetOpt(rs, i + ff.gets.size, tracker).map(a => () => f()(a()))
        case None =>
          if (tracker.needScan && !tracker.sawNonNull) {
            val _ = self.unsafeGetOpt(rs, i + ff.gets.size, tracker)
          }
          None
      }
  }

  final def map2[B, Z](fb: Read[B])(f: (A, B) => Z): Read[Z] = new Read[Z] {
    override val gets = self.gets ++ fb.gets
    override def unsafeGet(rs: ResultSet, i: Int) = f(self.unsafeGet(rs, i), fb.unsafeGet(rs, i + self.gets.size))
    override private[doobie] def unsafeGetOpt(rs: ResultSet, i: Int, tracker: Read.NullTracker) =
      self.unsafeGetOpt(rs, i, tracker) match {
        case Some(a) =>
          fb.unsafeGetOpt(rs, i + self.gets.size, tracker).map(b => () => f(a(), b()))
        case None =>
          if (tracker.needScan && !tracker.sawNonNull) {
            val _ = fb.unsafeGetOpt(rs, i + self.gets.size, tracker)
          }
          None
      }
  }

  final def product[B](fb: Read[B]): Read[(A, B)] = map2(fb) { case t @ (_, _) => t }
}

object Read extends Read1 {

  def apply[A](using ev: Read[A]): ev.type = ev

  given tuple2[A, B](using A: Read[A], B: Read[B]): Read[(A, B)] = (A, B).tupled
  given tuple3[A, B, C](using A: Read[A], B: Read[B], C: Read[C]): Read[(A, B, C)] = (A, B, C).tupled
  given tuple4[A, B, C, D](using A: Read[A], B: Read[B], C: Read[C], D: Read[D]): Read[(A, B, C, D)] =
    (A, B, C, D).tupled
  given tuple5[A, B, C, D, E](using
    A: Read[A],
    B: Read[B],
    C: Read[C],
    D: Read[D],
    E: Read[E],
  ): Read[(A, B, C, D, E)] = (A, B, C, D, E).tupled
  given tuple6[A, B, C, D, E, F](using
    A: Read[A],
    B: Read[B],
    C: Read[C],
    D: Read[D],
    E: Read[E],
    F: Read[F],
  ): Read[(A, B, C, D, E, F)] = (A, B, C, D, E, F).tupled

  given ReadApply: Apply[Read] = new Apply[Read] {
    override def map[A, B](fa: Read[A])(f: A => B) = fa.map(f)
    override def ap[A, B](ff: Read[A => B])(fa: Read[A]) = fa.ap(ff)
    override def map2[A, B, Z](fa: Read[A], fb: Read[B])(f: (A, B) => Z) = fa.map2(fb)(f)
    override def product[A, B](fa: Read[A], fb: Read[B]) = fa.product(fb)
  }

  given unit: Read[Unit] = new Read[Unit] {
    override val gets = ArraySeq.empty
    override def unsafeGet(rs: ResultSet, i: Int) = ()
    override private[doobie] def unsafeGetOpt(rs: ResultSet, i: Int, tracker: Read.NullTracker) = Some(() => ())
  }

  given fromGet[A](using G: Get[A]): Read[A] = new Read[A] {
    override val gets = ArraySeq((G, NoNulls))
    override def unsafeGet(rs: ResultSet, i: Int) = G.unsafeGetNonNullable(rs, i)
    override private[doobie] def unsafeGetOpt(rs: ResultSet, i: Int, tracker: Read.NullTracker) =
      G.unsafeGetNullable(rs, i) match {
        case Some(v) =>
          tracker.sawNonNull = true
          Some(() => v)
        case None =>
          None
      }
  }

  given fromGetOption[A](using G: Get[A], ev: A <:!< Option[?]): Read[Option[A]] = {
    new Read[Option[A]] {
      override val gets = ArraySeq((G, Nullable))
      override def unsafeGet(rs: ResultSet, i: Int) = G.unsafeGetNullable(rs, i)
      override private[doobie] def unsafeGetOpt(rs: ResultSet, i: Int, tracker: Read.NullTracker) = {
        val v = G.unsafeGetNullable(rs, i)
        if (v.isDefined) tracker.sawNonNull = true
        Some(() => v)
      }
    }
  }

  @SuppressWarnings(Array("org.wartremover.warts.Var"))
  private[doobie] final class NullTracker(val needScan: Boolean) {
    var sawNonNull: Boolean = false
  }

  @SuppressWarnings(Array(
    "org.wartremover.warts.MutableDataStructures",
    "org.wartremover.warts.Var",
    "org.wartremover.warts.While",
  ))
  private[doobie] def build(instances: Iterable[Read[?]])(rs: ResultSet, index: Int) = {
    var i = index
    val arr = mutable.ArrayBuilder.make[Any]
    val it = instances.iterator
    while (it.hasNext) {
      val instance = it.next()
      val a = instance.unsafeGet(rs, i)
      val _ = arr.addOne(a)
      i = i + instance.gets.size
    }
    arr.result()
  }

  @SuppressWarnings(Array(
    "org.wartremover.warts.MutableDataStructures",
    "org.wartremover.warts.Var",
    "org.wartremover.warts.While",
  ))
  private[doobie] def buildOpt(instances: Iterable[Read[?]])(
    rs: ResultSet,
    index: Int,
    tracker: NullTracker,
  ): Option[() => Array[Any]] = {
    var i = index
    var ok = true
    val arr = mutable.ArrayBuilder.make[() => Any]
    val it = instances.iterator
    while (it.hasNext && (ok || (tracker.needScan && !tracker.sawNonNull))) {
      val instance = it.next()
      instance.unsafeGetOpt(rs, i, tracker) match {
        case Some(a) if ok =>
          val _ = arr.addOne(a)
        case None =>
          ok = false
        case _ =>
      }
      i = i + instance.gets.size
    }
    if (ok) {
      val thunks = arr.result()
      Some(() => thunks.map(_()))
    } else None
  }
}

sealed trait Read1 extends ReadDerive { this: Read.type =>

  given optional[A](using R: Read[A], ev: A <:!< Option[?]): Read[Option[A]] = {
    new Read[Option[A]] {
      override val gets = R.gets.map { case (g, _) => (g, Nullable) }

      private def readOptional(rs: ResultSet, i: Int, outer: Option[Read.NullTracker]): () => Option[A] = {
        val inner = new Read.NullTracker(needScan = outer.exists(!_.sawNonNull))
        val result = R.unsafeGetOpt(rs, i, inner)
        if (inner.sawNonNull) outer.foreach(_.sawNonNull = true)
        if (inner.sawNonNull) {
          result match {
            case Some(a) => () => Option(a())
            case None => () => None
          }
        } else () => None
      }

      override def unsafeGet(rs: ResultSet, i: Int) = readOptional(rs, i, None)()

      override private[doobie] def unsafeGetOpt(rs: ResultSet, i: Int, tracker: Read.NullTracker) =
        Some(readOptional(rs, i, Some(tracker)))
    }
  }
}
