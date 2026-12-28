// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package doobie.util

import cats.ContravariantSemigroupal
import cats.data.Chain
import cats.syntax.apply.*
import doobie.FPS
import doobie.FRS
import doobie.enumerated.Nullability.*
import doobie.free.preparedstatement.PreparedStatementIO
import doobie.free.resultset.ResultSetIO
import doobie.util.fragment.Elem
import doobie.util.fragment.Fragment

import java.sql.PreparedStatement
import java.sql.ResultSet
import scala.collection.immutable.ArraySeq
import scala.compiletime.asMatchable

trait Write[A] { self =>
  def puts: ArraySeq[(Put[?], NullabilityKnown)]
  def length: Int = puts.length

  def values(a: A): Seq[Any]

  def unsafeSet(ps: PreparedStatement, i: Int, a: A): Unit
  def unsafeUpdate(rs: ResultSet, i: Int, a: A): Unit

  def set(a: A): PreparedStatementIO[Unit] = FPS.raw(unsafeSet(_, 1, a))
  def update(a: A): ResultSetIO[Unit] = FRS.raw(unsafeUpdate(_, 1, a))

  def contramap[B](f: B => A): Write[B] = new Write[B] {
    override lazy val puts = self.puts
    override val length = self.length
    override def values(b: B) = self.values(f(b))
    override def unsafeSet(ps: PreparedStatement, i: Int, b: B) = self.unsafeSet(ps, i, f(b))
    override def unsafeUpdate(rs: ResultSet, i: Int, b: B) = self.unsafeUpdate(rs, i, f(b))
  }

  def product[B](fb: Write[B]): Write[(A, B)] = new Write[(A, B)] {
    private val selfLength = self.length
    override lazy val puts = self.puts ++ fb.puts
    override val length = selfLength + fb.length
    override def values(ab: (A, B)) = self.values(ab._1) ++ fb.values(ab._2)
    override def unsafeSet(ps: PreparedStatement, i: Int, ab: (A, B)) = {
      self.unsafeSet(ps, i, ab._1)
      fb.unsafeSet(ps, i + selfLength, ab._2)
    }
    override def unsafeUpdate(rs: ResultSet, i: Int, ab: (A, B)) = {
      self.unsafeUpdate(rs, i, ab._1)
      fb.unsafeUpdate(rs, i + selfLength, ab._2)
    }
  }

  /**
   * Given a value of type `A` and an appropriately parameterized SQL string we
   * can construct a `Fragment`. If `sql` is unspecified a comma-separated list
   * of `length` placeholders will be used.
   */
  @SuppressWarnings(Array(
    "org.wartremover.warts.AsInstanceOf",
    "org.wartremover.warts.SeqApply",
    "org.wartremover.warts.Var",
    "org.wartremover.warts.While",
  ))
  def toFragment(a: A, sql: String = Write.placeholders(length)): Fragment = {
    val ps = puts
    val vs = values(a).iterator
    var elems = Chain.empty[Elem]
    var i = 0
    while (i < ps.length && vs.hasNext) {
      val v = vs.next()
      val elem = ps(i) match {
        case (p: Put[t], NoNulls) => Elem.Arg(v.asInstanceOf[t], p)
        case (p: Put[t], Nullable) => Elem.Opt(v.asInstanceOf[Option[t]], p)
      }
      elems = elems :+ elem
      i += 1
    }
    Fragment.fromParts(if (sql.isEmpty) Chain.empty else Chain.one(sql), elems, None)
  }

}

object Write extends Write1 {

  @SuppressWarnings(Array("org.wartremover.warts.Var", "org.wartremover.warts.While"))
  private[doobie] def placeholders(n: Int): String = n match {
    case n if n <= 0 => ""
    case 1 => "?"
    case _ =>
      val sb = new java.lang.StringBuilder(n * 2 - 1)
      val _ = sb.append('?')
      var i = 1
      while (i < n) {
        val _ = sb.append(",?")
        i += 1
      }
      sb.toString
  }

  def apply[A](using A: Write[A]): Write[A] = A

  given tuple2[A, B](using A: Write[A], B: Write[B]): Write[(A, B)] = (A, B).tupled
  given tuple3[A, B, C](using A: Write[A], B: Write[B], C: Write[C]): Write[(A, B, C)] = (A, B, C).tupled
  given tuple4[A, B, C, D](using A: Write[A], B: Write[B], C: Write[C], D: Write[D]): Write[(A, B, C, D)] =
    (A, B, C, D).tupled
  given tuple5[A, B, C, D, E](using
    A: Write[A],
    B: Write[B],
    C: Write[C],
    D: Write[D],
    E: Write[E],
  ): Write[(A, B, C, D, E)] = (A, B, C, D, E).tupled
  given tuple6[A, B, C, D, E, F](using
    A: Write[A],
    B: Write[B],
    C: Write[C],
    D: Write[D],
    E: Write[E],
    F: Write[F],
  ): Write[(A, B, C, D, E, F)] = (A, B, C, D, E, F).tupled

  given WriteContravariantSemigroupal: ContravariantSemigroupal[Write] = new ContravariantSemigroupal[Write] {
    override def contramap[A, B](fa: Write[A])(f: B => A) = fa.contramap(f)
    override def product[A, B](fa: Write[A], fb: Write[B]) = fa.product(fb)
  }

  given unit: Write[Unit] = new Write[Unit] {
    override val length = 0
    override val puts = ArraySeq.empty
    override def values(a: Unit) = Seq.empty
    override def set(a: Unit) = FPS.unit
    override def update(a: Unit) = FRS.unit
    override def unsafeSet(ps: PreparedStatement, i: Int, a: Unit) = ()
    override def unsafeUpdate(rs: ResultSet, i: Int, a: Unit) = ()
    override def toFragment(a: Unit, sql: String) = Fragment.const0(sql)
  }

  given fromPut[A](using P: Put[A]): Write[A] = new Write[A] {
    override val length = 1
    override lazy val puts = ArraySeq((P, NoNulls))
    override def values(a: A) = Seq(a)
    override def unsafeSet(ps: PreparedStatement, i: Int, a: A) = P.unsafeSetNonNullable(ps, i, a)
    override def unsafeUpdate(rs: ResultSet, i: Int, a: A) = P.unsafeUpdateNonNullable(rs, i, a)
    override def toFragment(a: A, sql: String) = Fragment.one(sql, Elem.Arg(a, P))
  }

  given fromPutOption[A](using P: Put[A]): Write[Option[A]] = new Write[Option[A]] {
    override val length = 1
    override lazy val puts = ArraySeq((P, Nullable))
    override def values(a: Option[A]) = Seq(a)
    override def unsafeSet(ps: PreparedStatement, i: Int, a: Option[A]) = P.unsafeSetNullable(ps, i, a)
    override def unsafeUpdate(rs: ResultSet, i: Int, a: Option[A]) = P.unsafeUpdateNullable(rs, i, a)
    override def toFragment(a: Option[A], sql: String) = Fragment.one(sql, Elem.Opt(a, P))
  }
}

sealed trait Write1 extends WriteDerive { this: Write.type =>

  given optional[A](using W: Write[A], ev: A <:!< Option[?]): Write[Option[A]] = {
    new Write[Option[A]] {
      override val puts = W.puts.map { case (g, _) => (g, Nullable) }
      override def values(a: Option[A]) = a match {
        case None => puts.map(_ => None)
        case Some(a) => W.values(a).map { o =>
            o.asMatchable match {
              case o: Option[t] => o
              case o => Option(o)
            }
          }
      }
      override def unsafeSet(ps: PreparedStatement, i: Int, a: Option[A]) = a match {
        case None => W.puts.zipWithIndex.foreach { case ((p, _), o) => p.unsafeSetNullable(ps, i + o, None) }
        case Some(a) => W.unsafeSet(ps, i, a)
      }
      override def unsafeUpdate(rs: ResultSet, i: Int, a: Option[A]) = a match {
        case None => W.puts.zipWithIndex.foreach { case ((p, _), o) => p.unsafeUpdateNullable(rs, i + o, None) }
        case Some(a) => W.unsafeUpdate(rs, i, a)
      }
    }
  }
}
