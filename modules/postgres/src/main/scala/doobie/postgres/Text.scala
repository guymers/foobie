// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package doobie.postgres

import cats.ContravariantSemigroupal
import cats.Foldable
import cats.syntax.foldable.*

import scala.deriving.Mirror

/**
 * Typeclass for types that can be written as Postgres literal text, using the
 * default DELIMETER and NULL values, for use with `COPY`. If you wish to
 * implement an instance it's worth reading the documentation at the link below.
 * @see
 *   [[https://www.postgresql.org/docs/9.6/static/sql-copy.html Postgres `COPY` command]]
 */
@SuppressWarnings(Array("org.wartremover.warts.MutableDataStructures"))
trait Text[A] { outer =>

  /**
   * Construct an encoder for `A` that appends to the provided
   * [[StringBuilder]].
   * @param a
   *   the value to encode
   */
  def unsafeEncode(a: A, sb: StringBuilder): Unit

  /**
   * Variant of unsafeEncode, called for array members which require more
   * escaping. Same as unsafeEncode unless overridden.
   */
  def unsafeArrayEncode(a: A, sb: StringBuilder): Unit =
    unsafeEncode(a, sb)

  /** Encode `a`. */
  @SuppressWarnings(Array("org.wartremover.warts.ToString"))
  final def encode(a: A): String = {
    val sb = new StringBuilder
    unsafeEncode(a, sb)
    sb.toString
  }

  /** `Text` is a contravariant functor. */
  final def contramap[B](f: B => A): Text[B] = new Text[B] {
    override def unsafeEncode(b: B, sb: StringBuilder): Unit =
      outer.unsafeEncode(f(b), sb)
    override def unsafeArrayEncode(b: B, sb: StringBuilder): Unit =
      outer.unsafeArrayEncode(f(b), sb)
  }

  /** `Text` is semigroupal. */
  def product[B](fb: Text[B]): Text[(A, B)] = new Text[(A, B)] {
    def unsafeEncode(ab: (A, B), sb: StringBuilder) = {
      outer.unsafeEncode(ab._1, sb)
      val _ = sb.append(Text.DELIMETER)
      fb.unsafeEncode(ab._2, sb)
    }
  }

}

@SuppressWarnings(Array("org.wartremover.warts.MutableDataStructures"))
object Text extends TextInstances0 {
  def apply[A](using ev: Text[A]): ev.type = ev

  val DELIMETER: Char = '\t'
  val NULL: String = "\\N"

  /**
   * Construct an instance, given a function matching the `unsafeEncode`
   * signature.
   * @param f
   *   a function from `(A, DELIMETER, NULL) => StringBuilder => StringBuilder`
   */
  def instance[A](f: (A, StringBuilder) => Unit): Text[A] = new Text[A] {
    def unsafeEncode(a: A, sb: StringBuilder) = f(a, sb)
  }

  /** `Text` is both contravariant and semigroupal. */
  given CsvContravariantSemigroupal: ContravariantSemigroupal[Text] =
    new ContravariantSemigroupal[Text] {
      def contramap[A, B](fa: Text[A])(f: B => A) = fa.contramap(f)
      def product[A, B](fa: Text[A], fb: Text[B]): Text[(A, B)] = fa.product(fb)
    }

  // String encoder escapes any embedded `QUOTE` characters.
  given stringInstance: Text[String] =
    new Text[String] {

      // Standard char encodings that don't differ in array context
      def stdChar(c: Char, sb: StringBuilder): StringBuilder =
        c match {
          case '\b' => sb.append("\\b")
          case '\f' => sb.append("\\f")
          case '\n' => sb.append("\\n")
          case '\r' => sb.append("\\r")
          case '\t' => sb.append("\\t")
          case 0x0b => sb.append("\\v")
          case c => sb.append(c)
        }

      def unsafeEncode(s: String, sb: StringBuilder) =
        s.foreach {
          case '\\' => sb.append("\\\\") // backslash must be doubled
          case c => stdChar(c, sb)
        }

      // I am not confident about this encoder. Postgres seems not to be able to cope with low
      // control characters or high whitespace characters so these are simply filtered out in the
      // tests. It should accommodate arrays of non-pathological strings but it would be nice to
      // have a complete specification of what's actually happening.
      override def unsafeArrayEncode(s: String, sb: StringBuilder) = {
        val _ = sb.append('"')
        s.foreach {
          case '\"' => sb.append("\\\\\"")
          case '\\' => sb.append("\\\\\\\\") // srsly
          case c => stdChar(c, sb)
        }
        val _ = sb.append('"')
        ()
      }
    }

  // Char
  given charInstance: Text[Char] = stringInstance.contramap(_.toString)

  // Primitive Numerics
  given intInstance: Text[Int] = instance((n, sb) => { val _ = sb.append(n) })
  given shortInstance: Text[Short] = instance((n, sb) => { val _ = sb.append(n) })
  given longInstance: Text[Long] = instance((n, sb) => { val _ = sb.append(n) })
  given floatInstance: Text[Float] = instance((n, sb) => { val _ = sb.append(n) })
  given doubleInstance: Text[Double] = instance((n, sb) => { val _ = sb.append(n) })

  // Big Numerics
  given bigDecimalInstance: Text[BigDecimal] = instance { (n, sb) => { val _ = sb.append(n.toString) } }

  // Boolean
  given booleanInstance: Text[Boolean] =
    instance((b, sb) => { val _ = sb.append(b) })

  // Date, Time, etc.

  // Byte arrays in \\x01A3DD.. format.
  given byteArrayInstance: Text[Array[Byte]] = new Text[Array[Byte]] {
    private def appendHex(bs: Array[Byte], sb: StringBuilder): Unit =
      if (bs.length > 0) {
        val hex = BigInt(1, bs).toString(16)
        val pad = bs.length * 2 - hex.length
        (0 until pad).foreach(_ => sb.append("0"))
        val _ = sb.append(hex)
      }

    override def unsafeEncode(bs: Array[Byte], sb: StringBuilder): Unit = {
      val _ = sb.append("\\\\x")
      appendHex(bs, sb)
    }

    override def unsafeArrayEncode(bs: Array[Byte], sb: StringBuilder): Unit = {
      val _ = sb.append("\"\\\\\\\\x")
      appendHex(bs, sb)
      val _ = sb.append('"')
    }
  }

  given byteListInstance: Text[List[Byte]] = byteArrayInstance.contramap(_.toArray)

  // Any non-option Text can be lifted to Option
  given option[A](using csv: Text[A]): Text[Option[A]] = new Text[Option[A]] {
    override def unsafeEncode(a: Option[A], sb: StringBuilder): Unit = a match {
      case Some(v) => csv.unsafeEncode(v, sb)
      case None => val _ = sb.append(Text.NULL)
    }

    override def unsafeArrayEncode(a: Option[A], sb: StringBuilder): Unit = a match {
      case Some(v) => csv.unsafeArrayEncode(v, sb)
      case None => val _ = sb.append("NULL")
    }
  }

  // EmptyTuple isn't a valid Text but a single-element Tuple is
  given [A](using csv: Text[A]): Text[A *: EmptyTuple] =
    csv.contramap(_.head)

  // Tuples of more that one element
  given [H, T <: Tuple](using h: Text[H], t: Text[T]): Text[H *: T] =
    h.product(t).contramap(l => (l.head, l.tail))

  // Put is available for single-element products.
  given derived[P <: Product, A](using
    m: Mirror.ProductOf[P],
    i: m.MirroredElemTypes =:= A,
    t: Text[A],
  ): Text[P] =
    t.contramap(p => i(Tuple.fromProductTyped(p)))

}

trait TextInstances0 extends TextInstances1 { this: Text.type =>

  // Iterable and views thereof, as [nested] ARRAY
  @SuppressWarnings(Array("org.wartremover.warts.MutableDataStructures", "org.wartremover.warts.Var"))
  given iterableInstance[F[_], A](using ev: Text[A], f: F[A] => Iterable[A]): Text[F[A]] =
    instance { (fa, sb) =>
      var first = true
      val _ = sb.append("{")
      f(fa).foreach { a =>
        if (first) {
          first = false
        } else {
          val _ = sb.append(',')
        }
        ev.unsafeArrayEncode(a, sb)
      }
      val _ = sb.append('}')
      ()
    }

}

trait TextInstances1 { this: Text.type =>

  // Foldable, not as fast
  given foldableInstance[F[_]: Foldable, A](using Text[A]): Text[F[A]] =
    iterableInstance[List, A].contramap(_.toList)

}
