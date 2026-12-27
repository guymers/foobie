// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package doobie.util

import cats.Functor
import cats.Show
import cats.data.NonEmptyList
import cats.free.Coyoneda
import doobie.enumerated.JdbcType
import doobie.util.invariant.InvalidObjectMapping
import doobie.util.invariant.InvalidValue
import doobie.util.invariant.NonNullableColumnRead
import doobie.util.meta.Meta
import org.tpolecat.typename.*

import java.sql.ResultSet
import scala.reflect.ClassTag

sealed abstract class Get[A](
  val typeStack: NonEmptyList[Option[String]],
  val jdbcSources: NonEmptyList[JdbcType],
  val get: Coyoneda[[X] =>> (ResultSet, Int) => X, A],
) {

  protected def mapImpl[B](f: A => B, typ: Option[String]): Get[B]

  @SuppressWarnings(Array("org.wartremover.warts.Throw"))
  @throws[NonNullableColumnRead]
  final def unsafeGetNonNullable(rs: ResultSet, n: Int): A = {
    val i = get.fi(rs, n)
    if (rs.wasNull) throw NonNullableColumnRead(n, jdbcSources.head)
    get.k(i)
  }

  final def unsafeGetNullable(rs: ResultSet, n: Int): Option[A] = {
    val i = get.fi(rs, n)
    if (rs.wasNull) None else Some(get.k(i))
  }

  private[doobie] final def unsafeIsNull(rs: ResultSet, n: Int): Boolean = {
    val _ = get.fi(rs, n)
    rs.wasNull
  }

  /**
   * Apply `f` to values retrieved by this `Get`. Prefer `tmap` when possible
   * because it will allow for better diagnostics when checking queries. Note
   * that `null` values will not be transformed, so you do not need to (nor can
   * you) handle this case.
   */
  final def map[B](f: A => B): Get[B] =
    mapImpl(f, None)

  /**
   * Equivalent to `map`, but accumulates the destination type in the type stack
   * for improved diagnostics. Prefer this method when you have concrete types
   * or an available TypeName.
   */
  final def tmap[B](f: A => B)(using ev: TypeName[B]): Get[B] =
    mapImpl(f, Some(ev.value))

  /**
   * Equivalent to `tmap`, but allows the conversion to fail with an error
   * message.
   */
  @SuppressWarnings(Array("org.wartremover.warts.Throw"))
  final def temap[B](f: A => Either[String, B])(using Show[A], TypeName[A], TypeName[B]): Get[B] =
    tmap { a =>
      f(a) match {
        case Left(reason) => throw InvalidValue[A, B](a, reason)
        case Right(b) => b
      }
    }

  def fold[B](f: Get.Basic[A] => B, g: Get.Advanced[A] => B): B

}

object Get extends GetInstances {

  def apply[A](using ev: Get[A]): ev.type = ev

  /** Get instance for a basic JDBC type. */
  case class Basic[A](
    override val typeStack: NonEmptyList[Option[String]],
    override val jdbcSources: NonEmptyList[JdbcType],
    val jdbcSourceSecondary: List[JdbcType],
    override val get: Coyoneda[[X] =>> (ResultSet, Int) => X, A],
  ) extends Get[A](typeStack, jdbcSources, get) {

    protected def mapImpl[B](f: A => B, typ: Option[String]): Get[B] =
      copy(get = get.map(f), typeStack = typ :: typeStack)

    def fold[B](f: Get.Basic[A] => B, g: Get.Advanced[A] => B): B =
      f(this)

  }
  object Basic {

    def many[A](
      jdbcSources: NonEmptyList[JdbcType],
      jdbcSourceSecondary: List[JdbcType],
      get: (ResultSet, Int) => A,
    )(using ev: TypeName[A]): Basic[A] =
      Basic(NonEmptyList.of(Some(ev.value)), jdbcSources, jdbcSourceSecondary, Coyoneda.lift(get))

    def one[A: TypeName](
      jdbcSources: JdbcType,
      jdbcSourceSecondary: List[JdbcType],
      get: (ResultSet, Int) => A,
    ): Basic[A] =
      many(NonEmptyList.of(jdbcSources), jdbcSourceSecondary, get)

  }

  /** Get instance for an advanced JDBC type. */
  case class Advanced[A](
    override val typeStack: NonEmptyList[Option[String]],
    override val jdbcSources: NonEmptyList[JdbcType],
    val schemaTypes: NonEmptyList[String],
    override val get: Coyoneda[[X] =>> (ResultSet, Int) => X, A],
  ) extends Get[A](typeStack, jdbcSources, get) {

    protected def mapImpl[B](f: A => B, typ: Option[String]): Get[B] =
      copy(get = get.map(f), typeStack = typ :: typeStack)

    def fold[B](f: Get.Basic[A] => B, g: Get.Advanced[A] => B): B =
      g(this)

  }
  object Advanced {

    def many[A](
      jdbcSources: NonEmptyList[JdbcType],
      schemaTypes: NonEmptyList[String],
      get: (ResultSet, Int) => A,
    )(using ev: TypeName[A]): Advanced[A] =
      Advanced(NonEmptyList.of(Some(ev.value)), jdbcSources, schemaTypes, Coyoneda.lift(get))

    def one[A](
      jdbcSource: JdbcType,
      schemaTypes: NonEmptyList[String],
      get: (ResultSet, Int) => A,
    )(using ev: TypeName[A]): Advanced[A] =
      Advanced(NonEmptyList.of(Some(ev.value)), NonEmptyList.of(jdbcSource), schemaTypes, Coyoneda.lift(get))

    @SuppressWarnings(Array("org.wartremover.warts.AsInstanceOf", "org.wartremover.warts.Null"))
    def array[A >: Null <: AnyRef](schemaTypes: NonEmptyList[String]): Advanced[Array[A]] =
      one(
        JdbcType.Array,
        schemaTypes,
        (r, n) => {
          val a = r.getArray(n)
          (if (a == null) null else a.getArray).asInstanceOf[Array[A]]
        },
      )

    @SuppressWarnings(Array(
      "org.wartremover.warts.AsInstanceOf",
      "org.wartremover.warts.Null",
      "org.wartremover.warts.Throw",
    ))
    def other[A >: Null <: AnyRef: TypeName](schemaTypes: NonEmptyList[String])(using
      A: ClassTag[A],
    ): Advanced[A] =
      many(
        NonEmptyList.of(JdbcType.Other, JdbcType.JavaObject),
        schemaTypes,
        (rs, n) => {
          rs.getObject(n) match {
            case null => null
            case a =>
              // force the cast here rather than letting a potentially ill-typed value escape
              try A.runtimeClass.cast(a).asInstanceOf[A]
              catch {
                case _: ClassCastException => throw InvalidObjectMapping(A.runtimeClass, a.getClass)
              }
          }
        },
      )

  }

  /** A given Meta[A] means we also have a given Get[A]. */
  given fromMeta[A](using m: Meta[A]): Get[A] = m.get

}

trait GetInstances {

  /** @group Instances */
  given FunctorGet: Functor[Get] = new Functor[Get] {
    override def map[A, B](fa: Get[A])(f: A => B) = fa.map(f)
  }

  /** @group Instances */
  given ArrayTypeAsListGet[A](using ev: Get[Array[A]]): Get[List[A]] =
    ev.tmap(_.toList)

  /** @group Instances */
  given ArrayTypeAsVectorGet[A](using ev: Get[Array[A]]): Get[Vector[A]] =
    ev.tmap(_.toVector)

}
