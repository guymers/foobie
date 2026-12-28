// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package doobie.postgres.instances

import doobie.util.invariant.*
import doobie.util.meta.Meta
import org.tpolecat.typename.TypeName

import java.time.LocalDate
import scala.reflect.ClassTag

@SuppressWarnings(Array("org.wartremover.warts.AutoUnboxing"))
object array {

  // java.sql.Array::getArray returns an Object that may be of primitive type or of boxed type,
  // depending on the driver, so we can't really abstract over it. Also there's no telling what
  // happens with multi-dimensional arrays since most databases don't support them. So anyway here
  // we go with PostgreSQL support:
  //
  // PostgreSQL arrays show up as Array[AnyRef] with `null` for NULL, so that's mostly sensible;
  // there would be no way to distinguish 0 from NULL otherwise for an int[], for example. So,
  // these arrays can be multi-dimensional and can have NULL cells, but cannot have NULL slices;
  // i.e., {{1,2,3}, {4,5,NULL}} is ok but {{1,2,3}, NULL} is not. So this means we only have to
  // worry about Array[Array[...[A]]] and Array[Array[...[Option[A]]]] in our mappings.

  // Construct a pair of Meta instances for arrays of lifted (nullable) and unlifted (non-
  // nullable) reference types (as noted above, PostgreSQL doesn't ship arrays of primitives). The
  // automatic lifting to Meta will give us lifted and unlifted arrays, for a total of four variants
  // of each 1-d array type. In the non-nullable case we simply check for nulls and perform a cast;
  // in the nullable case we must copy the array in both directions to lift/unlift Option.
  private def boxedPair[A >: Null <: AnyRef: ClassTag](
    elemType: String,
    arrayType: String,
    arrayTypeT: String*,
  ): (Meta[Array[A]], Meta[Array[Option[A]]]) = {
    val raw = Meta.Advanced.array[A](elemType, arrayType, arrayTypeT*)
    boxedPairMeta(raw)
  }

  @SuppressWarnings(Array("org.wartremover.warts.Null"))
  private def boxedPairMeta[A >: Null <: AnyRef: ClassTag](
    raw: Meta[Array[A]],
  ): (Meta[Array[A]], Meta[Array[Option[A]]]) = (
    raw.timap(checkNull(_, NullableCellRead()))(checkNull(_, NullableCellUpdate())),
    raw.timap[Array[Option[A]]](_.map(Option(_)))(_.map(_.orNull)),
  )

  @SuppressWarnings(Array("org.wartremover.warts.Null", "org.wartremover.warts.Throw"))
  private def mappedPair[A >: Null <: AnyRef: ClassTag, B >: Null <: AnyRef: ClassTag](
    raw: Meta[Array[A]],
  )(f: A => B)(g: B => A)(using
    TypeName[Array[B]],
    TypeName[Array[Option[B]]],
  ): (Meta[Array[B]], Meta[Array[Option[B]]]) = (
    raw.timap(a => if (a == null) null else a.map(v => if (v == null) throw NullableCellRead() else f(v)))(a =>
      if (a == null) null else a.map(v => if (v == null) throw NullableCellUpdate() else g(v)),
    ),
    raw.timap(a => if (a == null) null else a.map(v => if (v == null) None else Some(f(v))))(a =>
      if (a == null) null
      else
        a.map {
          case Some(b) if b != null => g(b)
          case _ => null
        },
    ),
  )

  // Ensure `a`, which may be null, which is ok, contains no null elements.
  @SuppressWarnings(Array("org.wartremover.warts.Null", "org.wartremover.warts.Throw"))
  private def checkNull[B >: Null](a: Array[B], e: => Exception): Array[B] =
    if (a == null) null else if (a.exists(_ == null)) throw e else a

  // Arrays of lifted (nullable) and unlifted (non-nullable) Java wrapped primitives.
  // The type names provided here are what is reported by JDBC when metadata is requested; there
  // are numerous aliases but these are the ones we need.

  private val rawBooleanArray = Meta.Advanced.array[java.lang.Boolean]("bool", "_bool", "_bit")
  private val boxedPairBoolean = boxedPairMeta(rawBooleanArray)
  given unliftedBooleanArrayType: Meta[Array[java.lang.Boolean]] = boxedPairBoolean._1
  given liftedBooleanArrayType: Meta[Array[Option[java.lang.Boolean]]] = boxedPairBoolean._2

  private val rawShortArray = Meta.Advanced.array[java.lang.Short]("int2", "_int2")
  private val boxedPairShort = boxedPairMeta(rawShortArray)
  given unliftedShortArrayType: Meta[Array[java.lang.Short]] = boxedPairShort._1
  given liftedShortArrayType: Meta[Array[Option[java.lang.Short]]] = boxedPairShort._2

  private val rawIntegerArray = Meta.Advanced.array[java.lang.Integer]("int4", "_int4")
  private val boxedPairInteger = boxedPairMeta(rawIntegerArray)
  given unliftedIntegerArrayType: Meta[Array[java.lang.Integer]] = boxedPairInteger._1
  given liftedIntegerArrayType: Meta[Array[Option[java.lang.Integer]]] = boxedPairInteger._2

  private val rawLongArray = Meta.Advanced.array[java.lang.Long]("int8", "_int8")
  private val boxedPairLong = boxedPairMeta(rawLongArray)
  given unliftedLongArrayType: Meta[Array[java.lang.Long]] = boxedPairLong._1
  given liftedLongArrayType: Meta[Array[Option[java.lang.Long]]] = boxedPairLong._2

  private val rawFloatArray = Meta.Advanced.array[java.lang.Float]("float4", "_float4")
  private val boxedPairFloat = boxedPairMeta(rawFloatArray)
  given unliftedFloatArrayType: Meta[Array[java.lang.Float]] = boxedPairFloat._1
  given liftedFloatArrayType: Meta[Array[Option[java.lang.Float]]] = boxedPairFloat._2

  private val rawDoubleArray = Meta.Advanced.array[java.lang.Double]("float8", "_float8")
  private val boxedPairDouble = boxedPairMeta(rawDoubleArray)
  given unliftedDoubleArrayType: Meta[Array[java.lang.Double]] = boxedPairDouble._1
  given liftedDoubleArrayType: Meta[Array[Option[java.lang.Double]]] = boxedPairDouble._2

  private val boxedPairString = boxedPair[java.lang.String]("varchar", "_varchar", "_char", "_text", "_bpchar")
  given unliftedStringArrayType: Meta[Array[java.lang.String]] = boxedPairString._1
  given liftedStringArrayType: Meta[Array[Option[java.lang.String]]] = boxedPairString._2

  private val boxedPairUUID = boxedPair[java.util.UUID]("uuid", "_uuid")
  given unliftedUUIDArrayType: Meta[Array[java.util.UUID]] = boxedPairUUID._1
  given liftedUUIDArrayType: Meta[Array[Option[java.util.UUID]]] = boxedPairUUID._2

  private val rawBigDecimalArray = Meta.Advanced.array[java.math.BigDecimal]("numeric", "_decimal", "_numeric")
  private val boxedPairBigDecimal = boxedPairMeta(rawBigDecimalArray)
  given unliftedBigDecimalArrayType: Meta[Array[java.math.BigDecimal]] = boxedPairBigDecimal._1
  given liftedBigDecimalArrayType: Meta[Array[Option[java.math.BigDecimal]]] = boxedPairBigDecimal._2

  private val rawDateArray = Meta.Advanced.array[java.sql.Date]("date", "_date")
  private val boxedPairDate = boxedPairMeta(rawDateArray)
  given unliftedDateArrayType: Meta[Array[java.sql.Date]] = boxedPairDate._1
  given liftedDateArrayType: Meta[Array[Option[java.sql.Date]]] = boxedPairDate._2

  private val mappedPairLocalDate = mappedPair(rawDateArray)(_.toLocalDate)(java.sql.Date.valueOf)
  given unliftedLocalDateArrayType: Meta[Array[LocalDate]] = mappedPairLocalDate._1
  given liftedLocalDateArrayType: Meta[Array[Option[LocalDate]]] = mappedPairLocalDate._2

  private val boxedPairTimestamp = boxedPair[java.sql.Timestamp]("timestamp", "_timestamp")
  given unliftedTimestampArrayType: Meta[Array[java.sql.Timestamp]] = boxedPairTimestamp._1
  given liftedTimestampArrayType: Meta[Array[Option[java.sql.Timestamp]]] = boxedPairTimestamp._2

  // Unboxed equivalents (actually identical in the lifted case). We require that B is the unboxed
  // equivalent of A, otherwise this will fail in spectacular fashion, and we're using a cast in the
  // lifted case because the representation is identical, assuming no nulls. In the long run this
  // may need to become something slower but safer. Unclear.
  @SuppressWarnings(Array(
    "org.wartremover.warts.AsInstanceOf",
    "org.wartremover.warts.Null",
    "org.wartremover.warts.Throw",
  ))
  private def unboxedPair[A >: Null <: AnyRef: ClassTag, B <: AnyVal: ClassTag](
    raw: Meta[Array[A]],
    f: A => B,
    g: B => A,
  )(using
    boxedLifted: Meta[Array[Option[A]]],
  ): (Meta[Array[B]], Meta[Array[Option[B]]]) =
    (
      raw.timap(a => if (a == null) null else a.map(v => if (v == null) throw NullableCellRead() else f(v)))(a => if (a == null) null else a.map(g)),
      boxedLifted.timap(_.asInstanceOf[Array[Option[B]]])(_.asInstanceOf[Array[Option[A]]]),
    )

  // Arrays of lifted (nullable) and unlifted (non-nullable) AnyVals
  private val unboxedPairBoolean = unboxedPair[java.lang.Boolean, Boolean](rawBooleanArray, Boolean2boolean, boolean2Boolean)
  given unliftedUnboxedBooleanArrayType: Meta[Array[Boolean]] = unboxedPairBoolean._1
  given liftedUnboxedBooleanArrayType: Meta[Array[Option[Boolean]]] = unboxedPairBoolean._2

  private val unboxedPairShort = unboxedPair[java.lang.Short, Short](rawShortArray, Short2short, short2Short)
  given unliftedUnboxedShortArrayType: Meta[Array[Short]] = unboxedPairShort._1
  given liftedUnboxedShortArrayType: Meta[Array[Option[Short]]] = unboxedPairShort._2

  private val unboxedPairInteger = unboxedPair[java.lang.Integer, Int](rawIntegerArray, Integer2int, int2Integer)
  given unliftedUnboxedIntegerArrayType: Meta[Array[Int]] = unboxedPairInteger._1
  given liftedUnboxedIntegerArrayType: Meta[Array[Option[Int]]] = unboxedPairInteger._2

  private val unboxedPairLong = unboxedPair[java.lang.Long, Long](rawLongArray, Long2long, long2Long)
  given unliftedUnboxedLongArrayType: Meta[Array[Long]] = unboxedPairLong._1
  given liftedUnboxedLongArrayType: Meta[Array[Option[Long]]] = unboxedPairLong._2

  private val unboxedPairFloat = unboxedPair[java.lang.Float, Float](rawFloatArray, Float2float, float2Float)
  given unliftedUnboxedFloatArrayType: Meta[Array[Float]] = unboxedPairFloat._1
  given liftedUnboxedFloatArrayType: Meta[Array[Option[Float]]] = unboxedPairFloat._2

  private val unboxedPairDouble = unboxedPair[java.lang.Double, Double](rawDoubleArray, Double2double, double2Double)
  given unliftedUnboxedDoubleArrayType: Meta[Array[Double]] = unboxedPairDouble._1
  given liftedUnboxedDoubleArrayType: Meta[Array[Option[Double]]] = unboxedPairDouble._2

  // Arrays of scala.BigDecimal - special case as BigDecimal can be null
  private val mappedPairBigDecimal = mappedPair(rawBigDecimalArray)(BigDecimal.apply)(_.bigDecimal)
  given bigDecimalMeta: Meta[Array[BigDecimal]] = mappedPairBigDecimal._1
  given optionBigDecimalMeta: Meta[Array[Option[BigDecimal]]] = mappedPairBigDecimal._2
}
