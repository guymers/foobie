// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package doobie.util

import java.sql.ResultSet
import scala.collection.immutable.ArraySeq
import scala.compiletime.erasedValue
import scala.compiletime.summonInline
import scala.deriving.Mirror

@SuppressWarnings(Array("org.wartremover.warts.Recursion"))
trait ReadDerive {

  inline def summonAll[T <: Tuple]: List[Read[?]] = inline erasedValue[T] match {
    case _: EmptyTuple => Nil
    case _: (t *: ts) => summonInline[Read[t]] :: summonAll[ts]
  }

  inline def derived[A](using m: Mirror.ProductOf[A]): Read[A] = {
    lazy val typeclasses = summonAll[m.MirroredElemTypes]
    new ReadDerivedInstance[A](m, typeclasses)
  }
}

class ReadDerivedInstance[A](m: Mirror.ProductOf[A], typeclasses: => List[Read[?]]) extends Read[A] {
  private lazy val instances = typeclasses
  override lazy val gets = instances.to(ArraySeq).flatMap(_.gets)
  override def unsafeGet(rs: ResultSet, i: Int) = {
    val values = Read.build(instances)(rs, i)
    m.fromProduct(Tuple.fromArray(values))
  }
  override private[doobie] def unsafeGetOpt(rs: ResultSet, i: Int, tracker: Read.NullTracker) =
    Read.buildOpt(instances)(rs, i, tracker).map(values => () => m.fromProduct(Tuple.fromArray(values())))
}
