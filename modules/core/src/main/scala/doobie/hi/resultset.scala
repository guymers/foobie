// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package doobie.hi

import cats.Alternative
import cats.data.NonEmptyList
import cats.syntax.monad.*
import doobie.FRS
import doobie.enumerated.FetchDirection
import doobie.enumerated.Holdability
import doobie.free.resultset.ResultSetIO
import doobie.util.Read
import doobie.util.Write
import doobie.util.invariant.*
import doobie.util.stream.repeatEvalChunks
import fs2.Stream

import java.sql.ResultSetMetaData
import java.sql.SQLWarning
import scala.collection.Factory
import scala.collection.immutable.ArraySeq
import scala.collection.mutable

/**
 * Module of high-level constructors for `ResultSetIO` actions.
 */
object resultset {

  /**
   * Non-strict unit for capturing effects.
   */
  def delay[A](a: => A): ResultSetIO[A] =
    FRS.delay(a)

  def absolute(row: Int): ResultSetIO[Boolean] =
    FRS.absolute(row)

  val afterLast: ResultSetIO[Unit] =
    FRS.afterLast

  val beforeFirst: ResultSetIO[Unit] =
    FRS.beforeFirst

  val cancelRowUpdates: ResultSetIO[Unit] =
    FRS.cancelRowUpdates

  val clearWarnings: ResultSetIO[Unit] =
    FRS.clearWarnings

  val deleteRow: ResultSetIO[Unit] =
    FRS.deleteRow

  val first: ResultSetIO[Boolean] =
    FRS.first

  /**
   * Read a value of type `A`.
   */
  def get[A](using A: Read[A]): ResultSetIO[A] =
    A.get

  /**
   * Consumes the remainder of the resultset, reading each row as a value of
   * type `A` and accumulating them in a standard library collection via
   * `CanBuildFrom`.
   */
  @SuppressWarnings(Array("org.wartremover.warts.MutableDataStructures", "org.wartremover.warts.While"))
  def build[F[_], A](using F: Factory[A, F[A]], A: Read[A]): ResultSetIO[F[A]] =
    FRS.raw { rs =>
      val b = F.newBuilder
      while (rs.next) {
        val _ = b += A.unsafeGet(rs, 1)
      }
      b.result()
    }

  /**
   * Consumes the remainder of the resultset, reading each row as a value of
   * type `(A, B)` and accumulating them in a standard library collection via
   * `CanBuildFrom`.
   */
  @SuppressWarnings(Array("org.wartremover.warts.MutableDataStructures", "org.wartremover.warts.While"))
  def buildPair[F[_, _], A, B](using F: Factory[(A, B), F[A, B]], A: Read[(A, B)]): ResultSetIO[F[A, B]] =
    FRS.raw { rs =>
      val b = F.newBuilder
      while (rs.next) {
        val _ = b += A.unsafeGet(rs, 1)
      }
      b.result()
    }

  /**
   * Consumes the remainder of the resultset, reading each row as a value of
   * type `A`, mapping to `B`, and accumulating them in a standard library
   * collection via `CanBuildFrom`. This unusual constructor is a workaround for
   * the CanBuildFrom not having a sensible contravariant functor instance.
   */
  @SuppressWarnings(Array("org.wartremover.warts.MutableDataStructures", "org.wartremover.warts.While"))
  def buildMap[F[_], A, B](f: A => B)(using F: Factory[B, F[B]], A: Read[A]): ResultSetIO[F[B]] =
    FRS.raw { rs =>
      val b = F.newBuilder
      while (rs.next) {
        val _ = b += f(A.unsafeGet(rs, 1))
      }
      b.result()
    }

  /**
   * Consumes the remainder of the resultset, reading each row as a value of
   * type `A` and accumulating them in a `Vector`.
   */
  def vector[A: Read]: ResultSetIO[Vector[A]] =
    build[Vector, A]

  /**
   * Consumes the remainder of the resultset, reading each row as a value of
   * type `A` and accumulating them in a `List`.
   */
  def list[A: Read]: ResultSetIO[List[A]] =
    build[List, A]

  /**
   * Like `getNext` but loops until the end of the resultset, gathering results
   * in a `MonadPlus`.
   */
  def accumulate[G[_]: Alternative, A: Read]: ResultSetIO[G[A]] =
    get[A].whileM(next)

  /**
   * Updates a value of type `A`.
   */
  def update[A](a: A)(using A: Write[A]): ResultSetIO[Unit] =
    A.update(a)

  /**
   * Similar to `next >> get` but lifted into `Option`; returns `None` when no
   * more rows are available.
   */
  def getNext[A](using A: Read[A]): ResultSetIO[Option[A]] =
    FRS.raw { rs =>
      if (rs.next()) Some(A.unsafeGet(rs, 1))
      else None
    }

  /**
   * Similar to `getNext` but reads `chunkSize` rows at a time (the final chunk
   * in a resultset may be smaller). A non-positive `chunkSize` yields an empty
   * `Seq` and consumes no rows.
   */
  @SuppressWarnings(Array(
    "org.wartremover.warts.AsInstanceOf",
    "org.wartremover.warts.MutableDataStructures",
    "org.wartremover.warts.Var",
    "org.wartremover.warts.While",
  ))
  def getNextChunk[A](chunkSize: Int)(using A: Read[A]): ResultSetIO[Seq[A]] =
    FRS.raw { rs =>
      var n = chunkSize
      val b = mutable.ArrayBuilder.make[Any]
      while (n > 0 && rs.next()) {
        val _ = b += A.unsafeGet(rs, 1)
        n -= 1
      }
      ArraySeq.unsafeWrapArray(b.result()).asInstanceOf[Seq[A]]
    }

  /**
   * Similar to `getNext` but reads `chunkSize` rows at a time (the final chunk
   * in a resultset may be smaller). A non-positive `chunkSize` yields an empty
   * `Vector` and consumes no rows.
   */
  @SuppressWarnings(Array(
    "org.wartremover.warts.MutableDataStructures",
    "org.wartremover.warts.Var",
    "org.wartremover.warts.While",
  ))
  def getNextChunkV[A](chunkSize: Int)(using A: Read[A]): ResultSetIO[Vector[A]] =
    FRS.raw { rs =>
      var n = chunkSize
      val b = Vector.newBuilder[A]
      while (n > 0 && rs.next) {
        val _ = b += A.unsafeGet(rs, 1)
        n -= 1
      }
      b.result()
    }

  /**
   * Equivalent to `getNext`, but verifies that there is exactly one row
   * remaining.
   * @throws doobie.util.invariant.UnexpectedCursorPosition
   *   if there is not exactly one row remaining
   */
  @SuppressWarnings(Array("org.wartremover.warts.Throw"))
  def getUnique[A](using A: Read[A]): ResultSetIO[A] =
    FRS.raw { rs =>
      if (!rs.next()) throw UnexpectedEnd()
      val a = A.unsafeGet(rs, 1)
      if (rs.next()) throw UnexpectedContinuation()
      a
    }

  /**
   * Equivalent to `getNext`, but verifies that there is at most one row
   * remaining.
   * @throws doobie.util.invariant.UnexpectedContinuation
   *   if there is more than one row remaining
   */
  @SuppressWarnings(Array("org.wartremover.warts.Throw"))
  def getOption[A](using A: Read[A]): ResultSetIO[Option[A]] =
    FRS.raw { rs =>
      if (!rs.next()) None
      else {
        val a = A.unsafeGet(rs, 1)
        if (rs.next()) throw UnexpectedContinuation()
        Some(a)
      }
    }

  /**
   * Consumes the remainder of the resultset, but verifies that there is at
   * least one row remaining.
   * @throws doobie.util.invariant.UnexpectedEnd
   *   if there is not at least one row remaining
   */
  @SuppressWarnings(Array(
    "org.wartremover.warts.MutableDataStructures",
    "org.wartremover.warts.Throw",
    "org.wartremover.warts.While",
  ))
  def nel[A](using A: Read[A]): ResultSetIO[NonEmptyList[A]] =
    FRS.raw { rs =>
      if (!rs.next()) throw UnexpectedEnd()
      val head = A.unsafeGet(rs, 1)
      val b = List.newBuilder[A]
      while (rs.next()) {
        val _ = b += A.unsafeGet(rs, 1)
      }
      NonEmptyList(head, b.result())
    }

  /**
   * Stream that reads from the `ResultSet` and returns a stream of `A`s. This
   * is the preferred mechanism for dealing with query results.
   */
  def stream[A: Read](chunkSize: Int): Stream[ResultSetIO, A] =
    repeatEvalChunks(getNextChunk[A](chunkSize))

  val getFetchDirection: ResultSetIO[FetchDirection] =
    FRS.getFetchDirection.flatMap(FetchDirection.fromIntF[ResultSetIO])

  val getFetchSize: ResultSetIO[Int] =
    FRS.getFetchSize

  val getHoldability: ResultSetIO[Holdability] =
    FRS.getHoldability.flatMap(Holdability.fromIntF[ResultSetIO])

  val getMetaData: ResultSetIO[ResultSetMetaData] =
    FRS.getMetaData

  val getRow: ResultSetIO[Int] =
    FRS.getRow

  val getWarnings: ResultSetIO[Option[SQLWarning]] =
    FRS.getWarnings.map(Option(_))

  val insertRow: ResultSetIO[Unit] =
    FRS.insertRow

  val isAfterLast: ResultSetIO[Boolean] =
    FRS.isAfterLast

  val isBeforeFirst: ResultSetIO[Boolean] =
    FRS.isBeforeFirst

  val isFirst: ResultSetIO[Boolean] =
    FRS.isFirst

  val isLast: ResultSetIO[Boolean] =
    FRS.isLast

  val last: ResultSetIO[Boolean] =
    FRS.last

  val moveToCurrentRow: ResultSetIO[Unit] =
    FRS.moveToCurrentRow

  val moveToInsertRow: ResultSetIO[Unit] =
    FRS.moveToInsertRow

  val next: ResultSetIO[Boolean] =
    FRS.next

  val previous: ResultSetIO[Boolean] =
    FRS.previous

  val refreshRow: ResultSetIO[Unit] =
    FRS.refreshRow

  def relative(n: Int): ResultSetIO[Boolean] =
    FRS.relative(n)

  val rowDeleted: ResultSetIO[Boolean] =
    FRS.rowDeleted

  val rowInserted: ResultSetIO[Boolean] =
    FRS.rowInserted

  val rowUpdated: ResultSetIO[Boolean] =
    FRS.rowUpdated

  def setFetchDirection(fd: FetchDirection): ResultSetIO[Unit] =
    FRS.setFetchDirection(fd.toInt)

  def setFetchSize(n: Int): ResultSetIO[Unit] =
    FRS.setFetchSize(n)

}
