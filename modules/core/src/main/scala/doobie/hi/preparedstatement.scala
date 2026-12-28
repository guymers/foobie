// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package doobie.hi

import cats.Foldable
import cats.data.Ior
import cats.effect.kernel.syntax.monadCancel.*
import cats.syntax.apply.*
import cats.syntax.foldable.*
import cats.syntax.traverse.*
import doobie.FPS
import doobie.FRS
import doobie.enumerated.ColumnNullable
import doobie.enumerated.FetchDirection
import doobie.enumerated.Holdability
import doobie.enumerated.JdbcType
import doobie.enumerated.Nullability.NullabilityKnown
import doobie.enumerated.ParameterMode
import doobie.enumerated.ParameterNullable
import doobie.enumerated.ResultSetConcurrency
import doobie.enumerated.ResultSetType
import doobie.free.preparedstatement.PreparedStatementIO
import doobie.free.resultset.ResultSetIO
import doobie.syntax.align.*
import doobie.util.Get
import doobie.util.Put
import doobie.util.Read
import doobie.util.Write
import doobie.util.analysis.*
import doobie.util.stream.repeatEvalChunks
import fs2.Stream

import java.sql.ParameterMetaData
import java.sql.ResultSetMetaData
import java.sql.SQLWarning

/**
 * Module of high-level constructors for `PreparedStatementIO` actions. Batching
 * operations are not provided; see the `statement` module for this
 * functionality.
 */
object preparedstatement {

  // fs2 handler, not public
  private def unrolled[A: Read](rs: java.sql.ResultSet, chunkSize: Int): Stream[PreparedStatementIO, A] =
    repeatEvalChunks(FPS.embed(rs, resultset.getNextChunk[A](chunkSize)))

  def stream[A: Read](chunkSize: Int): Stream[PreparedStatementIO, A] =
    Stream.bracket(FPS.executeQuery)(FPS.embed(_, FRS.close)).flatMap(unrolled[A](_, chunkSize))

  /**
   * Non-strict unit for capturing effects.
   */
  def delay[A](a: => A): PreparedStatementIO[A] =
    FPS.delay(a)

  val executeBatch: PreparedStatementIO[List[Int]] =
    FPS.executeBatch.map(_.toList)

  val addBatch: PreparedStatementIO[Unit] =
    FPS.addBatch

  /**
   * Add many sets of parameters and execute as a batch update, returning total
   * rows updated. Note that failed updates are not reported (see
   * https://github.com/tpolecat/doobie/issues/706). This API is likely to
   * change.
   */
  def addBatchesAndExecute[F[_]: Foldable, A: Write](fa: F[A]): PreparedStatementIO[Int] = {
    val ps = if (fa.isEmpty) {
      delay(Nil)
    } else {
      addBatches(fa) *> executeBatch
    }
    ps.map(_.foldLeft(0)((acc, n) => acc + n.max(0))) // treat negatives (failures) as no rows updated
  }

  /**
   * Add many sets of parameters.
   */
  def addBatches[F[_]: Foldable, A: Write](fa: F[A]): PreparedStatementIO[Unit] =
    addBatchesIterable(fa.toIterable)

  private def addBatchesIterable[A](fa: Iterable[A])(using W: Write[A]): PreparedStatementIO[Unit] =
    FPS.raw { ps =>
      fa.foreach { a =>
        W.unsafeSet(ps, 1, a)
        ps.addBatch()
      }
    }

  def executeQuery[A](k: ResultSetIO[A]): PreparedStatementIO[A] =
    FPS.executeQuery.bracket(s => FPS.embed(s, k))(s => FPS.embed(s, FRS.close))

  val executeUpdate: PreparedStatementIO[Int] =
    FPS.executeUpdate

  def executeUpdateWithUniqueGeneratedKeys[A: Read]: PreparedStatementIO[A] =
    executeUpdate *> getUniqueGeneratedKeys[A]

  def executeUpdateWithGeneratedKeys[A: Read](chunkSize: Int): Stream[PreparedStatementIO, A] =
    Stream.bracket(FPS.executeUpdate *> FPS.getGeneratedKeys)(FPS.embed(_, FRS.close)).flatMap(unrolled[A](_, chunkSize))

  /**
   * Compute the column `JdbcMeta` list for this `PreparedStatement`.
   */
  @SuppressWarnings(Array("org.wartremover.warts.Null"))
  def getColumnJdbcMeta: PreparedStatementIO[List[ColumnMeta]] =
    FPS.getMetaData.flatMap {
      case null => FPS.pure(Nil) // https://github.com/tpolecat/doobie/issues/262
      case md =>
        (1 to md.getColumnCount).toList.traverse { i =>
          for {
            n <- ColumnNullable.fromIntF[PreparedStatementIO](md.isNullable(i))
          } yield {
            val j = JdbcType.fromInt(md.getColumnType(i))
            val s = md.getColumnTypeName(i)
            val c = md.getColumnName(i)
            ColumnMeta(j, s, n.toNullability, c)
          }
        }
    }

  /**
   * Compute the column mappings for this `PreparedStatement` by aligning its
   * `JdbcMeta` with the `JdbcMeta` provided by a `Write` instance.
   */
  def getColumnMappings[A](using
    A: Read[A],
  ): PreparedStatementIO[List[Ior[(Get[?], NullabilityKnown), ColumnMeta]]] =
    getColumnJdbcMeta.map(m => A.gets.toList.align(m))

  val getFetchDirection: PreparedStatementIO[FetchDirection] =
    FPS.getFetchDirection.flatMap(FetchDirection.fromIntF[PreparedStatementIO])

  val getFetchSize: PreparedStatementIO[Int] =
    FPS.getFetchSize

  def getGeneratedKeys[A](k: ResultSetIO[A]): PreparedStatementIO[A] =
    FPS.getGeneratedKeys.bracket(s => FPS.embed(s, k))(s => FPS.embed(s, FRS.close))

  def getUniqueGeneratedKeys[A: Read]: PreparedStatementIO[A] =
    getGeneratedKeys(resultset.getUnique[A])

  /**
   * Compute the parameter `JdbcMeta` list for this `PreparedStatement`.
   */
  def getParameterJdbcMeta: PreparedStatementIO[List[ParameterMeta]] =
    FPS.getParameterMetaData.flatMap { md =>
      (1 to md.getParameterCount).toList.traverse { i =>
        for {
          n <- ParameterNullable.fromIntF[PreparedStatementIO](md.isNullable(i))
          m <- ParameterMode.fromIntF[PreparedStatementIO](md.getParameterMode(i))
        } yield {
          val j = JdbcType.fromInt(md.getParameterType(i))
          val s = md.getParameterTypeName(i)
          ParameterMeta(j, s, n.toNullability, m)
        }
      }
    }

  /**
   * Compute the parameter mappings for this `PreparedStatement` by aligning its
   * `JdbcMeta` with the `JdbcMeta` provided by a `Write` instance.
   */
  def getParameterMappings[A](using
    A: Write[A],
  ): PreparedStatementIO[List[Ior[(Put[?], NullabilityKnown), ParameterMeta]]] =
    getParameterJdbcMeta.map(m => A.puts.toList.align(m))

  val getMaxFieldSize: PreparedStatementIO[Int] =
    FPS.getMaxFieldSize

  val getMaxRows: PreparedStatementIO[Int] =
    FPS.getMaxRows

  val getMetaData: PreparedStatementIO[ResultSetMetaData] =
    FPS.getMetaData

  val getParameterMetaData: PreparedStatementIO[ParameterMetaData] =
    FPS.getParameterMetaData

  val getQueryTimeout: PreparedStatementIO[Int] =
    FPS.getQueryTimeout

  val getResultSetConcurrency: PreparedStatementIO[ResultSetConcurrency] =
    FPS.getResultSetConcurrency.flatMap(ResultSetConcurrency.fromIntF[PreparedStatementIO])

  val getResultSetHoldability: PreparedStatementIO[Holdability] =
    FPS.getResultSetHoldability.flatMap(Holdability.fromIntF[PreparedStatementIO])

  val getResultSetType: PreparedStatementIO[ResultSetType] =
    FPS.getResultSetType.flatMap(ResultSetType.fromIntF[PreparedStatementIO])

  val getWarnings: PreparedStatementIO[SQLWarning] =
    FPS.getWarnings

  /**
   * Set the given writable value.
   */
  def set[A](a: A)(using A: Write[A]): PreparedStatementIO[Unit] =
    A.set(a)

  def setCursorName(name: String): PreparedStatementIO[Unit] =
    FPS.setCursorName(name)

  def setEscapeProcessing(a: Boolean): PreparedStatementIO[Unit] =
    FPS.setEscapeProcessing(a)

  def setFetchDirection(fd: FetchDirection): PreparedStatementIO[Unit] =
    FPS.setFetchDirection(fd.toInt)

  def setFetchSize(n: Int): PreparedStatementIO[Unit] =
    FPS.setFetchSize(n)

  def setMaxFieldSize(n: Int): PreparedStatementIO[Unit] =
    FPS.setMaxFieldSize(n)

  def setMaxRows(n: Int): PreparedStatementIO[Unit] =
    FPS.setMaxRows(n)

  def setQueryTimeout(a: Int): PreparedStatementIO[Unit] =
    FPS.setQueryTimeout(a)

}
