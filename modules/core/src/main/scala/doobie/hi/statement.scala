// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package doobie.hi

import cats.effect.kernel.syntax.monadCancel.*
import doobie.FRS
import doobie.FS
import doobie.enumerated.FetchDirection
import doobie.enumerated.Holdability
import doobie.enumerated.ResultSetConcurrency
import doobie.enumerated.ResultSetType
import doobie.free.resultset.ResultSetIO
import doobie.free.statement.StatementIO

import java.sql.SQLWarning

/**
 * Module of high-level constructors for `StatementIO` actions.
 */
object statement {

  def addBatch(sql: String): StatementIO[Unit] =
    FS.addBatch(sql)

  val clearBatch: StatementIO[Unit] =
    FS.clearBatch

  val executeBatch: StatementIO[List[Int]] =
    FS.executeBatch.map(_.toList)

  def executeQuery[A](sql: String)(k: ResultSetIO[A]): StatementIO[A] =
    FS.executeQuery(sql).bracket(s => FS.embed(s, k))(s => FS.embed(s, FRS.close))

  def executeUpdate(sql: String): StatementIO[Int] =
    FS.executeUpdate(sql)

  val getFetchDirection: StatementIO[FetchDirection] =
    FS.getFetchDirection.flatMap(FetchDirection.fromIntF[StatementIO])

  val getFetchSize: StatementIO[Int] =
    FS.getFetchSize

  def getGeneratedKeys[A](k: ResultSetIO[A]): StatementIO[A] =
    FS.getGeneratedKeys.bracket(s => FS.embed(s, k))(s => FS.embed(s, FRS.close))

  val getMaxFieldSize: StatementIO[Int] =
    FS.getMaxFieldSize

  val getMaxRows: StatementIO[Int] =
    FS.getMaxRows

  // def getMoreResults(a: Int): StatementIO[Boolean] =
  //   Predef.???

  val getMoreResults: StatementIO[Boolean] =
    FS.getMoreResults

  val getQueryTimeout: StatementIO[Int] =
    FS.getQueryTimeout

  def getResultSet[A](k: ResultSetIO[A]): StatementIO[A] =
    FS.getResultSet.bracket(s => FS.embed(s, k))(s => Option(s).fold(FS.unit)(rs => FS.embed(rs, FRS.close)))

  val getResultSetConcurrency: StatementIO[ResultSetConcurrency] =
    FS.getResultSetConcurrency.flatMap(ResultSetConcurrency.fromIntF[StatementIO])

  val getResultSetHoldability: StatementIO[Holdability] =
    FS.getResultSetHoldability.flatMap(Holdability.fromIntF[StatementIO])

  val getResultSetType: StatementIO[ResultSetType] =
    FS.getResultSetType.flatMap(ResultSetType.fromIntF[StatementIO])

  val getUpdateCount: StatementIO[Int] =
    FS.getUpdateCount

  val getWarnings: StatementIO[SQLWarning] =
    FS.getWarnings

  def setCursorName(name: String): StatementIO[Unit] =
    FS.setCursorName(name)

  def setEscapeProcessing(a: Boolean): StatementIO[Unit] =
    FS.setEscapeProcessing(a)

  def setFetchDirection(fd: FetchDirection): StatementIO[Unit] =
    FS.setFetchDirection(fd.toInt)

  def setFetchSize(n: Int): StatementIO[Unit] =
    FS.setFetchSize(n)

  def setMaxFieldSize(n: Int): StatementIO[Unit] =
    FS.setMaxFieldSize(n)

  def setMaxRows(n: Int): StatementIO[Unit] =
    FS.setMaxRows(n)

  def setQueryTimeout(a: Int): StatementIO[Unit] =
    FS.setQueryTimeout(a)

}
