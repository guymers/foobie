// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package doobie.util

import cats.syntax.show.*

import scala.quoted.Expr
import scala.quoted.Quotes

/** Module for source positions. */
object pos {

  /** A source position. */
  case class Pos(path: String, line: Int) {

    def file: String =
      path.lastIndexOf(java.io.File.separatorChar.toString) match {
        case -1 => path
        case n => path.substring(n + 1)
      }

    override def toString =
      show"$file:$line"

  }

  object Pos {

    inline given instance: Pos = ${ originImpl }

    def originImpl(using ctx: Quotes): Expr[Pos] = {
      val rootPosition = ctx.reflect.Position.ofMacroExpansion
      val file = Expr(rootPosition.sourceFile.path)
      val line = Expr(rootPosition.startLine + 1)
      '{ Pos($file, $line) }
    }

  }

}
