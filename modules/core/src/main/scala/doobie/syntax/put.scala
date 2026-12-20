// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package doobie.syntax

import doobie.util.Put
import doobie.util.fragment.Elem.Arg
import doobie.util.fragment.Elem.Opt
import doobie.util.fragment.Fragment
import doobie.util.pos.Pos

@SuppressWarnings(Array("org.wartremover.warts.ImplicitConversion"))
trait ToPutOps {
  implicit final class PutOps[A: Put](private val a: A) {
    def fr(using Pos): Fragment = mkFragment("? ")
    def fr0(using Pos): Fragment = mkFragment("?")

    private def mkFragment(sql: String)(using pos: Pos) = Fragment(sql, List(Arg(a, Put[A])), Some(pos))
  }

  implicit final class OptionPutOps[A: Put](private val oa: Option[A]) {
    def fr(using Pos): Fragment = mkFragment("? ")
    def fr0(using Pos): Fragment = mkFragment("?")

    private def mkFragment(sql: String)(using pos: Pos) = Fragment(sql, List(Opt(oa, Put[A])), Some(pos))
  }
}

object put extends ToPutOps
