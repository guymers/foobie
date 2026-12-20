// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package doobie.syntax

import cats.syntax.foldable.*
import doobie.syntax.SqlInterpolator.SingleFragment
import doobie.util.Write
import doobie.util.fragment.Fragment
import doobie.util.pos.Pos

import scala.language.implicitConversions

object SqlInterpolator {
  opaque type SingleFragment = Fragment
  object SingleFragment {
    def apply(fr: Fragment): SingleFragment = fr
    val empty: SingleFragment = Fragment.empty

    extension (sf: SingleFragment) {
      def fr: Fragment = sf
    }

    @SuppressWarnings(Array("org.wartremover.warts.ImplicitConversion"))
    implicit def fromFragment(fr: Fragment): SingleFragment = fr
    @SuppressWarnings(Array("org.wartremover.warts.ImplicitConversion"))
    implicit def fromWrite[A](a: A)(using write: Write[A]): SingleFragment = write.toFragment(a)
  }
}

/**
 * String interpolator for SQL literals. An expression of the form `sql".. \$a
 * ... \$b ..."` with interpolated values of type `A` and `B` (which must have
 * instances of `Put`) yields a value of type [[Fragment]].
 */
trait ToSqlInterpolator {
  extension (sc: StringContext) {
    private def mkFragment(parts: List[SingleFragment], token: Boolean)(using pos: Pos): Fragment = {
      val last = if (token) Fragment(" ", Nil, None) else Fragment.empty

      sc.parts.toList
        .map(sql => SingleFragment(Fragment(sql, Nil, Some(pos))))
        .zipAll(parts, SingleFragment.empty, SingleFragment(last))
        .flatMap { case (a, b) => List(a.fr, b.fr) }
        .combineAll
    }

    /**
     * Interpolator for a statement fragment that can contain interpolated
     * values. When inserted into the final SQL statement this fragment will be
     * followed by a space. This is normally what you want, and it makes it
     * easier to concatenate fragments because you don't need to think about
     * intervening whitespace. If you do not want this behavior, use `fr0`.
     */
    def fr(a: SingleFragment*)(using Pos): Fragment = mkFragment(a.toList, token = true)

    /** Alternative name for the `fr0` interpolator. */
    def sql(a: SingleFragment*)(using Pos): Fragment = mkFragment(a.toList, token = false)

    /**
     * Interpolator for a statement fragment that can contain interpolated
     * values. Unlike `fr` no attempt is made to be helpful with respect to
     * whitespace.
     */
    def fr0(a: SingleFragment*)(using Pos): Fragment = mkFragment(a.toList, token = false)
  }
}

object string extends ToSqlInterpolator
