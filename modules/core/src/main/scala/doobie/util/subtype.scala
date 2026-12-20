package doobie.util

import scala.annotation.implicitNotFound
import scala.util.NotGiven

@implicitNotFound("${A} must not be a subtype of ${B}")
trait <:!<[A, B] extends Serializable
object <:!< {
  given nsub[A, B](using NotGiven[A <:< B]): (A <:!< B) = new <:!<[A, B] {}
}
