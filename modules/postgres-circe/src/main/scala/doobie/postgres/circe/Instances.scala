// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package doobie.postgres.circe

import cats.syntax.either.*
import cats.syntax.show.*
import doobie.util.Get
import doobie.util.Put
import io.circe.*
import io.circe.jawn.*
import io.circe.syntax.*

import scala.annotation.tailrec

object Instances {

  val DefaultMaxDepth: Int = 512

  def checkMaxDepth(json: Json, maxDepth: Int): Unit = {
    require(maxDepth >= 0, s"maxDepth must be non-negative, got $maxDepth")

    @tailrec
    def loop(stack: List[Iterator[Json]], depth: Int): Unit = stack match {
      case Nil => ()
      case head :: tail if !head.hasNext =>
        loop(tail, depth - 1)
      case head :: _ =>
        val next = head.next()
        val children = next.asArray.map(_.iterator).orElse(next.asObject.map(_.values.iterator))
        children match {
          case Some(it) =>
            val nextDepth = depth + 1
            require(nextDepth <= maxDepth, s"JSON nesting depth exceeds maximum allowed depth of $maxDepth")
            loop(it :: stack, nextDepth)
          case None =>
            loop(stack, depth)
        }
    }

    loop(Iterator.single(json) :: Nil, 0)
  }

  def jsonbPut(maxDepth: Int): Put[Json] = {
    doobie.postgres.instances.json.jsonbPutFromString { json =>
      checkMaxDepth(json, maxDepth)
      json.noSpaces
    }
  }

  def jsonPut(maxDepth: Int): Put[Json] = {
    doobie.postgres.instances.json.jsonPutFromString { json =>
      checkMaxDepth(json, maxDepth)
      json.noSpaces
    }
  }

  trait JsonbInstances {
    given jsonbPut: Put[Json] =
      Instances.jsonbPut(DefaultMaxDepth)

    given jsonbGet: Get[Json] =
      doobie.postgres.instances.json.jsonbGetFromString(parse(_).leftMap(_.show))

    def pgEncoderPutT[A: Encoder]: Put[A] =
      Put[Json].tcontramap(_.asJson)

    def pgEncoderPut[A: Encoder]: Put[A] =
      Put[Json].contramap(_.asJson)

    def pgDecoderGetT[A: Decoder]: Get[A] =
      Get[Json].temap(json => json.as[A].leftMap(_.show))

    @SuppressWarnings(Array("org.wartremover.warts.Throw"))
    def pgDecoderGet[A: Decoder]: Get[A] =
      Get[Json].map(json => json.as[A].fold(throw _, identity))
  }

  trait JsonInstances {
    given jsonPut: Put[Json] =
      Instances.jsonPut(DefaultMaxDepth)

    given jsonGet: Get[Json] =
      doobie.postgres.instances.json.jsonGetFromString(parse(_).leftMap(_.show))

    def pgEncoderPutT[A: Encoder]: Put[A] =
      Put[Json].tcontramap(_.asJson)

    def pgEncoderPut[A: Encoder]: Put[A] =
      Put[Json].contramap(_.asJson)

    def pgDecoderGetT[A: Decoder]: Get[A] =
      Get[Json].temap(json => json.as[A].leftMap(_.show))

    @SuppressWarnings(Array("org.wartremover.warts.Throw"))
    def pgDecoderGet[A: Decoder]: Get[A] =
      Get[Json].map(json => json.as[A].fold(throw _, identity))

  }

}
