// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package doobie.postgres.circe

import doobie.util.Put
import io.circe.Encoder
import io.circe.Json
import org.postgresql.util.PGobject
import zio.test.ZIOSpecDefault
import zio.test.assertTrue

import scala.annotation.tailrec
import scala.util.Try

object InstancesSuite extends ZIOSpecDefault {

  override val spec = suite("Instances")(
    suite("depth limit")(
      test("scalars succeed at maxDepth = 0") {
        val jsonb = Instances.jsonbPut(0)
        val json = Instances.jsonPut(0)

        assertTrue(
          encodePGobject(jsonb, Json.Null).getValue == "null",
          encodePGobject(jsonb, Json.True).getValue == "true",
          encodePGobject(jsonb, Json.fromInt(42)).getValue == "42",
          encodePGobject(jsonb, Json.fromString("hello")).getValue == "\"hello\"",
          encodePGobject(json, Json.Null).getValue == "null",
          encodePGobject(json, Json.True).getValue == "true",
          encodePGobject(json, Json.fromInt(42)).getValue == "42",
          encodePGobject(json, Json.fromString("hello")).getValue == "\"hello\"",
        )
      },
      test("empty containers have depth 1") {
        val emptyArr = Json.arr()
        val emptyObj = Json.obj()
        val put0 = Instances.jsonbPut(0)
        val put1 = Instances.jsonbPut(1)

        assertTrue(
          failsWithIAE(encodePGobject(put0, emptyArr)),
          failsWithIAE(encodePGobject(put0, emptyObj)),
          encodePGobject(put1, emptyArr).getValue == "[]",
          encodePGobject(put1, emptyObj).getValue == "{}",
        )
      },
      test("enforces exact depth boundary for arrays and objects on jsonbPut and jsonPut") {
        val limit = 5
        val jsonbPut = Instances.jsonbPut(limit)
        val jsonPut = Instances.jsonPut(limit)

        val arrAtLimit = nestedArray(limit)
        val arrOverLimit = nestedArray(limit + 1)
        val objAtLimit = nestedObject(limit)
        val objOverLimit = nestedObject(limit + 1)

        assertTrue(
          encodePGobject(jsonbPut, arrAtLimit).getValue == arrAtLimit.noSpaces,
          encodePGobject(jsonbPut, arrAtLimit).getType == "jsonb",
          encodePGobject(jsonPut, arrAtLimit).getValue == arrAtLimit.noSpaces,
          encodePGobject(jsonPut, arrAtLimit).getType == "json",
          encodePGobject(jsonbPut, objAtLimit).getValue == objAtLimit.noSpaces,
          encodePGobject(jsonPut, objAtLimit).getValue == objAtLimit.noSpaces,
          failsWithIAE(encodePGobject(jsonbPut, arrOverLimit)),
          failsWithIAE(encodePGobject(jsonPut, arrOverLimit)),
          failsWithIAE(encodePGobject(jsonbPut, objOverLimit)),
          failsWithIAE(encodePGobject(jsonPut, objOverLimit)),
        )
      },
      test("catches excess depth in later sibling branches") {
        val put = Instances.jsonbPut(2)
        val ok = Json.arr(Json.arr(Json.fromInt(1)), Json.obj("k" -> Json.fromInt(2)))
        val tooDeep = Json.arr(Json.arr(Json.fromInt(1)), Json.arr(Json.arr(Json.fromInt(2))))

        assertTrue(
          encodePGobject(put, ok).getValue == ok.noSpaces,
          failsWithIAE(encodePGobject(put, tooDeep)),
        )
      },
      test("handles wide shallow JSON without exceeding depth") {
        val wide = Json.fromValues(Vector.fill(10_000)(Json.obj("k" -> Json.fromInt(1))))
        val put = doobie.postgres.circe.jsonb.instances.jsonbPut

        assertTrue(encodePGobject(put, wide).getValue.nonEmpty)
      },
      test("rejects deeply nested JSON without StackOverflowError on default instances") {
        val deepArr = nestedArray(10_000)
        val deepObj = nestedObject(10_000)

        val jsonbPut = doobie.postgres.circe.jsonb.instances.jsonbPut
        val jsonPut = doobie.postgres.circe.json.instances.jsonPut

        case class Wrapper(j: Json)
        given Encoder[Wrapper] = Encoder[Json].contramap(_.j)
        val encJsonbPut = doobie.postgres.circe.jsonb.instances.pgEncoderPutT[Wrapper]
        val encJsonPut = doobie.postgres.circe.json.instances.pgEncoderPut[Wrapper]

        assertTrue(
          failsWithIAE(encodePGobject(jsonbPut, deepArr)),
          failsWithIAE(encodePGobject(jsonbPut, deepObj)),
          failsWithIAE(encodePGobject(jsonPut, deepArr)),
          failsWithIAE(encodePGobject(jsonPut, deepObj)),
          failsWithIAE(encodePGobject(encJsonbPut, Wrapper(deepObj))),
          failsWithIAE(encodePGobject(encJsonPut, Wrapper(deepObj))),
        )
      },
      test("allows default maxDepth nesting on default instances") {
        val atDefaultArr = nestedArray(Instances.DefaultMaxDepth)
        val atDefaultObj = nestedObject(Instances.DefaultMaxDepth)
        val overDefaultArr = nestedArray(Instances.DefaultMaxDepth + 1)
        val overDefaultObj = nestedObject(Instances.DefaultMaxDepth + 1)

        val jsonbPut = doobie.postgres.circe.jsonb.instances.jsonbPut
        val jsonPut = doobie.postgres.circe.json.instances.jsonPut

        assertTrue(
          encodePGobject(jsonbPut, atDefaultArr).getValue == atDefaultArr.noSpaces,
          encodePGobject(jsonbPut, atDefaultObj).getValue == atDefaultObj.noSpaces,
          encodePGobject(jsonPut, atDefaultArr).getValue == atDefaultArr.noSpaces,
          encodePGobject(jsonPut, atDefaultObj).getValue == atDefaultObj.noSpaces,
          failsWithIAE(encodePGobject(jsonbPut, overDefaultArr)),
          failsWithIAE(encodePGobject(jsonbPut, overDefaultObj)),
          failsWithIAE(encodePGobject(jsonPut, overDefaultArr)),
          failsWithIAE(encodePGobject(jsonPut, overDefaultObj)),
        )
      },
      test("rejects negative maxDepth") {
        assertTrue(
          failsWithIAE(Instances.checkMaxDepth(Json.Null, -1)),
          failsWithIAE(encodePGobject(Instances.jsonbPut(-1), Json.Null)),
          failsWithIAE(encodePGobject(Instances.jsonPut(-1), Json.Null)),
        )
      },
    ),
  )

  private def nestedArray(depth: Int): Json = {
    @tailrec
    def loop(remaining: Int, acc: Json): Json =
      if (remaining <= 0) acc
      else loop(remaining - 1, Json.arr(acc))

    loop(depth, Json.fromInt(1))
  }

  private def nestedObject(depth: Int): Json = {
    @tailrec
    def loop(remaining: Int, acc: Json): Json =
      if (remaining <= 0) acc
      else loop(remaining - 1, Json.obj("a" -> acc))

    loop(depth, Json.fromInt(1))
  }

  private def encodePGobject[A](put: Put[A], value: A) = put.put.k(value).asInstanceOf[PGobject]

  private def failsWithIAE(f: => Any) = Try(f).failed.toOption.exists(_.isInstanceOf[IllegalArgumentException])

}
