package doobie.postgres

import zio.test.ZIOSpecDefault
import zio.test.assertCompletes
import zio.test.assertTrue

object TextDerivationSuite extends ZIOSpecDefault {

  override val spec = suite("Text")(
    test("derives") {
      case class Foo(a: String, b: Int) derives Text
      val _ = Text[Foo]
      assertCompletes
    },
    test("contramap preserves unsafeArrayEncode") {
      case class Wrapped(s: String)
      given Text[Wrapped] = Text[String].contramap(_.s)
      assertTrue(Text[List[Wrapped]].encode(List(Wrapped("a,b"), Wrapped("c\"d\\e"))) == """{"a,b","c\\"d\\\\e"}""")
    },
    test("option encodes NULL in array context") {
      assertTrue(Text[List[Option[String]]].encode(List(Some("a"), None, Some("NULL"))) == """{"a",NULL,"NULL"}""") &&
      assertTrue(Text[Option[String]].encode(None) == "\\N")
    },
    test("char escapes COPY control chars and quotes in arrays") {
      assertTrue(Text[Char].encode('\t') == "\\t") &&
      assertTrue(Text[Char].encode('\\') == "\\\\") &&
      assertTrue(Text[List[Char]].encode(List('a', '"', '\\', '\n')) == """{"a","\\"","\\\\","\n"}""")
    },
    test("byteArray escapes properly in array context") {
      assertTrue(Text[Array[Byte]].encode(Array(0x01.toByte, 0xab.toByte)) == """\\x01ab""") &&
      assertTrue(
        Text[List[Array[Byte]]].encode(List(Array(0x01.toByte, 0xab.toByte), Array.emptyByteArray)) ==
          """{"\\\\x01ab","\\\\x"}""",
      )
    },
  )

}
