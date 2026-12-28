package ba.sake.regenesca

import scala.meta._
import scala.meta.dialects.Scala34

/** Compares the text, not only the structure */
class SourceMergerPlacementSuite extends BaseSuite {

  private val Q = "\"\"\""

  private def check(original: String, generated: String, expected: String)(implicit loc: munit.Location): Unit = {
    val generatedSource = generated.parse[Source].get
    val merged = SourceMerger().merge(original.parse[Source].get, generatedSource)
    assertNoDiff(merged, expected)
    assertEquals(SourceMerger().merge(merged.parse[Source].get, generatedSource), merged, "second run")
  }

  test("should not indent multi-line strings") {
    check(
      s"object O {\n  val a = 1\n}",
      s"object O {\n  val a = 1\n  val b = ${Q}SELECT 1\nFROM t$Q\n  def f = {\n    s${Q}x\n$${a}\n  y\n$Q\n  }\n}",
      s"object O {\n  val a = 1\n  val b = ${Q}SELECT 1\nFROM t$Q\n  def f = {\n    s${Q}x\n$${a}\n  y\n$Q\n  }\n}"
    )
  }

  test("should replace the generated indentation with the original one") {
    check(
      "object O {\n    val a = 1\n}",
      "  object O {\n    val a = 1\n  }\n  object Q { def f = {\n    g {\n      1\n    }\n  } }",
      "object O {\n    val a = 1\n}\nobject Q { def f = {\n  g {\n    1\n  }\n} }"
    )
    check(
      "object O {\n    val a = 1\n}",
      "object O {\n  val a = 1\n  def f = {\n    if (a) {\n      1\n    }\n  }\n}",
      "object O {\n    val a = 1\n    def f = {\n      if (a) {\n        1\n      }\n    }\n}"
    )
  }

  test("should add a val before the ones that use it") {
    check(
      "object O {\n  val a = 1 // one\n\n  // c is used\n  val c = a\n  val mine = c\n}",
      "object O {\n  val a = 1\n  val b = 5\n  val c = b\n  val d = c\n}",
      "object O {\n  val a = 1 // one\n\n  val b = 5\n  // c is used\n  val c = b\n  val mine = c\n  val d = c\n}"
    )
    check(
      "object O {\n  def f = {\n    val c = 1\n    foo(c)\n  }\n}",
      "object O {\n  def f = {\n    var b = 2\n    val c = b\n    foo(c)\n  }\n}",
      "object O {\n  def f = {\n    var b = 2\n    val c = b\n    foo(c)\n  }\n}"
    )
  }

  test("should add a val last if the user reordered the others") {
    check(
      "object O {\n  val c = 1\n  val a = 1\n}",
      "object O {\n  val a = 1\n  val b = a\n  val c = 1\n}",
      "object O {\n  val c = 1\n  val a = 1\n  val b = a\n}"
    )
  }

  test("should add after a comment in the same line") {
    check(
      "object O {\n  val a = 1 // one\n}",
      "object O {\n  val a = 1\n  val b = 2\n}",
      "object O {\n  val a = 1 // one\n  val b = 2\n}"
    )
  }

  test("should add params in the generated order") {
    check("case class P(a: Int, c: Int)", "case class P(a: Int, b: Int, c: Int)", "case class P(a: Int, b: Int, c: Int)")
    check("case class P(c: Int)", "case class P(a: Int, b: Int, c: Long)", "case class P(a: Int, b: Int, c: Long)")
    check("case class P(a: Int, mine: Int)", "case class P(a: Int, b: Int)", "case class P(a: Int, mine: Int, b: Int)")
    check(
      "case class P(a: Int, d: Int = 1)",
      "case class P(a: Int, b: Int, c: Int = 2, d: Int = 1)",
      "case class P(a: Int, b: Int, c: Int = 2, d: Int = 1)"
    )
  }

  test("should not reformat unchanged for-comprehensions") {
    check(
      "object O {\n  def mine = for (a <- as; b <- bs) yield a\n  for (x <- xs) println(x)\n}",
      "object O {\n  def gen = for (a <- as; b <- bs) yield b\n}",
      """object O {
        |  def mine = for (a <- as; b <- bs) yield a
        |  for (x <- xs) println(x)
        |  def gen = for {
        |              a <- as
        |              b <- bs
        |            } yield b
        |}""".stripMargin
    )
  }

  test("should add to an empty package") {
    check("package a.b\n", "package a.b\nimport x.y\nenum P { case A }", "package a.b\n\nimport x.y\nenum P { case A }\n")
    check("package a // one\n// two\n", "package a\nclass P", "package a // one\n// two\n\nclass P\n")
    check("package a {\n}", "package a { class P }", "package a {\n\n  class P\n}")
  }

  test("should add given imports") {
    check(
      "package a\n\nimport z.w // tail\n\nclass A",
      "package a\nimport x.{y, given}\nimport x.given\nimport x.{given Ord}\nclass A",
      "package a\n\nimport z.w // tail\nimport x.{ y, given }\nimport x.given Ord\n\nclass A"
    )
    check("package a\n\n/** doc */\nclass A", "package a\nimport x.y\nclass A", "package a\n\nimport x.y\n/** doc */\nclass A")
  }

  test("should add only the missing imports") {
    check(
      "import a.{b, c}\nclass A",
      "import a.b\nimport a.c\nimport a.e\nimport a.e\nclass A",
      "import a.{b, c}\nimport a.e\nclass A"
    )
  }

  test("should pair equal for-comprehension qualifiers in order") {
    check(
      "def r = for (_ <- a(1); _ <- a(2)) yield 1",
      "def r = for (_ <- a(3); _ <- a(4); _ <- a(5)) yield 2",
      """def r = for {
        |          _ <- a(3)
        |          _ <- a(4)
        |          _ <- a(5)
        |        } yield 1""".stripMargin
    )
  }
}
