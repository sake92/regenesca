package ba.sake.regenesca

import scala.meta._
import scala.meta.dialects.Scala34

/** Modifiers, parent types and secondary constructors */
class SourceMergerHeadersSuite extends BaseSuite {

  private val merger = SourceMerger()

  private def checkMerge(original: String, generated: String, expected: String, merger: SourceMerger = merger)(implicit
      loc: munit.Location
  ): Unit = {
    val generatedSource = generated.parse[Source].get
    val expectedSource = expected.parse[Source].get
    val merged = merger.merge(original.parse[Source].get, generatedSource)
    assertEqStructure(merged, expectedSource)
    assertEqStructure(merger.merge(merged.parse[Source].get, generatedSource), expectedSource)
  }

  test("should not duplicate a constructor modifier") {
    checkMerge(
      "case class P private (a: Int)",
      "case class P private (a: Int)",
      "case class P private (a: Int)"
    )
    checkMerge(
      "case class P(a: Int)",
      "case class P private (a: Int)",
      "case class P private (a: Int)"
    )
    checkMerge(
      "class P @Inject() private (a: Int)",
      "class P @Inject() private (a: Int)",
      "class P @Inject() private (a: Int)"
    )
  }

  test("should replace a constructor access modifier") {
    checkMerge(
      "class P private (a: Int)",
      "class P private[lib] (a: Int)",
      "class P private[lib] (a: Int)"
    )
    checkMerge(
      "class P protected (a: Int)",
      "class P private (a: Int)",
      "class P private (a: Int)"
    )
  }

  test("should add missing class, trait and object modifiers") {
    checkMerge(
      "class P(a: Int)",
      "final class P(a: Int)",
      "final class P(a: Int)"
    )
    checkMerge(
      "case class P(a: Int)",
      "final case class P(a: Int)",
      "final case class P(a: Int)"
    )
    checkMerge(
      "final class P(a: Int)",
      "final case class P(a: Int)",
      "final case class P(a: Int)"
    )
    checkMerge(
      "@user class P(a: Int)",
      "@gen final class P(a: Int)",
      "@gen @user final class P(a: Int)"
    )
    checkMerge(
      "trait T { def a = 1 }",
      "sealed trait T",
      "sealed trait T { def a = 1 }"
    )
    checkMerge(
      "object O { def a = 1 }",
      "case object O",
      "case object O { def a = 1 }"
    )
    checkMerge(
      "private class P",
      "private[lib] class P",
      "private[lib] class P"
    )
  }

  test("should keep user modifiers") {
    checkMerge(
      "sealed class P(a: Int)",
      "class P(a: Int)",
      "sealed class P(a: Int)"
    )
    checkMerge(
      "sealed class P(a: Int)",
      "final class P(a: Int)",
      "sealed class P(a: Int)"
    )
    checkMerge(
      "abstract class P(a: Int)",
      "final class P(a: Int)",
      "abstract class P(a: Int)"
    )
  }

  test("should overwrite generated annotation arguments and keep the others") {
    def check(original: String, generated: String, expected: String)(implicit loc: munit.Location): Unit =
      checkMerge(s"$original class P", s"$generated class P", s"$expected class P")
    // positional
    check(
      """@table("mine")""",
      """@table("gen")""",
      """@table("gen")"""
    )
    check(
      """@table("a b")""",
      """@table("ab")""",
      """@table("ab")"""
    )
    check(
      """@table("mine", "extra")""",
      """@table("gen")""",
      """@table("gen", "extra")"""
    )
    check(
      """@table("mine")""",
      """@table("gen", 1, 2)""",
      """@table("gen", 1, 2)"""
    )
    // named, in any order
    check(
      """@table(description = "mine", name = "old")""",
      """@table(name = "gen", schema = "s")""",
      """@table(description = "mine", name = "gen", schema = "s")"""
    )
    // mixed
    check(
      """@table("old", description = "mine")""",
      """@table("gen", schema = "s")""",
      """@table("gen", description = "mine", schema = "s")"""
    )
    check(
      """@table(description = "mine")""",
      """@table("gen", 1)""",
      """@table("gen", 1, description = "mine")"""
    )
    // without arguments
    check(
      "@table",
      """@table("gen")""",
      """@table("gen")"""
    )
    check(
      "@table()",
      """@table("gen")""",
      """@table("gen")"""
    )
    check(
      """@table(description = "mine")""",
      "@table",
      """@table(description = "mine")"""
    )
    // several param lists
    check(
      """@table("old")(1)""",
      """@table("gen")(2)(3)""",
      """@table("gen")(2)(3)"""
    )
    // only in the user's code
    check(
      """@mine("x") @table("old")""",
      """@table("gen")""",
      """@mine("x") @table("gen")"""
    )
  }

  test("should merge annotation arguments of traits, objects and constructors") {
    checkMerge(
      """@a(x = 1, y = 2) trait T""",
      """@a(x = 3) trait T""",
      """@a(x = 3, y = 2) trait T"""
    )
    checkMerge(
      """@a(x = 1, y = 2) object O""",
      """@a(x = 3) object O""",
      """@a(x = 3, y = 2) object O"""
    )
    checkMerge(
      """class P @a(x = 1, y = 2) (b: Int)""",
      """class P @a(x = 3) (b: Int)""",
      """class P @a(x = 3, y = 2) (b: Int)"""
    )
  }

  test("should add only the missing repeated annotations") {
    checkMerge(
      """@index("a") @index("mine") class P""",
      """@index("a") @index("b") class P""",
      """@index("b") @index("a") @index("mine") class P"""
    )
    checkMerge(
      """@index("a") class P""",
      """@index("a") @index("b") class P""",
      """@index("b") @index("a") class P"""
    )
  }

  test("should merge quasiquoted annotations") {
    val name = Lit.String("gen")
    val original = """@table(name = "old", description = "mine") @index("gen") @index(1) class P""".parse[Source].get
    val generated = source"@table(name = $name) @index($name) @index(1) class P"
    val expected = """@table(name = "gen", description = "mine") @index("gen") @index(1) class P""".parse[Source].get
    assertEqStructure(merger.merge(original, generated), expected)
  }

  test("should add parent types when there are none") {
    checkMerge(
      "class P(a: Int)",
      "class P(a: Int) extends A(a) with B",
      "class P(a: Int) extends A(a) with B"
    )
    checkMerge(
      "class P[T] { def a = 1 }",
      "class P[T] extends A[T]",
      "class P[T] extends A[T] { def a = 1 }"
    )
    checkMerge(
      "trait T",
      "trait T extends A",
      "trait T extends A"
    )
    checkMerge(
      "object O { def a = 1 }",
      "object O extends A",
      "object O extends A { def a = 1 }"
    )
    checkMerge(
      "class P(a: Int) derives D",
      "class P(a: Int) extends A derives D",
      "class P(a: Int) extends A derives D"
    )
  }

  test("should add parent types together with other header changes") {
    checkMerge(
      "class P(a: Int)",
      "final class P private (a: Int, b: Int)(c: Int) extends A",
      "final class P private (a: Int, b: Int)(c: Int) extends A"
    )
    // the param clause is rewritten as a whole
    checkMerge(
      "class P(a: Int, b: Int)",
      "class P(b: Int, a: Int = 0) extends A",
      "class P(b: Int, a: Int = 0) extends A"
    )
  }

  test("should add missing mixins, keeping the user's parent types") {
    checkMerge(
      "class P extends A with Mine",
      "class P extends A with B",
      "class P extends A with Mine with B"
    )
    checkMerge(
      "class P extends A, Mine",
      "class P extends A, B",
      "class P extends A, Mine, B"
    )
    // Mine could be a user's replacement of the superclass A, and there can be only one
    checkMerge(
      "class P extends Mine",
      "class P extends A with B",
      "class P extends Mine with B"
    )
  }

  test("should not duplicate secondary constructors") {
    checkMerge(
      "class P(a: Int, b: Int) { def this(a: Int) = this(a, 0) }",
      "class P(a: Int, b: Int) { def this(a: Int) = this(a, 1); def this() = this(0, 0) }",
      "class P(a: Int, b: Int) { def this(a: Int) = this(a, 0); def this() = this(0, 0) }"
    )
    checkMerge(
      "class P(a: Int, b: Int) { def this(a: Int) = this(a, 0) }",
      "class P(a: Int, b: Int) { def this(a: Int) = this(a, 1) }",
      "class P(a: Int, b: Int) { def this(a: Int) = this(a, 1) }",
      SourceMerger(mergeDefBodies = false)
    )
  }
}
