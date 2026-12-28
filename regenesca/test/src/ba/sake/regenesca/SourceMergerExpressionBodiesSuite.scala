package ba.sake.regenesca

import scala.meta._
import scala.meta.dialects.Scala34

class SourceMergerExpressionBodiesSuite extends BaseSuite {

  test("should wrap a single expression in a block") {
    checkMerge(
      """object O { def f = foo() }""",
      """object O { def f = { val a = 1; def b = 2; bar() } }""",
      """object O { def f = { val a = 1; def b = 2; foo() } }"""
    )
    checkMerge(
      """object O {
  def f =
    foo()
}""",
      """object O { def f = { val a = 1; bar() } }""",
      """object O { def f = { val a = 1; foo() } }"""
    )
    checkMerge(
      """def f = run(foo())""",
      """def f = run({ val a = 1; bar() })""",
      """def f = run({ val a = 1; foo() })"""
    )
  }

  test("should not wrap when there is nothing to add") {
    checkMerge(
      """def f = foo()""",
      """def f = { bar() }""",
      """def f = foo()"""
    )
  }

  test("should add vals before the first statement when there are no vals") {
    checkMerge(
      """def f = { foo() }""",
      """def f = { val a = 1; var b = 1; bar() }""",
      """def f = { val a = 1; var b = 1; foo() }"""
    )
    checkMerge(
      """def f = { import x.y; foo(); baz() }""",
      """def f = { val a = 1; bar() }""",
      """def f = { import x.y; val a = 1; foo(); baz() }"""
    )
    checkMerge(
      """def f = {
  for { x <- xs } yield x
  foo()
}""",
      """def f = {
  val a = 1
  for { x <- xs } yield x
}""",
      """def f = {
  val a = 1
  for { x <- xs } yield x
  foo()
}"""
    )
  }

  test("should add vals after the existing ones") {
    checkMerge(
      """def f = { val a = 1; foo(a) }""",
      """def f = { val a = 2; val b = 2; bar() }""",
      """def f = { val a = 2; val b = 2; foo(a) }"""
    )
  }

  test("should add definitions to a case with a single expression") {
    checkMerge(
      """def f = run { case A => foo() }""",
      """def f = run { case A => val a = 1; def b = 2; bar() }""",
      """def f = run { case A => val a = 1; def b = 2; foo() }"""
    )
  }

  test("should indent the new block") {
    val original = "object O {\n  def f = foo()\n}"
    val generated = "object O { def f = { val a = 1; bar() } }"
    val expected = "object O {\n  def f = {\n    val a = 1\n    foo()\n  }\n}"
    assertEquals(SourceMerger().merge(original.parse[Source].get, generated.parse[Source].get), expected)
  }

  test("should not add a generated result after the user's one") {
    checkMerge(
      "object O { def f = { val a = 1; mine(a) } }",
      "object O { def f = { val a = 1; for { x <- xs } yield x } }",
      "object O { def f = { val a = 1; mine(a) } }"
    )
    checkMerge(
      "object O { def f = mine() }",
      "object O { def f = { val a = 1; for { x <- xs } yield x } }",
      "object O { def f = { val a = 1; mine() } }"
    )
  }

  test("should add other generated for-comprehensions before the user's result") {
    checkMerge(
      "object O { def f = { mine() } }",
      "object O { def f = { val a = 1; for { x <- xs } log(a); gen() } }",
      "object O { def f = { val a = 1; for { x <- xs } log(a); mine() } }"
    )
    checkMerge(
      "object O { def f = mine() }",
      "object O { def f = { val a = 1; for { x <- xs } log(a); gen() } }",
      "object O { def f = { val a = 1; for { x <- xs } log(a); mine() } }"
    )
  }
}
