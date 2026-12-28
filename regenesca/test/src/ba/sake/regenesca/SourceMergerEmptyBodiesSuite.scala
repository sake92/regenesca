package ba.sake.regenesca

import scala.meta._
import scala.meta.dialects.Scala34

class SourceMergerEmptyBodiesSuite extends BaseSuite {

  test("should add definitions to an empty def body") {
    checkMerge(
      """def f = {}""",
      """def f = { val a = 1; def b = 2; b }""",
      """def f = { val a = 1; def b = 2 }"""
    )
    checkMerge(
      """object O {
  def f = {
    // TODO
  }
}""",
      """object O { def f = { val a = 1 } }""",
      """object O { def f = { val a = 1 } }"""
    )
  }

  test("should add definitions before a for-comprehension") {
    checkMerge(
      """def f = { for { x <- xs } yield x }""",
      """def f = { val a = 1; def b = 2; for { x <- xs } yield x }""",
      """def f = { val a = 1; def b = 2; for { x <- xs } yield x }"""
    )
    checkMerge(
      """def f = {
  // regenesca: keep
  for { x <- xs } yield x
}""",
      """def f = { val a = 1; for { y <- ys } yield y }""",
      """def f = { val a = 1; for { x <- xs } yield x }"""
    )
  }

  test("should add the generated body to an empty case") {
    checkMerge(
      """def f = run {
  case A =>
  case B => mine
}""",
      """def f = run {
  case A => val a = 1; a
  case B => gen
}""",
      """def f = run {
  case A => val a = 1; a
  case B => mine
}"""
    )
  }

  test("should keep the layout of an empty def body") {
    val original = "object O {\n  def f = {}\n  def g = {\n    // TODO\n  }\n}"
    val generated = "object O { def f = { val a = 1 }; def g = { val a = 1 } }"
    val expected = "object O {\n  def f = {\n    val a = 1\n  }\n  def g = {\n    // TODO\n    val a = 1\n  }\n}"
    assertEquals(SourceMerger().merge(original.parse[Source].get, generated.parse[Source].get), expected)
  }
}
