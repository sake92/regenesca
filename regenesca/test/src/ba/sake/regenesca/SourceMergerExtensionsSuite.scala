package ba.sake.regenesca

import scala.meta.dialects.Scala34

class SourceMergerExtensionsSuite extends BaseSuite {

  test("should not duplicate extensions") {
    checkMerge(
      "extension (s: String) def a = 1",
      "extension (s: String) def a = 1",
      "extension (s: String) def a = 1"
    )
    checkMerge(
      "extension [T](s: List[T])(using x: Int) { def a = 1; def b = 2 }",
      "extension [T](s: List[T])(using x: Int) { def a = 1; def b = 2 }",
      "extension [T](s: List[T])(using x: Int) { def a = 1; def b = 2 }"
    )
    checkMerge(
      "extension (s: String) def a = 1",
      "extension (i: Int) def a = 2",
      "extension (s: String) def a = 1; extension (i: Int) def a = 2"
    )
  }

  test("should add new extension methods") {
    checkMerge(
      "extension (s: String) { def a = 1; def mine = 1 }",
      "extension (s: String) { def a = 2; def b = 2 }",
      "extension (s: String) { def a = 1; def mine = 1; def b = 2 }"
    )
    checkMerge(
      "extension (s: String) def a = 1",
      "extension (s: String) { def a = 2; def b = 2 }",
      "extension (s: String) { def a = 1; def b = 2 }"
    )
    checkMerge(
      "extension (s: String) def a = 1",
      "extension (s: String) { def a = 2; def b = 2 }",
      "extension (s: String) { def a = 2; def b = 2 }",
      SourceMerger(mergeDefBodies = false)
    )
    checkMerge(
      """extension (s: String)
  def a = 1""",
      """extension (s: String)
  def a = 2
  def b = 2""",
      """extension (s: String)
  def a = 1
  def b = 2"""
    )
  }

  test("should add an extension method with a changed signature as an overload") {
    checkMerge(
      "extension (s: String) def a(x: Int) = 1",
      "extension (s: String) def a(x: Int, y: Int) = 2",
      "extension (s: String) { def a(x: Int) = 1; def a(x: Int, y: Int) = 2 }",
      SourceMerger(defMatchStrategy = DefMatchStrategy.BySignature)
    )
  }

  test("should keep the user's extension of the same type") {
    checkMerge(
      "extension (x: String) def mine = x",
      "extension (s: String) def a = s",
      "extension (x: String) def mine = x; extension (s: String) def a = s"
    )
  }

  test("should update extension methods split by the user") {
    checkMerge(
      "extension (s: String) def a = 1; extension (s: String) def b = 1",
      "extension (s: String) { def a = 2; def b = 2 }",
      "extension (s: String) def a = 2; extension (s: String) def b = 2",
      SourceMerger(mergeDefBodies = false)
    )
  }

  test("should merge annotations of extensions") {
    checkMerge(
      "extension [@mine T](@c(n = 1, d = 2) s: List[T]) @mine def a = 1",
      "extension [T](@c(n = 3) s: List[T]) @gen def a = 2",
      "extension [@mine T](@c(n = 3, d = 2) s: List[T]) @gen @mine def a = 1"
    )
  }

  test("should merge package objects") {
    checkMerge(
      "package object p { val a = 1; def mine = 1 }",
      "package object p extends A { val a = 2; def b = 2 }",
      "package object p extends A { val a = 2; def mine = 1; def b = 2 }"
    )
    checkMerge(
      "package object p { val a = 1 }",
      "package object q { val a = 2 }",
      "package object p { val a = 1 }; package object q { val a = 2 }"
    )
  }
}
