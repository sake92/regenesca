package ba.sake.regenesca

import scala.meta._
import scala.meta.dialects.Scala34

class SourceMergerAnnotationsSuite extends BaseSuite {

  test("should merge annotations of class params") {
    checkMerge(
      "class P(@c(n = 1, d = 2) a: Int, @mine b: Int)",
      "class P(@c(n = 3) a: Long, b: Int)",
      "class P(@c(n = 3, d = 2) a: Long, @mine b: Int)"
    )
    checkMerge(
      "class P(@c(n = 1, d = 2) a: Int = 0, b: Int = 0)",
      "class P(b: Int, @c(n = 3) a: Int = 0)",
      "class P(b: Int, @c(n = 3, d = 2) a: Int = 0)"
    )
  }

  test("should merge annotations of vals and vars") {
    checkMerge(
      "object O { @c(n = 1, d = 2) val a = 1; @mine var b = 1 }",
      "object O { @c(n = 3) val a = 2; var b = 2 }",
      "object O { @c(n = 3, d = 2) val a = 2; @mine var b = 2 }"
    )
  }

  test("should merge annotations of defs") {
    checkMerge(
      "object O { @c(n = 1, d = 2) def a(@mine x: Int) = 1 }",
      "object O { @gen @c(n = 3) def a(@gen x: Int) = 2 }",
      "object O { @gen @c(n = 3, d = 2) def a(@gen @mine x: Int) = 1 }"
    )
    checkMerge(
      """object O { def a(@c("a b") x: Int) = 1 }""",
      """object O { def a(@c("ab") x: Int) = 1 }""",
      """object O { def a(@c("ab") x: Int) = 1 }"""
    )
    checkMerge(
      "object O { private def a(implicit @mine x: Int) = 1 }",
      "object O { @gen private def a(implicit @gen x: Int) = 1 }",
      "object O { @gen private def a(implicit @gen @mine x: Int) = 1 }"
    )
    checkMerge(
      "object O { @mine def a(@mine x: Int) = 1 }",
      "object O { def a(x: Int)(y: Int) = 2 }",
      "object O { @mine def a(@mine x: Int)(y: Int) = 1 }"
    )
  }

  test("should merge annotations of secondary constructors") {
    checkMerge(
      "class P(a: Int, b: Int) { @c(n = 1, d = 2) def this(@mine a: Int) = this(a, 0) }",
      "class P(a: Int, b: Int) { @c(n = 3) def this(@gen a: Int) = this(a, 1) }",
      "class P(a: Int, b: Int) { @c(n = 3, d = 2) def this(@gen @mine a: Int) = this(a, 0) }"
    )
  }

  test("should merge annotations of types and type params") {
    checkMerge(
      "object O { @c(n = 1, d = 2) type A[@mine T] = Int }",
      "object O { @c(n = 3) type A[T] = Long }",
      "object O { @c(n = 3, d = 2) type A[@mine T] = Long }"
    )
    checkMerge(
      "class P[@mine +T] { def a[@mine U] = 1 }",
      "class P[@gen +T] { def a[@gen U] = 1 }",
      "class P[@gen @mine +T] { def a[@gen @mine U] = 1 }"
    )
    checkMerge(
      "trait P[T]",
      "trait P[@gen T]",
      "trait P[@gen T]"
    )
  }

  test("should merge annotations of givens") {
    checkMerge(
      "object O { @c(n = 1, d = 2) given a: Int = 1 }",
      "object O { @c(n = 3) given a: Int = 2 }",
      "object O { @c(n = 3, d = 2) given a: Int = 2 }"
    )
    checkMerge(
      "object O { @mine given a: A with { @mine def b = 1 } }",
      "object O { given a: A with { def b = 2 } }",
      "object O { @mine given a: A with { @mine def b = 2 } }"
    )
  }

  test("should merge annotations of enums and their cases") {
    checkMerge(
      "@mine enum E(@mine x: Int) { @c(n = 1, d = 2) case A(@mine y: Int) extends E(1); @mine case B, C; @mine def f = 1 }",
      "enum E(x: Int) { @c(n = 3) case A(y: Int) extends E(2); case B, C; def f = 2 }",
      "@mine enum E(@mine x: Int) { @c(n = 3, d = 2) case A(@mine y: Int) extends E(2); @mine case B, C; @mine def f = 1 }"
    )
  }

  test("should merge annotations of abstract members") {
    checkMerge(
      "trait T { @c(n = 1, d = 2) def a(@mine x: Int): Int; @mine val b: Int; @mine type C }",
      "trait T { @c(n = 3) def a(x: Int): Long; val b: Long; type C <: Int }",
      "trait T { @c(n = 3, d = 2) def a(@mine x: Int): Long; @mine val b: Long; @mine type C <: Int }"
    )
  }

  test("should merge annotations when mergeDefBodies is false") {
    checkMerge(
      "class P(a: Int) { @c(n = 1, d = 2) def b(@mine x: Int) = 1; @mine def this() = this(1) }",
      "class P(a: Int) { @c(n = 3) def b(x: Int) = 2; def this() = this(2) }",
      "class P(a: Int) { @c(n = 3, d = 2) def b(@mine x: Int) = 2; @mine def this() = this(2) }",
      SourceMerger(mergeDefBodies = false)
    )
  }

  test("should match abstract defs like the concrete ones") {
    checkMerge(
      "trait T { def a(x: Int): Int }",
      "trait T { def a(x: Int, y: Int): Int }",
      "trait T { def a(x: Int, y: Int): Int }"
    )
    checkMerge(
      "trait T { def a(x: Int): Int }",
      "trait T { def a(x: Int, y: Int): Int }",
      "trait T { def a(x: Int): Int; def a(x: Int, y: Int): Int }",
      SourceMerger(defMatchStrategy = DefMatchStrategy.BySignature)
    )
    checkMerge(
      "trait T { def a(x: Int): Int; def a(x: Long): Int }",
      "trait T { def a(x: Int): Int }",
      "trait T { def a(x: Int): Int; def a(x: Long): Int }"
    )
  }

  test("should merge annotations of extensions inside overwritten definitions") {
    checkMerge(
      "object O { given a: A with { extension (@mine s: String) @c(n = 1, d = 2) def b = 1 } }",
      "object O { given a: A with { extension (s: String) { @c(n = 3) def b = 2; def d = 2 } } }",
      "object O { given a: A with { extension (@mine s: String) { @c(n = 3, d = 2) def b = 2; def d = 2 } } }"
    )
    checkMerge(
      "object O { given a: A = new A { val x = 1 }; given b: B with { extension (s: String) @mine def b = 1 } }",
      "object O { given b: B with { extension (s: String) def b = 2 } }",
      "object O { given a: A = new A { val x = 1 }; given b: B with { extension (s: String) @mine def b = 2 } }"
    )
  }

  test("should merge annotations of abstract givens") {
    checkMerge(
      "trait T { @c(n = 1, d = 2) given a: Int }",
      "trait T { @c(n = 3) given a: Long }",
      "trait T { @c(n = 3, d = 2) given a: Long }"
    )
  }

  test("should not duplicate context bounds of given type params") {
    checkMerge(
      """object O { given [T: JsonRW]: JsonRW[Page[T]] = old }""",
      """object O { given [T: JsonRW]: JsonRW[Page[T]] = JsonRW.derived }""",
      """object O { given [T: JsonRW]: JsonRW[Page[T]] = JsonRW.derived }"""
    )
    checkMerge(
      """object O { inline given a[@mine T >: L <: H: Ord]: X[T] = old }""",
      """object O { inline given a[T >: L <: H: Ord]: X[T] = x }""",
      """object O { inline given a[@mine T >: L <: H: Ord]: X[T] = x }"""
    )
  }
}
