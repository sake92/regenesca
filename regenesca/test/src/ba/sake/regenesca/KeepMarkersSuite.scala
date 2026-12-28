package ba.sake.regenesca

import scala.meta._
import scala.meta.dialects.Scala34

class KeepMarkersSuite extends BaseSuite {

  private def checkFails(original: String, generated: String, message: String)(implicit loc: munit.Location): Unit = {
    val e = intercept[IllegalArgumentException] {
      SourceMerger().merge(original.parse[Source].get, generated.parse[Source].get)
    }
    assert(e.getMessage.contains(message), e.getMessage)
  }

  test("should keep marked members and still merge the others") {
    checkMerge(
      """object O {
  // regenesca: keep
  val a = 1
  val b = 1
}""",
      """object O { val a = 2; val b = 2; val c = 2 }""",
      """object O { val a = 1; val b = 2; val c = 2 }"""
    )
    checkMerge(
      """object O {
  // regenesca: keep
  def a(x: Int): Int = 1
  def b = 1
}""",
      """object O { @gen def a(x: Int, y: Int): Long = 2; def b = 2 }""",
      """object O { def a(x: Int): Int = 1; def b = 2 }""",
      SourceMerger(mergeDefBodies = false)
    )
    checkMerge(
      """trait T {
  // regenesca: keep
  def a: Int
  // regenesca: keep
  type C = Int
}""",
      """trait T { def a: Long; type C = Long }""",
      """trait T { def a: Int; type C = Int }"""
    )
  }

  test("should keep whole marked definitions") {
    checkMerge(
      """// regenesca: keep
class P(a: Int) { val b = 1 }
class Q(a: Int)""",
      """final class P(a: Int, c: Int) extends A { val b = 2; val d = 2 }; class Q(a: Int, b: Int)""",
      """class P(a: Int) { val b = 1 }; class Q(a: Int, b: Int)"""
    )
    checkMerge(
      """// regenesca: keep
enum E { case A }""",
      """enum E { case A, B }""",
      """enum E { case A }"""
    )
    checkMerge(
      """/* regenesca: keep */
object O""",
      """object O { val a = 1 }""",
      """object O"""
    )
    checkMerge(
      """// regenesca: keep
extension (s: String) def a = 1""",
      """extension (s: String) { def a = 2; def b = 2 }""",
      """extension (s: String) def a = 1"""
    )
  }

  test("should keep the whole file when the package is marked") {
    checkMerge(
      """// regenesca: keep
package p
import a.b
class P(a: Int)""",
      """package p; import c.d; class P(a: Int, b: Int); class Q""",
      """package p; import a.b; class P(a: Int)"""
    )
  }

  test("should keep marked code below other comments and annotations") {
    checkMerge(
      """object O {
  // regenesca: keep
  /** Doc */
  @mine
  val a = 1
}""",
      """object O { @gen val a = 2 }""",
      """object O { @mine val a = 1 }"""
    )
    checkMerge(
      """object O {
  /** Doc
    * regenesca: keep
    */
  val a = 1
}""",
      """object O { val a = 2 }""",
      """object O { val a = 1 }"""
    )
  }

  test("should keep marked cases and local definitions") {
    checkMerge(
      """object O { val r = 1; def f = run {
  // regenesca: keep
  case A => val x = 1; x
  case B => val x = 1; x
} }""",
      """object O { def f = run { case A => val x = 2; x
 case B => val x = 2; x } }""",
      """object O { val r = 1; def f = run { case A => val x = 1; x
 case B => val x = 2; x } }"""
    )
    checkMerge(
      """object O { def f = {
  // regenesca: keep
  val x = 1
  x
} }""",
      """object O { def f = { def g = 2; val x = 2; val y = 2; x } }""",
      """object O { def f = { def g = 2; val x = 1; val y = 2; x } }"""
    )
  }

  test("should add a changed signature next to the kept def with BySignature") {
    checkMerge(
      """object O {
  // regenesca: keep
  def a(x: Int) = 1
}""",
      """object O { def a(x: Int, y: Int) = 2 }""",
      """object O { def a(x: Int) = 1; def a(x: Int, y: Int) = 2 }""",
      SourceMerger(defMatchStrategy = DefMatchStrategy.BySignature)
    )
  }

  test("should keep the exact text, also of for-comprehensions") {
    val kept = "// regenesca: keep\n  def a = for { x <- xs; y <- ys   } yield x"
    val original = s"object O {\n  $kept\n  val b = 1\n}"
    val generated = "object O { def a = for { z <- zs } yield z; val b = 2 }"
    val expected = s"object O {\n  $kept\n  val b = 2\n}"
    assertEquals(SourceMerger().merge(original.parse[Source].get, generated.parse[Source].get), expected)
  }

  test("should fail when a directive is not valid") {
    checkFails(
      """object O {
  // regenesca: kep
  val a = 1
}""",
      """object O { val a = 2 }""",
      "unknown directive 'kep' at line 2"
    )
    checkFails(
      """object O {
  val a = 1 // regenesca: keep
  val b = 1
}""",
      """object O { val a = 2 }""",
      "at line 2 must be on its own line"
    )
    checkFails(
      """class P(
  // regenesca: keep
  a: Int
)""",
      """class P(a: Long)""",
      "at line 2 must be above a definition"
    )
    checkFails(
      """object O
// regenesca: keep""",
      """object O""",
      "at line 2 must be above a definition"
    )
  }

  test("should fail when the code around the kept one is overwritten") {
    checkFails(
      """given A with {
  // regenesca: keep
  def a = 1
}""",
      """given A with { def a = 2 }""",
      "Mark that definition instead"
    )
  }

  test("should allow a kept enum case while the enum is not changed") {
    checkMerge(
      """enum E {
  // regenesca: keep
  case A
}""",
      """enum E { case A }""",
      """enum E { case A }"""
    )
  }
}
