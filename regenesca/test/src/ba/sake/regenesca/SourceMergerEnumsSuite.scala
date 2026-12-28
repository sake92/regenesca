package ba.sake.regenesca

import scala.meta._
import scala.meta.dialects.Scala34

class SourceMergerEnumsSuite extends BaseSuite {

  test("should add new cases") {
    checkMerge(
      "enum Color { case Red }",
      "enum Color { case Red, Blue }",
      "enum Color { case Red; case Blue }"
    )
    checkMerge(
      "enum Color { case Red; case Blue }",
      "enum Color { case Red, Green, Blue, Black, White }",
      "enum Color { case Red; case Green; case Blue; case Black, White }"
    )
  }

  test("should add new cases in the generated order") {
    checkMerge(
      "enum E { case B, D }",
      "enum E { case A, B, C, D, F }",
      "enum E { case A, B, C, D, F }"
    )
    checkMerge(
      "enum E { case B(x: Int); case D }",
      "enum E { case A(x: Int); case B(x: Int); case C; case D; case F(y: Int) }",
      "enum E { case A(x: Int); case B(x: Int); case C; case D; case F(y: Int) }"
    )
  }

  test("should keep the user's cases and members") {
    checkMerge(
      """enum E {
        |  case A, Mine
        |  case B(x: Int)
        |  def mine = 1
        |  def gen = 1
        |}""".stripMargin,
      """enum E {
        |  case A
        |  case B(x: Long)
        |  case C(y: Int)
        |  def gen: Int = 2
        |  def gen2 = 3
        |}""".stripMargin,
      """enum E {
        |  case A, Mine
        |  case B(x: Long)
        |  case C(y: Int)
        |  def mine = 1
        |  def gen = 1
        |  def gen2 = 3
        |}""".stripMargin
    )
  }

  test("should split repeated cases when one gets params") {
    checkMerge(
      "enum E { case A, B, C }",
      "enum E { case A; case B(x: Int); case C, D }",
      "enum E { case A; case B(x: Int); case C, D }"
    )
    checkMerge(
      "enum E { case A, C }",
      "enum E { case A; case B(x: Int); case C }",
      "enum E { case A; case B(x: Int); case C }"
    )
  }

  test("should replace a case that became plain") {
    checkMerge(
      "enum E { case A(x: Int); case B }",
      "enum E { case A, B }",
      "enum E { case A; case B }"
    )
  }

  test("should merge the header") {
    checkMerge(
      "enum E(mine: Int) derives J { case A extends E(1) }",
      "enum E(val v: String) extends java.lang.Enum[E] derives J, K { case A extends E(\"a\") }",
      "enum E(mine: Int, val v: String) extends java.lang.Enum[E] derives J, K { case A extends E(\"a\") }"
    )
    checkMerge(
      "enum E { case A }",
      "enum E(v: Int) derives J { case A extends E(1) }",
      "enum E(v: Int) derives J { case A extends E(1) }"
    )
  }

  test("should merge annotations of cases") {
    checkMerge(
      "enum E { @json(name = \"a\", mine = 1) case A; @mine case B, C }",
      "enum E { @json(name = \"gen\") case A; case B, C }",
      "enum E { @json(name = \"gen\", mine = 1) case A; @mine case B, C }"
    )
  }

  test("should keep marked cases") {
    checkMerge(
      """enum E {
        |  // regenesca: keep
        |  case A(x: Int)
        |  // regenesca: keep
        |  case B, D
        |}""".stripMargin,
      "enum E { case A(x: Long); case B, C, D, F }",
      """enum E {
        |  // regenesca: keep
        |  case A(x: Int)
        |  case C
        |  // regenesca: keep
        |  case B, D
        |  case F
        |}""".stripMargin
    )
  }

  test("should keep comments and formatting") {
    val original =
      """enum E:
        |  // first
        |  case A // one
        |
        |  /** doc */
        |  case C,
        |    D // two
        |
        |  def mine = 1
        |""".stripMargin
    val generated = "enum E { case A, B, C, D, F; case G(x: Int) }".parse[Source].get
    val expected =
      """enum E:
        |  // first
        |  case A // one
        |
        |  /** doc */
        |  case B, C,
        |    D, F // two
        |  case G(x: Int)
        |
        |  def mine = 1
        |""".stripMargin
    val merged = SourceMerger().merge(original.parse[Source].get, generated)
    assertNoDiff(merged, expected)
    assertNoDiff(SourceMerger().merge(merged.parse[Source].get, generated), expected)
  }
}
