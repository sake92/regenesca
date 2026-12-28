package ba.sake.regenesca

import scala.meta._
import scala.meta.dialects.Scala34

class SourceMergerDefMatchSuite extends BaseSuite {

  private val original = source"object P { def apply(a: Int): P = new P(a) }"
  private val generated = source"object P { def apply(a: Int, b: Int): P = new P(a, b) }"

  test("BySignatureOrName should update a changed signature in place") {
    val expected = source"object P { def apply(a: Int, b: Int): P = new P(a) }"
    assertEqStructure(SourceMerger().merge(original, generated), expected)
  }

  test("BySignature should add a def with a changed signature as an overload") {
    val expected = source"""
      object P {
        def apply(a: Int): P = new P(a)
        def apply(a: Int, b: Int): P = new P(a, b)
      }
    """
    Seq(true, false).foreach { mergeDefBodies =>
      val merger = SourceMerger(mergeDefBodies = mergeDefBodies, defMatchStrategy = DefMatchStrategy.BySignature)
      val merged = merger.merge(original, generated)
      assertEqStructure(merged, expected)
      assertEqStructure(merger.merge(merged.parse[Source].get, generated), expected)
    }
  }

  test("BySignature should still merge a def with the same signature") {
    val merger = SourceMerger(mergeDefBodies = false, defMatchStrategy = DefMatchStrategy.BySignature)
    val generated = source"object P { def apply(a: Int): P = new P(a + 1) }"
    assertEqStructure(merger.merge(original, generated), generated)
  }
}
