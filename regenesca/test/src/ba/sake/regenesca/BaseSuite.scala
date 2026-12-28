package ba.sake.regenesca

import scala.meta._
//import scala.meta.contrib._

trait BaseSuite extends munit.FunSuite {

  def assertEqStructure(obtained: String, expected: Source, debug: Boolean = false)(implicit d: Dialect): Unit = {
    if (debug) {
      println("*" * 50)
      println(obtained)
    }
    val obtainedSource = obtained.parse[Source].get
    assertEquals(obtainedSource.structure, expected.structure, obtained)
  }

  /** Also checks that merging once more changes nothing. */
  protected def checkMerge(
      original: String,
      generated: String,
      expected: String,
      merger: SourceMerger
  )(implicit d: Dialect, loc: munit.Location): Unit = {
    val generatedSource = generated.parse[Source].get
    val expectedSource = expected.parse[Source].get
    val merged = merger.merge(original.parse[Source].get, generatedSource)
    assertEqStructure(merged, expectedSource)
    assertEqStructure(merger.merge(merged.parse[Source].get, generatedSource), expectedSource)
  }

  protected def checkMerge(original: String, generated: String, expected: String)(implicit
      d: Dialect,
      loc: munit.Location
  ): Unit =
    checkMerge(original, generated, expected, SourceMerger())
}
