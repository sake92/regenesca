package ba.sake.regenesca

import scala.meta._
import scala.meta.dialects.Scala34

class SourceMergerGivensSuite extends BaseSuite {

  val sourceMerger = SourceMerger()

  test("should not reorder given aliases") {
    val original = source"""
      object Model {
        given Configuration = Configuration.default
        given Codec[Model] = ConfiguredCodec.derived
      }
    """
    val result1 = sourceMerger.merge(original, original)
    assertEqStructure(result1, original)
    // and again..
    val result2 = sourceMerger.merge(result1.parse[Source].get, original)
    assertEqStructure(result2, original)
  }

  test("should not reorder given definitions") {
    val original = source"""
      object Model {
        given Configuration with {
          def bla = ""
        }
        given Codec[Model] with { }
      }
    """
    val result1 = sourceMerger.merge(original, original)
    assertEqStructure(result1, original)
    // and again..
    val result2 = sourceMerger.merge(result1.parse[Source].get, original)
    assertEqStructure(result2, original)
  }

  test("should overwrite abstract givens") {
    checkMerge(
      "trait T { given a: Int; given mine: Int }",
      "trait T { given a: Long; given b: Int }",
      "trait T { given a: Long; given mine: Int; given b: Int }"
    )
  }

  test("should not mix up givens of the same type") {
    checkMerge(
      "object O { given [T <: Singleton]: F[T] = one; given auto[T: IsUnion]: F[T] = two }",
      "object O { given auto[T: IsUnion]: F[T] = new2; given [T <: Singleton]: F[T] = new1 }",
      "object O { given [T <: Singleton]: F[T] = new1; given auto[T: IsUnion]: F[T] = new2 }"
    )
    checkMerge(
      "object O { given mine[T <: Singleton]: F[T] = one }",
      "object O { given gen[T: IsUnion]: F[T] = two }",
      "object O { given mine[T <: Singleton]: F[T] = one; given gen[T: IsUnion]: F[T] = two }"
    )
  }

  test("should match named givens by name") {
    checkMerge(
      "object O { given a: Ord[Int] = one; given b: Ord[Int] with { def x = 1 } }",
      "object O { given b: Ord[Int] with { def x = 2 }; given a: Ord[Long] = two }",
      "object O { given a: Ord[Long] = two; given b: Ord[Int] with { def x = 2 } }"
    )
  }

  test("should match renamed givens by type") {
    checkMerge(
      "object O { given mine: Ord[Int] = one; given Ord[Long] = one }",
      "object O { given Ord[Int] = two; given gen: Ord[Long] = two }",
      "object O { given Ord[Int] = two; given gen: Ord[Long] = two }"
    )
  }

  test("should match a given alias with a given definition") {
    checkMerge(
      "object O { given Ord[Int] = one; given [T](using o: Ord[T]): Ord[List[T]] with { def x = 1 } }",
      "object O { given Ord[Int] with { def x = 2 }; given [T](using Ord[T]): Ord[List[T]] = two }",
      "object O { given Ord[Int] with { def x = 2 }; given [T](using Ord[T]): Ord[List[T]] = two }"
    )
  }
}
