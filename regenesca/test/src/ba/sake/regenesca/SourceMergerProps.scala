package ba.sake.regenesca

import org.scalacheck.{Gen, Prop}
import scala.meta._
import scala.meta.dialects.Scala34

/** Merges random subsets of real looking members. The members are fixed snippets: random trees would mostly test
  * Scalameta's printer.
  */
class SourceMergerProps extends munit.ScalaCheckSuite {

  private val Q = "\"\"\""

  private val members: List[String] = List(
    "val a = 1 // one",
    "val b = a",
    s"val sql = ${Q}SELECT 1\nFROM t$Q",
    s"def text(x: Int) = s${Q}a\n$${x}\n  b\n$Q",
    "var (c, d) = (1, 2)",
    "/** doc */\ndef f(x: Int): Int = x",
    "def f(x: String): Int = 1",
    "def loop = for (x <- xs; y <- ys(x)) yield y",
    "def steps = for { _ <- a(1); _ <- a(1) } yield ()",
    "def abstractDef: Int",
    "type T[A] = List[A]",
    "given Ord[Int] = intOrd",
    "given [T: Ord]: Ord[List[T]] = listOrd",
    "given auto[T <: Singleton]: Ord[List[T]] = autoOrd",
    "given named: Show[Int] with { def show = 1 }",
    "extension (s: String) def shout = s.toUpperCase",
    "enum Color { case Red, Green }",
    "@ann(name = \"x\") case class P(a: Int, b: Int = 1) derives J { def m = a }",
    "object P { val empty = P(0) }",
    "export a.b"
  )
  private val imports = List("import x.y", "import x.{z, given}", "import u.v.*", "import x.{w as q}")

  private case class Example(imports: List[String], members: List[String], container: String) {
    def all: String = render(imports, members)
    def render(someImports: List[String], someMembers: List[String]): String = {
      val stats = (someImports ++ someMembers).mkString("\n\n")
      if (container.isEmpty) s"package p.q\n\n$stats\n"
      else s"package p.q\n\n$container {\n$stats\n}\n"
    }
  }

  private def subset(all: List[String]): Gen[List[String]] =
    Gen.someOf(all).map(some => all.filter(some.contains))

  /** An example, and some of its imports and members */
  private val gen: Gen[(Example, String)] = for {
    someImports <- subset(imports)
    someMembers <- Gen.atLeastOne(members)
    container <- Gen.oneOf("", "trait O", "class O(z: Int) extends B")
    example = Example(someImports, someMembers.toList, container)
    lessImports <- subset(example.imports)
    lessMembers <- subset(example.members)
  } yield (example, example.render(lessImports, lessMembers))

  private def merge(original: String, generated: String): String =
    SourceMerger().merge(original.parse[Source].get, generated.parse[Source].get)

  /** Definitions, without the containers, and how many times each one is there */
  private def definitions(text: String): Map[String, Int] =
    text
      .parse[Source]
      .get
      .collect {
        case s: Stat if !s.is[Pkg] && !s.is[Import] && s.parent.exists(p => p.is[Template.Body] || p.is[Pkg.Body]) => s
      }
      .filter {
        case t: Defn.Trait => t.name.value != "O"
        case c: Defn.Class => c.name.value != "O"
        case _             => true
      }
      .groupBy(_.structure)
      .map { case (structure, stats) => structure -> stats.size }

  property("merging a file with itself changes nothing") {
    Prop.forAllNoShrink(gen) { case (example, _) =>
      assertEquals(merge(example.all, example.all), example.all)
    }
  }

  property("the user's extra members stay, and nothing is changed") {
    Prop.forAllNoShrink(gen) { case (example, less) =>
      assertEquals(merge(example.all, less), example.all)
    }
  }

  property("missing members are added once and unchanged, and a second run changes nothing") {
    Prop.forAllNoShrink(gen) { case (example, less) =>
      val merged = merge(less, example.all)
      assertEquals(definitions(merged), definitions(example.all), merged)
      assertEquals(merge(merged, example.all), merged, "second run")
    }
  }

  /** Renders enum cases, with some of the plain ones in the same `case` */
  private def genEnum(cases: List[String]): Gen[String] =
    Gen.listOfN(cases.size, Gen.oneOf(true, false)).map { joins =>
      val lines = cases.zip(joins).foldLeft(List.empty[String]) {
        case (last :: rest, (name, true)) if !last.contains("(") && !name.contains("(") => s"$last, $name" :: rest
        case (lines, (name, _))                                                           => s"case $name" :: lines
      }
      lines.reverse.mkString("enum E {\n  ", "\n  ", "\n  def mine = 1\n}")
    }

  property("enum cases end up in the generated order, and a second run changes nothing") {
    val names = List("A", "B", "C", "D", "F", "G")
    def withParams(all: List[String]): Gen[List[String]] =
      Gen.listOfN(all.size, Gen.oneOf(true, false, false)).map(all.zip(_).map { case (n, p) => if (p) s"$n(x: Int)" else n })
    val genEnums = for {
      generated <- withParams(names).flatMap(genEnum)
      some <- Gen.atLeastOne(names).map(some => names.filter(some.contains))
      original <- withParams(some).flatMap(genEnum)
    } yield (original, generated)
    def cases(text: String): List[(String, Boolean)] = text.parse[Source].get.collect {
      case c: Defn.EnumCase         => List(c.name.value -> c.ctor.paramClauses.nonEmpty)
      case c: Defn.RepeatedEnumCase => c.cases.map(_.value -> false)
    }.flatten
    Prop.forAllNoShrink(genEnums) { case (original, generated) =>
      val merged = merge(original, generated)
      assertEquals(cases(merged), cases(generated), s"$original\n$generated\n$merged")
      assertEquals(merge(merged, generated), merged, "second run")
    }
  }
}
