package ba.sake.regenesca

import org.scalacheck.{Gen, Prop}
import scala.meta._
import scala.meta.dialects.Scala34

/** Merges a def with random bodies: the user's code calls `mine`, the generated one calls `gen`. */
class DefBodiesProps extends munit.ScalaCheckSuite {

  /** @param result
    *   last expression, or None in a block that ends with a definition or is empty
    */
  private case class Body(locals: List[String], result: Option[String], layout: String) {
    def render: String = {
      val stats = locals ++ result
      layout match {
        case "expression" => " " + result.get
        case "one line"   => stats.mkString(" { ", "; ", " }")
        case "braces"     => stats.map(indent(_, 4)).mkString(" {\n", "\n", "\n  }")
        case "indented"   => stats.map(indent(_, 4)).mkString("\n", "\n", "")
      }
    }
  }

  private def indent(text: String, spaces: Int): String =
    text.linesIterator.map(" " * spaces + _).mkString("\n")

  private def results(name: String): List[String] = List(
    s"$name()",
    s"$name(1)(2)",
    s"$name { x => x }",
    s"$name.map(x => $name(x))",
    s"for (x <- xs) yield $name(x)",
    s"for {\n  x <- xs\n  y <- ys\n} yield {\n  $name(x)\n}",
    s"$name {\n  case A => $name(1)\n  case B => $name(2)\n}",
    s"x match {\n  case A => $name(1)\n}",
    s"if (x) $name(1) else $name(2)",
    s"$name",
    s"$name + 1"
  )

  private def genBody(name: String, locals: List[String]): Gen[Body] = for {
    someLocals <- Gen.someOf(locals).map(some => locals.filter(some.contains))
    result <- Gen.frequency(6 -> Gen.oneOf(results(name)).map(Some(_)), 1 -> Gen.const(None))
    canBeIndented = someLocals.nonEmpty || result.nonEmpty
    canBeExpression = someLocals.isEmpty && result.nonEmpty
    layout <- Gen.oneOf(
      List("braces", "one line") ++ Option.when(canBeIndented)("indented") ++ Option.when(canBeExpression)("expression")
    )
  } yield Body(someLocals, result, layout)

  private val genBodies: Gen[(Body, Body)] = for {
    user <- genBody("mine", List("import u.v", "val shared = mine(0)", "val mineVal = 1", "def mineDef(x: Int) = mine(x)"))
    generated <- genBody("gen", List("import x.y", "val shared = gen(0)", "val genVal = shared", "def genDef(x: Int) = gen(x)", "for (x <- xs) gen(x)"))
  } yield (user, generated)

  private def file(body: Body): String = s"object O {\n  def f(x: Int) =${body.render}\n\n  def last = 1\n}\n"

  private def merge(original: String, generated: String): String =
    SourceMerger().merge(original.parse[Source].get, generated.parse[Source].get)

  private def members(text: String): List[Stat] =
    text.parse[Source].get.collect { case o: Defn.Object if o.name.value == "O" => o.templ.body.stats }.flatten

  private def bodyOf(text: String): Term =
    members(text).collectFirst { case d: Defn.Def if d.name.value == "f" => d.body }.get

  private def count(tree: Tree, name: String): Int = tree.collect { case n: Term.Name if n.value == name => n }.size

  private def statsOf(body: Term): List[Stat] = body match {
    case block: Term.Block => block.stats
    case other             => List(other)
  }

  private def check(property: (Body, Body, String, String) => Unit): Prop =
    Prop.forAllNoShrink(genBodies) { case (user, generated) =>
      val merged = merge(file(user), file(generated))
      property(user, generated, merged, s"--- user\n${file(user)}\n--- generated\n${file(generated)}\n--- merged\n$merged")
    }

  property("a second run changes nothing") {
    check { (_, generated, merged, clue) =>
      assertEquals(merge(merged, file(generated)), merged, clue)
    }
  }

  property("merging a body with itself changes nothing") {
    check { (user, _, _, _) =>
      assertEquals(merge(file(user), file(user)), file(user))
    }
  }

  property("definitions stay inside of their method") {
    check { (_, _, merged, clue) =>
      assertEquals(members(merged).collect { case d: Defn.Def => d.name.value }, List("f", "last"), clue)
      assertEquals(members(merged).size, 2, clue)
    }
  }

  property("the user's code stays, and the result is still the last") {
    check { (user, generated, merged, clue) =>
      val before = bodyOf(file(user))
      val after = bodyOf(merged)
      // a generated val overwrites the user's one
      val overwritten = if (Seq(user, generated).forall(_.locals.exists(_.startsWith("val shared")))) 1 else 0
      assertEquals(count(after, "mine"), count(before, "mine") - overwritten, clue)
      user.locals.filter(_.contains("mine")).filterNot(_.startsWith("val shared")).foreach { local =>
        assert(statsOf(after).exists(_.structure == local.parse[Stat].get.structure), clue)
      }
      if (user.result.nonEmpty) assert(count(statsOf(after).last, "mine") > 0, clue)
    }
  }

  property("generated definitions are added once") {
    check { (user, generated, merged, clue) =>
      // other expressions are the user's replacement of the whole body
      val userBody = bodyOf(file(user))
      val isMerged = userBody.is[Term.Block] || userBody.is[Term.Apply]
      if (isMerged && bodyOf(file(generated)).is[Term.Block]) {
        val stats = statsOf(bodyOf(merged))
        generated.locals.foreach { local =>
          // a `for` can be merged with the user's one
          if (!local.startsWith("for"))
            assertEquals(stats.count(_.structure == local.parse[Stat].get.structure), 1, s"$local\n$clue")
        }
      }
    }
  }

  property("cases end up in the generated order, with the user's bodies") {
    val patterns = List("A", "B(x) if x > 1", "B(x) if x > 0", "B(x)", "C | D", "e: E", "_")
    def render(cases: List[String], name: String): String =
      cases.map(c => s"    case $c => $name(1)").mkString("object O {\n  def f = route {\n", "\n", "\n  }\n}\n")
    val gen = for {
      generated <- Gen.atLeastOne(patterns).map(some => patterns.filter(some.contains))
      user <- Gen.atLeastOne(generated).map(some => generated.filter(some.contains))
    } yield (user, generated)
    Prop.forAllNoShrink(gen) { case (user, generated) =>
      val generatedText = render(generated, "gen")
      val merged = merge(render(user, "mine"), generatedText)
      val clue = s"${render(user, "mine")}\n$generatedText\n$merged"
      val cases = merged.parse[Source].get.collect { case c: Case => c }
      // a guard can be added by the user, so a pattern can be matched with one that has another guard
      assertEquals(cases.map(_.pat.syntax), generated.map(_.takeWhile(_ != 'i').trim), clue)
      assertEquals(cases.count(count(_, "mine") > 0), user.size, clue)
      assertEquals(merge(merged, generatedText), merged, clue)
    }
  }
}
