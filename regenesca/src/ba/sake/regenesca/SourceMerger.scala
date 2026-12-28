package ba.sake.regenesca

import scala.meta._
import scala.meta.contrib._
import scalafix.patch._
import scalafix.internal.patch._

import scala.annotation.tailrec
import scala.meta.Stat.Block

sealed trait ForComprehensionMergeStrategy
object ForComprehensionMergeStrategy {
  case object PreserveUserExpressions extends ForComprehensionMergeStrategy
  case object OverwriteComprehensionFully extends ForComprehensionMergeStrategy
}

/** How an original `def` is paired with a generated one. A generated def without a pair is added. */
sealed trait DefMatchStrategy
object DefMatchStrategy {

  /** By name and param types. If there is no such def, by name only, unless the name is overloaded. This updates a
    * changed signature in place.
    */
  case object BySignatureOrName extends DefMatchStrategy

  /** Only by name and param types. A changed signature is added as an overload and the original def is kept, so its
    * callers stay source and binary compatible.
    */
  case object BySignature extends DefMatchStrategy
}

class SourceMerger(
    mergeDefBodies: Boolean,
    forComprehensionMergeStrategy: ForComprehensionMergeStrategy,
    defMatchStrategy: DefMatchStrategy
)(implicit dialect: Dialect) {

  // binary compatibility with 0.10.x
  def this(mergeDefBodies: Boolean, forComprehensionMergeStrategy: ForComprehensionMergeStrategy)(implicit
      dialect: Dialect
  ) = this(mergeDefBodies, forComprehensionMergeStrategy, DefMatchStrategy.BySignatureOrName)

  private val MaxDiagnosticSyntaxLength = 120

  def merge(originalSource: Source, overwriteSource: Source): String =
    if (originalSource.stats.isEmpty) {
      ForComprehensionPrinter.syntax(overwriteSource)
    } else {
      implicit val keepMarkers: KeepMarkers = KeepMarkers(originalSource)
      val origSourceLastToken = originalSource.tokens.last
      val patches =
        patchStats(origSourceLastToken, false, originalSource.stats, overwriteSource.stats)
      // println(s"GENERATED PATCHES: ${patches.mkString("\n")}")
      val ctx = scalafix.v0.RuleCtx(originalSource)
      val merged = PatchInternals.tokenPatchApply(ctx, None, patches)
      val mergedSource = merged.parse[Source].get
      val mergedKeepMarkers = KeepMarkers(mergedSource)
      keepMarkers.checkPreservedIn(mergedKeepMarkers)
      // the ones that were not changed stay as the user wrote them
      val originalFors = originalSource.collect { case t @ (_: Term.For | _: Term.ForYield) => t.pos.text }.toSet
      ForComprehensionPrinter.syntax(
        mergedSource,
        (start, end) =>
          originalFors.contains(merged.substring(start, end)) || mergedKeepMarkers.containsRange(start, end)
      )
    }

  // TODO rename
  private def patchStats(
      origSourceLastToken: Token,
      hasBody: Boolean,
      originalStats: List[Stat],
      generatedStats: List[Stat],
      insertNewDefinitionsBefore: Option[Token] = None
  )(implicit keepMarkers: KeepMarkers): List[Patch] = {
    // dont consider new expressions at all!
    val overwritingStats = generatedStats.filterNot(_.isInstanceOf[Term])
    var usedOverwritingStats: Set[Stat] = Set.empty
    // map keys are just strings!
    val overwritingPkgsMap = overwritingStats.collect { case p2: Pkg =>
      p2.name.value -> p2
    }.toMap
    val overwritingImports = overwritingStats.collect { case i2: Import =>
      i2
    }
    val overwritingValsMap = overwritingStats.collect { case v2: Defn.Val => patsKey(v2.pats, v2) -> v2 }.toMap
    val overwritingVarsMap = overwritingStats.collect { case v2: Defn.Var => patsKey(v2.pats, v2) -> v2 }.toMap
    val overwritingDefsMap = overwritingStats.collect { case d2: Defn.Def =>
      d2
    }
    val overwritingDefsBySignatureMap = toUniqueMap(overwritingDefsMap, defSignatureKey, "def signatures")
    // a def whose signature changed (e.g. a new param) is still the same def when its name is not overloaded
    val overwritingDefsByUniqueName = overwritingDefsMap.groupBy(_.name.value).collect { case (name, List(d2)) =>
      name -> d2
    }
    val originalDefNameCounts = originalStats.collect { case d1: Defn.Def => d1.name.value }.groupBy(identity).map {
      case (name, names) => name -> names.size
    }
    val overwritingPkgObjectsMap = overwritingStats.collect { case o2: Pkg.Object =>
      o2.name.value -> o2
    }.toMap
    val extensionPairs = pairExtensions(
      originalStats.collect { case e1: Defn.ExtensionGroup => e1 },
      overwritingStats.collect { case e2: Defn.ExtensionGroup => e2 }
    )
    val overwritingDecls = overwritingStats.filter(isDecl)
    val overwritingSecondaryCtorsMap = toUniqueMap(
      overwritingStats.collect { case c2: Ctor.Secondary => c2 },
      (c: Ctor.Secondary) => paramTypesKey(c.paramClauses.toList),
      "secondary constructors"
    )
    val overwritingEnumsMap = overwritingStats.collect { case e2: Defn.Enum =>
      e2.name.value -> e2
    }.toMap
    val overwritingClassesMap = overwritingStats.collect { case c2: Defn.Class =>
      c2.name.value -> c2
    }.toMap
    val overwritingTraitsMap = overwritingStats.collect { case t2: Defn.Trait =>
      t2.name.value -> t2
    }.toMap
    val overwritingObjectsMap = overwritingStats.collect { case o2: Defn.Object =>
      o2.name.value -> o2
    }.toMap
    val overwritingTypesMap = overwritingStats.collect { case t2: Defn.Type =>
      t2.name.value -> t2
    }.toMap
    val givenPairs = pairGivens(originalStats, overwritingStats)

    /* do the merging */
    val patchExisting: Stat => List[Patch] = {
      case p1: Pkg =>
        overwritingPkgsMap.get(p1.name.value) match {
          case Some(p2) =>
            usedOverwritingStats += p2
            if (p1.stats.isEmpty) fillEmptyPkg(p1, p2.stats)
            else patchStats(origSourceLastToken, hasBody, p1.stats, p2.stats)
          case None =>
            List.empty
        }
      case i1: Import =>
        overwritingImports.find(_.isEqual(i1)) match {
          case Some(i2) =>
            usedOverwritingStats += i2
            List.empty
          case None => List.empty
        }
      case e1: Export =>
        usedOverwritingStats ++= overwritingStats.filter(e2 => e2.is[Export] && e2.structure == e1.structure)
        List.empty
      case v1: Defn.Val =>
        overwritingValsMap.get(patsKey(v1.pats, v1)) match {
          case Some(v2) =>
            usedOverwritingStats += v2
            replaceStat(v1, v2)
          case None =>
            List.empty
        }
      case v1: Defn.Var =>
        overwritingVarsMap.get(patsKey(v1.pats, v1)) match {
          case Some(v2) =>
            usedOverwritingStats += v2
            replaceStat(v1, v2)
          case None =>
            List.empty
        }
      case d1: Defn.Def =>
        val matchingDef = overwritingDefsBySignatureMap.get(defSignatureKey(d1)).orElse {
          overwritingDefsByUniqueName
            .get(d1.name.value)
            .filter(_ => defMatchStrategy == DefMatchStrategy.BySignatureOrName)
            .filter(_ => originalDefNameCounts.getOrElse(d1.name.value, 0) == 1)
            .filterNot(usedOverwritingStats.contains)
        }
        matchingDef match {
          case Some(d2) =>
            usedOverwritingStats += d2
            if (mergeDefBodies) {
              signaturePatches(d1, d2) match {
                case Some(patches) =>
                  patchAnnots(d1.mods, d2.mods, d1.tokens.find(_.is[Token.KwDef]).get) ++
                    patches ++ patchTerms(d1.tokens.last, d1.body.tokens.nonEmpty, d1.body, d2.body)
                case None =>
                  // the param clauses can't be paired up, so take the new signature and keep the body
                  replaceStat(d1, d2.copy(body = d1.body))
              }
            } else {
              replaceStat(d1, d2)
            }
          case None =>
            List.empty
        }
      case c1: Ctor.Secondary =>
        overwritingSecondaryCtorsMap.get(paramTypesKey(c1.paramClauses.toList)) match {
          case Some(c2) =>
            usedOverwritingStats += c2
            if (mergeDefBodies)
              patchAnnots(c1.mods, c2.mods, c1.tokens.find(_.is[Token.KwDef]).get) ++
                patchParamAnnots(c1.paramClauses.toList, c2.paramClauses.toList)
            else replaceStat(c1, c2)
          case None =>
            List.empty
        }
      case e1: Defn.Enum =>
        overwritingEnumsMap.get(e1.name.value) match {
          case Some(e2) =>
            usedOverwritingStats += e2
            patchEnum(e1, e2)
          case None =>
            List.empty
        }
      case c1: Defn.Class =>
        overwritingClassesMap.get(c1.name.value) match {
          case Some(c2) =>
            usedOverwritingStats += c2
            val mergedTemplStats =
              patchStats(c1.tokens.last, c1.templ.body.tokens.nonEmpty, c1.templ.stats, c2.templ.stats)
            // new parent types go after the new param clauses, both are added after the same token
            patchMods(c1.mods, c2.mods, c1.tokens.find(_.is[Token.KwClass]).get) ++
              patchTypeParamAnnots(c1.tparamClause, c2.tparamClause) ++
              mergedTemplStats ++ patchCtor(lastToken(c1.name, c1.tparamClause), c1.ctor, c2.ctor) ++
              patchParentTypes(headerEnd(c1.name, c1.tparamClause, c1.ctor), c1.templ, c2.templ)
          case None =>
            List.empty
        }
      case t1: Defn.Trait =>
        overwritingTraitsMap.get(t1.name.value) match {
          case Some(t2) =>
            usedOverwritingStats += t2
            patchMods(t1.mods, t2.mods, t1.tokens.find(_.is[Token.KwTrait]).get) ++
              patchTypeParamAnnots(t1.tparamClause, t2.tparamClause) ++
              patchParentTypes(lastToken(t1.name, t1.tparamClause), t1.templ, t2.templ) ++
              patchStats(t1.tokens.last, t1.templ.body.tokens.nonEmpty, t1.templ.stats, t2.templ.stats)
          case None =>
            List.empty
        }
      case o1: Defn.Object =>
        overwritingObjectsMap.get(o1.name.value) match {
          case Some(o2) =>
            usedOverwritingStats += o2
            patchMods(o1.mods, o2.mods, o1.tokens.find(_.is[Token.KwObject]).get) ++
              patchParentTypes(lastToken(o1.name), o1.templ, o2.templ) ++
              patchStats(o1.tokens.last, o1.templ.body.tokens.nonEmpty, o1.templ.stats, o2.templ.stats)
          case None =>
            List.empty
        }
      case o1: Pkg.Object =>
        overwritingPkgObjectsMap.get(o1.name.value) match {
          case Some(o2) =>
            usedOverwritingStats += o2
            patchMods(o1.mods, o2.mods, o1.tokens.find(_.is[Token.KwPackage]).get) ++
              patchParentTypes(lastToken(o1.name), o1.templ, o2.templ) ++
              patchStats(o1.tokens.last, o1.templ.body.tokens.nonEmpty, o1.templ.stats, o2.templ.stats)
          case None =>
            List.empty
        }
      case e1: Defn.ExtensionGroup =>
        val pairs = extensionPairs.filter(_.original eq e1)
        usedOverwritingStats ++= pairs.map(_.generated)
        pairs.headOption.toList.flatMap { pair =>
          patchExtension(e1, pair.generated, pairs.flatMap(_.generatedStats))
        }
      case t1: Defn.Type =>
        overwritingTypesMap.get(t1.name.value) match {
          case Some(t2) =>
            usedOverwritingStats += t2
            replaceStat(t1, t2)
          case None =>
            List.empty
        }
      case g1 @ (_: Defn.Given | _: Defn.GivenAlias) =>
        givenPairs.get(g1).toList.flatMap { g2 =>
          usedOverwritingStats += g2
          replaceStat(g1, g2)
        }
      case d1 if isDecl(d1) =>
        def abstractDefName(stat: Stat): Option[String] = Some(stat).collect { case d: Decl.Def => d.name.value }
        def withSameName(stats: List[Stat]): List[Stat] =
          stats.filter(d => abstractDefName(d).isDefined && abstractDefName(d) == abstractDefName(d1))
        val matchingDecl = overwritingDecls.find(d2 => statKey(d2).isDefined && statKey(d2) == statKey(d1)).orElse {
          withSameName(overwritingDecls) match {
            case List(d2)
                if defMatchStrategy == DefMatchStrategy.BySignatureOrName &&
                  withSameName(originalStats).size == 1 && !usedOverwritingStats.contains(d2) =>
              Some(d2)
            case _ => None
          }
        }
        matchingDecl.toList.flatMap { d2 =>
          usedOverwritingStats += d2
          replaceStat(d1, d2)
        }
      // leave other statements intact
      case _ =>
        List.empty
    }

    // in a block without vals the new ones go before its first statement, together with the other definitions
    val addValsAfterExisting = originalStats.nonEmpty &&
      (insertNewDefinitionsBefore.isEmpty || originalStats.exists(s => s.is[Defn.Val] || s.is[Defn.Var]))
    var originalsByGenerated: Map[Stat, Stat] = Map.empty
    val patches = originalStats.flatMap { stat =>
      val usedBefore = usedOverwritingStats
      val statPatches = patchExisting(stat)
      if (usedOverwritingStats.size > usedBefore.size)
        originalsByGenerated ++= usedOverwritingStats.diff(usedBefore).map(_ -> stat)
      // still marks the generated stat as used, so that it is not added
      if (keepMarkers.isKept(stat)) List.empty else statPatches
    }.toBuffer

    /* insert new stats at appropriate position */
    val newStats = overwritingStats.filterNot(usedOverwritingStats)
    locally {
      val newImports = newStats.collect { case i2: Import => i2 }
      // otherwise they are added with the other new stats
      if (originalStats.nonEmpty) {
        usedOverwritingStats ++= newImports
        patches ++= addImports(originalStats, newImports.flatMap(_.importers))
      }
    }
    // a new val goes before the vals that are after it in the generated code, because they can use it
    locally {
      def isValOrVar(stat: Stat): Boolean = stat.is[Defn.Val] || stat.is[Defn.Var]
      val generatedVals = overwritingStats.filter(isValOrVar)
      generatedVals.filterNot(usedOverwritingStats).foreach { v =>
        nextInOrder(generatedVals, v)(originalsByGenerated.get).foreach { next =>
          usedOverwritingStats += v
          patches += addBefore(next, v)
        }
      }
    }
    locally {
      val newVals = newStats.collect { case v2: Defn.Val if !usedOverwritingStats(v2) => v2 }
      if (newVals.nonEmpty && addValsAfterExisting) {
        usedOverwritingStats ++= newVals
        val lastValVar =
          originalStats
            .findLast(s => s.isInstanceOf[Defn.Val] || s.isInstanceOf[Defn.Var])
            .getOrElse(originalStats.last)
        // try to keep existing indentation...
        patches ++= newVals.map { v =>
          val indentedVal = indent(v, lastValVar.pos.startColumn)
          Patch.addRight(endOfLine(lastValVar), "\n" + indentedVal)
        }
      }
    }
    locally {
      val newVars = newStats.collect { case v2: Defn.Var if !usedOverwritingStats(v2) => v2 }
      if (newVars.nonEmpty && addValsAfterExisting) {
        usedOverwritingStats ++= newVars
        val lastValVar =
          originalStats
            .findLast(s => s.isInstanceOf[Defn.Val] || s.isInstanceOf[Defn.Var])
            .getOrElse(originalStats.last)
        patches ++= newVars.map { v =>
          val indentedVar = indent(v, lastValVar.pos.startColumn)
          Patch.addRight(endOfLine(lastValVar), "\n" + indentedVar)
        }
      }
    }
    locally {
      val otherStats = overwritingStats.filterNot(usedOverwritingStats)
      if (otherStats.nonEmpty) {
        val newPatches = if (insertNewDefinitionsBefore.isEmpty) {
          val afterStat = originalStats.lastOption
          afterStat match {
            case Some(after) =>
              // println(s"INSERTING after $afterStat OTHER STATS: ${otherStats}")
              otherStats.map { s =>
                val indentedStat = indent(s, after.pos.startColumn)
                Patch.addRight(endOfLine(after), "\n" + indentedStat)
              }
            case None =>
              if (hasBody) {
                otherStats.map { s =>
                  Patch.addLeft(origSourceLastToken, "\n" + s.syntax)
                }
              } else {
                val newBlock = Block(otherStats)
                Seq(Patch.addRight(origSourceLastToken, newBlock.syntax))
              }
          }
        } else {
          // in a block
          insertNewDefinitionsBefore.toList.flatMap { before =>
            val spaces = " " * before.pos.startColumn
            otherStats.map(s => Patch.addLeft(before, s"${indent(s, spaces.length).drop(spaces.length)}\n" + spaces))
          }
        }
        patches ++= newPatches
      }
    }
    patches.toList
  }

  /** @param generatedStats
    *   members of the generated extension that belong to the original one
    */
  private case class ExtensionPair(
      original: Defn.ExtensionGroup,
      generated: Defn.ExtensionGroup,
      generatedStats: List[Stat]
  )

  /** Extensions are the same if they have the same param types and at least one common method name. The types are not
    * enough, because the user can have their own extension of the same type. The user can also split a generated
    * extension, so its members can end up in more than one original extension.
    */
  private def pairExtensions(
      original: List[Defn.ExtensionGroup],
      generated: List[Defn.ExtensionGroup]
  ): List[ExtensionPair] = {
    def key(ext: Defn.ExtensionGroup): String =
      ext.paramClauseGroup.toList
        .map(g => g.tparamClause.values.map(_.name.value).mkString("[", ",", "]") + paramTypesKey(g.paramClauses))
        .mkString
    def defNames(ext: Defn.ExtensionGroup): Set[String] =
      extensionStats(ext).collect { case d: Defn.Def => d.name.value }.toSet
    generated.flatMap { e2 =>
      val candidates = original.filter(e1 => key(e1) == key(e2) && defNames(e1).intersect(defNames(e2)).nonEmpty)
      val statsWithTarget = extensionStats(e2).flatMap { stat =>
        val sameSignature = candidates.find(extensionStats(_).exists(s => statKey(s) == statKey(stat)))
        val sameName = Some(stat).collect { case d: Defn.Def => d.name.value }.flatMap { name =>
          candidates.find(defNames(_).contains(name))
        }
        sameSignature.orElse(sameName).orElse(candidates.headOption).map(_ -> stat)
      }
      candidates.map(e1 =>
        ExtensionPair(e1, e2, statsWithTarget.collect { case (target, stat) if target eq e1 => stat })
      )
    }
  }

  /** Name, type, and if it has type or using params */
  private case class GivenInfo(name: String, tpe: String, hasParams: Boolean)

  private def givenInfo(stat: Stat): Option[GivenInfo] = Some(stat).collect {
    case g: Defn.Given =>
      GivenInfo(g.name.value, g.templ.inits.map(i => normalizedSyntax(i.tpe)).mkString("&"), g.paramClauseGroups.nonEmpty)
    case g: Defn.GivenAlias =>
      GivenInfo(g.name.value, normalizedSyntax(g.decltpe), g.paramClauseGroups.nonEmpty)
  }

  /** Original givens with the generated ones that overwrite them. Like in Scala, a given is identified by its name, or
    * by its type if it doesn't have a name. The remaining ones with the same type are also the same given (one of them
    * was renamed), but not if they have params: `given a[T <: X]: F[T]` and `given b[T: Y]: F[T]` can live together.
    */
  private def pairGivens(original: List[Stat], generated: List[Stat]): Map[Stat, Stat] = {
    type WithInfo = (Stat, GivenInfo)
    def withInfo(stats: List[Stat]): List[WithInfo] = stats.flatMap(s => givenInfo(s).map(s -> _))
    def pairBy(originals: List[WithInfo], generateds: List[WithInfo])(key: GivenInfo => Any): Map[Stat, Stat] = {
      val generatedByKey = generateds.map { case (stat, info) => key(info) -> stat }.toMap
      originals
        .distinctBy { case (_, info) => key(info) }
        .flatMap { case (stat, info) => generatedByKey.get(key(info)).map(stat -> _) }
        .toMap
    }
    val originals = withInfo(original)
    val generateds = withInfo(generated)
    val same = pairBy(originals, generateds)(info => if (info.name.isEmpty) "" -> info.tpe else info.name -> "")
    val used = same.values.toSet
    val renamed = pairBy(
      originals.filterNot(o => same.contains(o._1) || o._2.hasParams),
      generateds.filterNot(g => used(g._1) || g._2.hasParams)
    )(_.tpe)
    same ++ renamed
  }

  private def extensionStats(ext: Defn.ExtensionGroup): List[Stat] = ext.body match {
    case block: Term.Block => block.stats
    case stat              => List(stat)
  }

  private def patchExtension(
      original: Defn.ExtensionGroup,
      generated: Defn.ExtensionGroup,
      generatedStats: List[Stat]
  )(implicit keepMarkers: KeepMarkers): List[Patch] = {
    val groups1 = original.paramClauseGroup.toList
    val groups2 = generated.paramClauseGroup.toList
    val stats = extensionStats(original)
    val statsPatches = patchStats(original.tokens.last, true, stats, generatedStats)
    // an inline extension has one def, so at most one generated def is merged into it
    val hasNewStats = generatedStats.size > 1 ||
      defMatchStrategy == DefMatchStrategy.BySignature && generatedStats.map(statKey) != stats.map(statKey)
    // `extension (s: String) def a = 1` needs braces to have more than one member
    val isInline = original.body.is[Defn.Def] &&
      groups1.flatMap(_.paramClauses).lastOption.exists(_.pos.endLine == original.body.pos.startLine)
    val newStatsPatches =
      if (isInline && hasNewStats)
        Patch.addLeft(original.body.tokens.head, "{\n") +: statsPatches :+
          Patch.addRight(original.body.tokens.last, "\n}")
      else statsPatches
    patchParamClauseGroups(groups1, groups2) ++ newStatsPatches
  }

  /** Updates type arguments of the matching parent types and adds the missing ones. */
  private def patchEnum(e1: Defn.Enum, e2: Defn.Enum)(implicit keepMarkers: KeepMarkers): List[Patch] = {
    val header = headerEnd(e1.name, e1.tparamClause, e1.ctor)
    // without the original cases there is nothing to merge them with
    val hasCases = e1.templ.stats.exists(isEnumCase)
    val casePatches = if (hasCases) patchEnumCases(e1.templ.stats, e2.templ.stats) else List.empty
    val otherStats = e2.templ.stats.filterNot(s => hasCases && isEnumCase(s))
    // the patches of the same token are applied in this order
    patchMods(e1.mods, e2.mods, e1.tokens.find(_.is[Token.KwEnum]).get) ++
      patchTypeParamAnnots(e1.tparamClause, e2.tparamClause) ++
      patchCtor(lastToken(e1.name, e1.tparamClause), e1.ctor, e2.ctor) ++
      patchParentTypes(header, e1.templ, e2.templ) ++
      patchDerives(header, e1.templ, e2.templ) ++
      casePatches ++
      patchStats(e1.tokens.last, e1.templ.body.tokens.nonEmpty, e1.templ.stats, otherStats)
  }

  private def patchDerives(headerEnd: Token, original: Template, generated: Template): List[Patch] = {
    val existing = original.derives.map(normalizedSyntax).toSet
    val added = generated.derives.filterNot(d => existing(normalizedSyntax(d))).map(_.syntax).mkString(", ")
    if (added.isEmpty) List.empty
    else
      original.derives.lastOption match {
        case Some(last) => List(Patch.addRight(last.tokens.last, s", $added"))
        case None =>
          List(Patch.addRight(original.inits.lastOption.fold(headerEnd)(_.tokens.last), s" derives $added"))
      }
  }

  private def isEnumCase(stat: Stat): Boolean = stat.is[Defn.EnumCase] || stat.is[Defn.RepeatedEnumCase]

  /** One name of an enum: `case A, B` has two.
    *
    * @param tree
    *   the name in a `case A, B`, else the whole `case A(x: Int)`
    */
  private case class EnumSlot(name: String, tree: Tree, stat: Stat) {
    def isRepeated: Boolean = stat.is[Defn.RepeatedEnumCase]
    def isPlain: Boolean = stat match {
      case c: Defn.EnumCase =>
        c.tparamClause.values.isEmpty && c.ctor.paramClauses.isEmpty && c.inits.isEmpty && c.mods.isEmpty
      case c: Defn.RepeatedEnumCase => c.mods.isEmpty
      case _                        => false
    }
    def syntax: String = if (isRepeated) s"case ${tree.syntax}" else tree.syntax
  }

  private def enumSlots(stats: List[Stat]): List[EnumSlot] = stats.flatMap {
    case c: Defn.EnumCase         => List(EnumSlot(c.name.value, c, c))
    case c: Defn.RepeatedEnumCase => c.cases.map(name => EnumSlot(name.value, name, c))
    case _                        => List.empty
  }

  /** Cases are matched by name. New ones go in their generated position, because the order is visible in `ordinal` and
    * `values`.
    */
  private def patchEnumCases(originalStats: List[Stat], generatedStats: List[Stat])(implicit
      keepMarkers: KeepMarkers
  ): List[Patch] = {
    val originals = enumSlots(originalStats)
    val generateds = enumSlots(generatedStats)
    val originalByName = originals.map(o => o.name -> o).toMap
    val generatedByName = generateds.map(g => g.name -> g).toMap
    val originalByTree = originals.map(o => o.tree -> o).toMap[Tree, EnumSlot]

    // new cases by the original they go before, or None if they go last
    val added = generateds
      .filterNot(g => originalByName.contains(g.name))
      .map { g =>
        val next = nextInOrder[Tree](generateds.map(_.tree), g.tree) { tree =>
          generateds.find(_.tree eq tree).flatMap(s => originalByName.get(s.name)).map(_.tree)
        }
        next.map(originalByTree) -> g
      }
    def addedBefore(original: EnumSlot): List[EnumSlot] = added.collect { case (Some(o), g) if o eq original => g }
    val addedLast = added.collect { case (None, g) => g }

    /** Lines of cases, with the plain ones next to each other in the same line */
    def lines(slots: List[EnumSlot], column: Int): List[String] = slots
      .foldLeft(List.empty[List[EnumSlot]]) {
        case (group :: rest, slot) if slot.isPlain && group.forall(_.isPlain) => (group :+ slot) :: rest
        case (groups, slot)                                                 => List(slot) :: groups
      }
      .reverse
      .map {
        case List(slot) if !slot.isRepeated => indent(slot.tree, column).drop(column)
        case List(slot)                     => slot.stat.asInstanceOf[Defn.RepeatedEnumCase].mods.map(_.syntax + " ").mkString + slot.syntax
        case group                          => group.map(s => nameSyntax(s)).mkString("case ", ", ", "")
      }
    def nameSyntax(slot: EnumSlot): String = slot.tree match {
      case c: Defn.EnumCase => c.name.syntax
      case name             => name.syntax
    }

    val lastStat = originals.last.stat
    originalStats.filter(isEnumCase).flatMap { stat =>
      val slots = originals.filter(_.stat eq stat)
      val column = stat.pos.startColumn
      val newLine = "\n" + " " * column
      val last = if (stat eq lastStat) addedLast else List.empty
      // a name of `case A, B` that got params or a parent needs its own `case`
      val upgraded = slots.filter(o => o.isRepeated && generatedByName.get(o.name).exists(g => !g.isRepeated && !g.isPlain))

      def beforeStat(cases: List[EnumSlot]): List[Patch] =
        if (cases.isEmpty) List.empty
        else {
          val anchor = startWithComments(stat)
          List(Patch.addLeft(anchor, lines(cases, column).mkString("", newLine, newLine)))
        }
      def afterStat(cases: List[EnumSlot]): List[Patch] =
        lines(cases, column).map(line => Patch.addRight(endOfLine(stat), newLine + line))

      if (keepMarkers.isKept(stat)) beforeStat(slots.flatMap(addedBefore)) ++ afterStat(last)
      else if (upgraded.nonEmpty || slots.drop(1).flatMap(addedBefore).exists(!_.isPlain)) {
        // must be split
        val merged = slots.flatMap { o =>
          addedBefore(o) :+ (if (upgraded.contains(o)) generatedByName(o.name) else o)
        } ++ last
        List(Patch.replaceTree(stat, lines(merged, column).mkString(newLine)))
      } else if (slots.head.isRepeated) {
        // new plain cases can go in the same line, others before or after it
        val first = addedBefore(slots.head)
        val firstPlain = first.drop(first.lastIndexWhere(!_.isPlain) + 1)
        val firstOther = first.dropRight(firstPlain.size)
        val inLine = slots.tail.map(o => o -> addedBefore(o))
        val (lastPlain, lastOther) = last.span(_.isPlain)
        val annotPatches = stat match {
          case c1: Defn.RepeatedEnumCase =>
            generatedStats
              .collectFirst { case c2: Defn.RepeatedEnumCase if c2.cases.exists(c => slots.exists(_.name == c.value)) => c2 }
              .toList
              .flatMap(c2 => patchAnnots(c1.mods, c2.mods, c1.tokens.find(_.is[Token.KwCase]).get))
          case _ => List.empty
        }
        annotPatches ++
          beforeStat(firstOther) ++
          ((slots.head -> firstPlain) :: inLine).flatMap { case (o, cases) =>
            cases.map(g => Patch.addLeft(o.tree.tokens.head, nameSyntax(g) + ", "))
          } ++
          lastPlain.map(g => Patch.addRight(slots.last.tree.tokens.last, ", " + nameSyntax(g))) ++
          afterStat(lastOther)
      } else {
        val replaced = generatedByName.get(slots.head.name).toList.flatMap {
          case g if !g.isRepeated => replaceStat(stat, g.stat)
          case g if slots.head.isPlain || stat.asInstanceOf[Defn.EnumCase].inits.isEmpty && isParamless(stat) => List.empty
          case g => List(Patch.replaceTree(stat, g.syntax))
        }
        replaced ++ beforeStat(addedBefore(slots.head)) ++ afterStat(last)
      }
    }
  }

  private def isParamless(stat: Stat): Boolean = stat match {
    case c: Defn.EnumCase => c.tparamClause.values.isEmpty && c.ctor.paramClauses.isEmpty
    case _                => true
  }

  /** @param nameEnd
    *   last token before the constructor
    */
  private def patchCtor(nameEnd: Token, original: Ctor.Primary, generated: Ctor.Primary): List[Patch] = {
    var usedOverwritingParamClauses: Set[Term.ParamClause] = Set.empty
    val overwrittenParamClauses =
      original.paramClauses.zipWithIndex.flatMap { case (paramClause1, i) =>
        generated.paramClauses.lift(i) match {
          case Some(generatedParamClause) =>
            usedOverwritingParamClauses += generatedParamClause
            val paramClause2 = mergeParamAnnots(paramClause1.values, generatedParamClause)
            val overwritingParamsMap = paramClause2.values
              .map(p2 => p2.name.value -> p2)
              .toMap
            var usedOverwritingParams: Set[Term.Param] = Set.empty
            val overwriteParamPatches = paramClause1.values.flatMap { param1 =>
              overwritingParamsMap.get(param1.name.value) match {
                case Some(overwritingParam) =>
                  usedOverwritingParams += overwritingParam
                  Option
                    .when(param1.structure != overwritingParam.structure)(
                      Patch.replaceTree(param1, overwritingParam.syntax)
                    )
                    .toList
                case None =>
                  List.empty
              }
            }
            val newParams = paramClause2.values.filterNot(usedOverwritingParams)
            // params with defaults are usually last, so put a new non-default param
            // just before the first param that (after merging) has a default
            val firstDefaultParam = paramClause1.values.find { param1 =>
              overwritingParamsMap.getOrElse(param1.name.value, param1).default.isDefined
            }
            // the original param that a new one goes before, or None if it goes last
            val newParamTargets = newParams.map { p2 =>
              val sameOrder = nextInOrder(paramClause2.values, p2)(g =>
                paramClause1.values.find(_.name.value == g.name.value)
              )
              p2 -> sameOrder.orElse(firstDefaultParam.filter(_ => p2.default.isEmpty))
            }
            val newParamPatches =
              if (paramClause1.values.isEmpty) newParams.zipWithIndex.map { case (p2, i) =>
                val prefix = if (i == 0) "" else ", "
                Patch.addLeft(paramClause1.tokens.last, s"${prefix}${p2.syntax}")
              }
              else
                newParamTargets.map {
                  case (p2, Some(target)) => Patch.addLeft(target, s"${p2.syntax}, ")
                  case (p2, None)         => Patch.addRight(paramClause1.values.last, s", ${p2.syntax}")
                }
            // the merged params, in the order the patches above leave them
            val mergedParams = paramClause1.values.flatMap { p1 =>
              newParamTargets.collect { case (p2, Some(target)) if target eq p1 => p2 } :+
                overwritingParamsMap.getOrElse(p1.name.value, p1)
            } ++ newParamTargets.collect { case (p2, None) => p2 }
            def defaultsLast(params: List[Term.Param]): Boolean =
              params.dropWhile(_.default.isEmpty).forall(_.default.isDefined)
            if (paramClause1.mod.isEmpty && defaultsLast(paramClause2.values) && !defaultsLast(mergedParams)) {
              // e.g. an existing param got a default: keep the generated defaults-last order
              val (withDefault, withoutDefault) = mergedParams.partition(_.default.isDefined)
              val reordered = (withoutDefault ++ withDefault).map(_.syntax).mkString("(", ", ", ")")
              List(Patch.replaceTree(paramClause1, reordered))
            } else overwriteParamPatches ++ newParamPatches
          case None =>
            List.empty
        }
      }
    val newParamClauses = generated.paramClauses.filterNot(usedOverwritingParamClauses)
    val paramClauses = overwrittenParamClauses ++ newParamClauses.map { paramClause2 =>
      Patch.addRight(original.paramClauses.lastOption.fold(nameEnd)(_.tokens.last), s"${paramClause2.syntax}")
    }
    val modsPatches = original.paramClauses.headOption.toList.flatMap { firstClause =>
      patchMods(original.mods, generated.mods, firstClause.tokens.head, prefix = " ")
    }
    paramClauses.toList ++ modsPatches
  }

  private def patchParentTypes(headerEnd: Token, original: Template, generated: Template): List[Patch] = {
    def constructorKey(init: Init): String = init.tpe match {
      case Type.Apply(constructor, _) => constructor.structure
      case other                      => other.structure
    }
    val generatedParents = toUniqueMap(generated.inits, constructorKey, "parent types")
    val updatedParents = original.inits.flatMap { init =>
      generatedParents.get(constructorKey(init)).toList.flatMap { replacement =>
        Option
          .when(init.tpe.structure != replacement.tpe.structure)(
            Patch.replaceTree(init.tpe, replacement.tpe.syntax)
          )
          .toList
      }
    }
    val newParents = original.inits.lastOption match {
      case None =>
        Option
          .when(generated.inits.nonEmpty)(
            Patch.addRight(headerEnd, generated.inits.map(_.syntax).mkString(" extends ", " with ", ""))
          )
          .toList
      case Some(lastInit) =>
        val originalKeys = original.inits.map(constructorKey).toSet
        // the first generated parent can be a superclass which the user replaced with their own,
        // so only the rest (surely traits) can be added next to the user's parents
        val newMixins = generated.inits.drop(1).filterNot(init => originalKeys(constructorKey(init)))
        // Scala 3 doesn't allow mixing the `extends A, B` and `extends A with B` styles
        val commaSeparated = original.inits.sliding(2).exists {
          case List(a, b) =>
            original.tokens.exists(t => t.is[Token.Comma] && t.start >= a.pos.end && t.end <= b.pos.start)
          case _ => false
        }
        val separator = if (commaSeparated) ", " else " with "
        newMixins.map(init => Patch.addRight(lastInit.tokens.last, separator + init.syntax))
    }
    updatedParents ++ newParents
  }

  /** Adds the missing modifiers. A different access modifier is replaced. A user's modifier that excludes the generated
    * one is kept (e.g. `sealed` and `final`). Annotations are merged, see [[mergeAnnots]].
    *
    * @param before
    *   the token right after the modifiers
    * @param prefix
    *   put before an added modifier, as a constructor's param clause can directly follow the class name
    */
  private def patchMods(original: List[Mod], generated: List[Mod], before: Token, prefix: String = ""): List[Patch] = {
    def isAccess(mod: Mod): Boolean = mod.is[Mod.Private] || mod.is[Mod.Protected]
    def isExcludedBy(mod: Mod, other: Mod): Boolean = (mod, other) match {
      case (_: Mod.Final, _: Mod.Sealed | _: Mod.Abstract | _: Mod.Open) => true
      case (_: Mod.Sealed | _: Mod.Abstract | _: Mod.Open, _: Mod.Final) => true
      case (_: Mod.Sealed, _: Mod.Open) | (_: Mod.Open, _: Mod.Sealed)   => true
      case _                                                             => false
    }
    // trees have reference equality
    def isSame(mod: Mod, other: Mod): Boolean = normalizedSyntax(mod) == normalizedSyntax(other)
    val (originalAnnots, originalKeywords) = original.partition(_.is[Mod.Annot])
    val firstKeyword = originalKeywords.headOption.map(_.tokens.head).getOrElse(before)
    val keywordPatches = generated
      .filterNot(mod => mod.is[Mod.Annot] || originalKeywords.exists(isSame(mod, _)))
      .flatMap { mod =>
        originalKeywords.find(isAccess).filter(_ => isAccess(mod)) match {
          case Some(originalAccess) =>
            List(Patch.replaceTree(originalAccess, mod.syntax))
          case None if originalKeywords.exists(isExcludedBy(mod, _)) =>
            List.empty
          case None =>
            // `case` is right before `class`/`object`
            val position = if (mod.is[Mod.Case]) before else firstKeyword
            List(Patch.addLeft(position, s"$prefix${mod.syntax} "))
        }
      }
    // annotations go first
    patchAnnots(originalAnnots ++ originalKeywords, generated, before, prefix) ++ keywordPatches
  }

  /** Same as [[patchMods]], but only for annotations. */
  private def patchAnnots(
      original: List[Mod],
      generated: List[Mod],
      before: Token,
      prefix: String = ""
  ): List[Patch] = {
    val (updated, added) = mergeAnnots(original, generated)
    val updatePatches = updated.collect {
      case (annot, merged) if annot.structure != merged.structure => Patch.replaceTree(annot, merged.syntax)
    }
    val firstToken = original.headOption.map(_.tokens.head).getOrElse(before)
    updatePatches ++ added.map(annot => Patch.addLeft(firstToken, s"$prefix${annot.syntax} "))
  }

  private def patchParamAnnots(original: List[Term.ParamClause], generated: List[Term.ParamClause]): List[Patch] = {
    val generatedParams = generated.flatMap(_.values).map(p => p.name.value -> p).toMap
    original.flatMap(_.values).flatMap { p1 =>
      generatedParams.get(p1.name.value).toList.flatMap { p2 =>
        // these belong to the whole param clause
        val mods = p1.mods.filterNot(m => m.is[Mod.Implicit] || m.is[Mod.Using])
        patchAnnots(mods, p2.mods, p1.name.tokens.head)
      }
    }
  }

  private def patchTypeParamAnnots(original: Type.ParamClause, generated: Type.ParamClause): List[Patch] = {
    val generatedParams = generated.values.map(p => p.name.value -> p).toMap
    original.values.flatMap { p1 =>
      generatedParams.get(p1.name.value).toList.flatMap(p2 => patchAnnots(p1.mods, p2.mods, p1.name.tokens.head))
    }
  }

  /** Annotations are matched by type and their arguments are merged, see [[mergeAnnotArgs]]. Repeated annotations can't
    * be paired up by type, so they are the same only if their arguments are too.
    *
    * @return
    *   all the original annotations with their merged version, and the generated ones that are missing
    */
  private def mergeAnnots(
      original: List[Mod],
      generated: List[Mod]
  ): (List[(Mod.Annot, Mod.Annot)], List[Mod.Annot]) = {
    def annotKey(annot: Mod.Annot): String = normalizedSyntax(annot.init.tpe)
    val originalAnnots = original.collect { case annot: Mod.Annot => annot }
    val generatedAnnots = generated.collect { case annot: Mod.Annot => annot }
    def isRepeated(annot: Mod.Annot): Boolean =
      Seq(originalAnnots, generatedAnnots).exists(_.count(annotKey(_) == annotKey(annot)) > 1)
    def isSame(annot: Mod.Annot, other: Mod.Annot): Boolean =
      if (isRepeated(annot)) annot.structure == other.structure
      else annotKey(annot) == annotKey(other)
    val updated = originalAnnots.map { annot =>
      annot -> generatedAnnots.find(isSame(annot, _)).fold(annot)(mergeAnnotArgs(annot, _))
    }
    val added = generatedAnnots.filterNot(annot => originalAnnots.exists(isSame(annot, _)))
    (updated, added)
  }

  /** Overwrites the arguments set by the generated annotation, adds the missing ones, and keeps all the others. Named
    * arguments are matched by name and positional ones by position. The annotation's definition is not known here, so a
    * positional argument never matches a named one.
    */
  private def mergeAnnotArgs(original: Mod.Annot, generated: Mod.Annot): Mod.Annot = {
    def isNamed(arg: Term): Boolean = arg.is[Term.Assign]
    def withKeys(args: List[Term]): List[(String, Term)] = args.zipWithIndex.map {
      case (arg @ Term.Assign(name: Term.Name, _), _) => name.value -> arg
      case (arg, i)                                   => i.toString -> arg
    }
    def mergeArgs(args1: List[Term], args2: List[Term]): List[Term] = {
      val originalArgs = withKeys(args1)
      val generatedArgs = withKeys(args2)
      val updated = originalArgs.map { case (key, arg) => generatedArgs.toMap.getOrElse(key, arg) }
      val added = generatedArgs.collect { case (key, arg) if !originalArgs.toMap.contains(key) => arg }
      // positional arguments go before the named ones
      val (positional, rest) = updated.span(!isNamed(_))
      val (addedNamed, addedPositional) = added.partition(isNamed)
      positional ++ addedPositional ++ rest ++ addedNamed
    }
    val clauses1 = original.init.argClauses.toList.map(_.values)
    val clauses2 = generated.init.argClauses.toList.map(_.values)
    val merged = clauses1.zipAll(clauses2, Nil, Nil).map { case (args1, args2) => mergeArgs(args1, args2) }
    if (merged.map(_.map(_.structure)) == clauses1.map(_.map(_.structure)) || merged.forall(_.isEmpty)) original
    else {
      val argClauses = merged.map(args => Term.ArgClause(args))
      original.copy(init =
        original.init.copy(tpe = original.init.tpe, name = original.init.name, argClauses = argClauses)
      )
    }
  }

  /** The generated modifiers, with annotations merged with the original ones. */
  private def mergeModAnnots(original: List[Mod], generated: List[Mod]): List[Mod] = {
    val (updated, added) = mergeAnnots(original, generated)
    added ++ updated.map(_._2) ++ generated.filterNot(_.is[Mod.Annot])
  }

  /** The generated param clause, with annotations merged with those of the same-named original params. */
  private def mergeParamAnnots(originalParams: List[Term.Param], generated: Term.ParamClause): Term.ParamClause = {
    val params = generated.values.map { p2 =>
      originalParams
        .find(_.name.value == p2.name.value)
        .fold(p2)(p1 => keepIfSame(p2, p2.copy(mods = mergeModAnnots(p1.mods, p2.mods))))
    }
    keepIfSame(generated, generated.copy(values = params))
  }

  private def mergeTypeParamAnnots(original: Type.ParamClause, generated: Type.ParamClause): Type.ParamClause =
    generated.copy(values = generated.values.map { p2 =>
      original.values
        .find(_.name.value == p2.name.value)
        .fold(p2) { p1 =>
          // all arguments, so that the overload without the deprecated bounds is used: that one duplicates them
          p2.copy(
            mods = mergeModAnnots(p1.mods, p2.mods),
            name = p2.name,
            tparamClause = p2.tparamClause,
            bounds = p2.bounds
          )
        }
    })

  private def mergeGroupAnnots(
      original: List[Member.ParamClauseGroup],
      generated: List[Member.ParamClauseGroup]
  ): List[Member.ParamClauseGroup] = {
    val originalParams = original.flatMap(_.paramClauses).flatMap(_.values)
    val originalTypeParams = Type.ParamClause(original.flatMap(_.tparamClause.values))
    generated.map { group =>
      group.copy(
        tparamClause = mergeTypeParamAnnots(originalTypeParams, group.tparamClause),
        paramClauses = group.paramClauses.map(mergeParamAnnots(originalParams, _))
      )
    }
  }

  private def mergeCtorAnnots(original: Ctor.Primary, generated: Ctor.Primary): Ctor.Primary = {
    val originalParams = original.paramClauses.toList.flatMap(_.values)
    generated.copy(
      mods = mergeModAnnots(original.mods, generated.mods),
      name = generated.name,
      paramClauses = generated.paramClauses.map(mergeParamAnnots(originalParams, _))
    )
  }

  private def mergeStatsAnnots(original: List[Stat], generated: List[Stat]): List[Stat] = {
    val originalExtensions = original.collect { case e1: Defn.ExtensionGroup => e1 }
    generated.map {
      case e2: Defn.ExtensionGroup =>
        val pairedExtensions = pairExtensions(originalExtensions, List(e2)).map(_.original)
        if (pairedExtensions.isEmpty) e2 else mergeExtensionAnnots(pairedExtensions, e2)
      case s2 =>
        original.find(s1 => statKey(s1).isDefined && statKey(s1) == statKey(s2)).fold(s2)(mergeStatAnnots(_, s2))
    }
  }

  private def mergeExtensionAnnots(
      original: List[Defn.ExtensionGroup],
      generated: Defn.ExtensionGroup
  ): Defn.ExtensionGroup = {
    val stats = mergeStatsAnnots(original.flatMap(extensionStats), extensionStats(generated))
    val body = generated.body match {
      case block: Term.Block => block.copy(stats = stats)
      case _                 => stats.head
    }
    val paramClauseGroup =
      mergeGroupAnnots(original.head.paramClauseGroup.toList, generated.paramClauseGroup.toList).headOption
    keepIfSame(generated, generated.copy(paramClauseGroup = paramClauseGroup, body = body))
  }

  private def mergeTemplateAnnots(original: Template, generated: Template): Template = {
    val stats = mergeStatsAnnots(original.body.stats, generated.body.stats)
    generated.copy(
      earlyClause = generated.earlyClause,
      inits = generated.inits,
      body = generated.body.copy(stats = stats),
      derives = generated.derives
    )
  }

  /** The generated definition, with annotations (also those of its params and members) merged with the original ones.
    */
  private def mergeStatAnnots(original: Stat, generated: Stat): Stat = {
    val merged = (original, generated) match {
      case (s1: Defn.Val, s2: Defn.Val) => s2.copy(mods = mergeModAnnots(s1.mods, s2.mods))
      case (s1: Defn.Var, s2: Defn.Var) => s2.copy(mods = mergeModAnnots(s1.mods, s2.mods))
      case (s1: Decl.Val, s2: Decl.Val) => s2.copy(mods = mergeModAnnots(s1.mods, s2.mods))
      case (s1: Decl.Var, s2: Decl.Var) => s2.copy(mods = mergeModAnnots(s1.mods, s2.mods))
      case (s1: Defn.Def, s2: Defn.Def) =>
        s2.copy(
          mods = mergeModAnnots(s1.mods, s2.mods),
          name = s2.name,
          paramClauseGroups = mergeGroupAnnots(s1.paramClauseGroups, s2.paramClauseGroups),
          decltpe = s2.decltpe,
          body = s2.body
        )
      case (s1: Decl.Def, s2: Decl.Def) =>
        s2.copy(
          mods = mergeModAnnots(s1.mods, s2.mods),
          name = s2.name,
          paramClauseGroups = mergeGroupAnnots(s1.paramClauseGroups, s2.paramClauseGroups),
          decltpe = s2.decltpe
        )
      case (s1: Decl.Given, s2: Decl.Given) =>
        s2.copy(
          mods = mergeModAnnots(s1.mods, s2.mods),
          name = s2.name,
          paramClauseGroups = mergeGroupAnnots(s1.paramClauseGroups, s2.paramClauseGroups),
          decltpe = s2.decltpe
        )
      case (s1: Ctor.Secondary, s2: Ctor.Secondary) =>
        val originalParams = s1.paramClauses.toList.flatMap(_.values)
        s2.copy(
          mods = mergeModAnnots(s1.mods, s2.mods),
          name = s2.name,
          paramClauses = s2.paramClauses.map(mergeParamAnnots(originalParams, _)),
          body = s2.body
        )
      case (s1: Defn.Type, s2: Defn.Type) =>
        s2.copy(
          mods = mergeModAnnots(s1.mods, s2.mods),
          name = s2.name,
          tparamClause = mergeTypeParamAnnots(s1.tparamClause, s2.tparamClause),
          body = s2.body,
          bounds = s2.bounds
        )
      case (s1: Decl.Type, s2: Decl.Type) =>
        s2.copy(
          mods = mergeModAnnots(s1.mods, s2.mods),
          name = s2.name,
          tparamClause = mergeTypeParamAnnots(s1.tparamClause, s2.tparamClause),
          bounds = s2.bounds
        )
      case (s1: Defn.Given, s2: Defn.Given) =>
        s2.copy(
          mods = mergeModAnnots(s1.mods, s2.mods),
          name = s2.name,
          paramClauseGroups = mergeGroupAnnots(s1.paramClauseGroups, s2.paramClauseGroups),
          templ = mergeTemplateAnnots(s1.templ, s2.templ)
        )
      case (s1: Defn.GivenAlias, s2: Defn.GivenAlias) =>
        s2.copy(
          mods = mergeModAnnots(s1.mods, s2.mods),
          name = s2.name,
          paramClauseGroups = mergeGroupAnnots(s1.paramClauseGroups, s2.paramClauseGroups),
          decltpe = s2.decltpe,
          body = s2.body
        )
      case (s1: Defn.Enum, s2: Defn.Enum) =>
        s2.copy(
          mods = mergeModAnnots(s1.mods, s2.mods),
          name = s2.name,
          tparamClause = mergeTypeParamAnnots(s1.tparamClause, s2.tparamClause),
          ctor = mergeCtorAnnots(s1.ctor, s2.ctor),
          templ = mergeTemplateAnnots(s1.templ, s2.templ)
        )
      case (s1: Defn.EnumCase, s2: Defn.EnumCase) =>
        s2.copy(
          mods = mergeModAnnots(s1.mods, s2.mods),
          name = s2.name,
          tparamClause = mergeTypeParamAnnots(s1.tparamClause, s2.tparamClause),
          ctor = mergeCtorAnnots(s1.ctor, s2.ctor),
          inits = s2.inits
        )
      case (s1: Defn.RepeatedEnumCase, s2: Defn.RepeatedEnumCase) =>
        s2.copy(mods = mergeModAnnots(s1.mods, s2.mods))
      case _ => generated
    }
    keepIfSame(generated, merged)
  }

  /** Overwrites the original definition, except for the annotations added by the user. */
  private def replaceStat(original: Stat, generated: Stat): List[Patch] = {
    val merged = mergeStatAnnots(original, generated)
    Option.when(original.structure != merged.structure)(Patch.replaceTree(original, merged.syntax)).toList
  }

  /** A copied tree loses its formatting and comments, so use the original one when nothing has changed. */
  private def keepIfSame[T <: Tree](tree: T, copy: T): T =
    if (tree.structure == copy.structure) tree else copy

  private def isDecl(stat: Stat): Boolean = stat match {
    case _: Decl.Val | _: Decl.Var | _: Decl.Def | _: Decl.Type | _: Decl.Given => true
    case _                                                                      => false
  }

  /** The first name for `val a = 1`, all the names for `val (a, b) = c`, and the whole definition when there are none.
    */
  private def patsKey(pats: List[Pat], definition: Stat): String = pats match {
    case (p: Pat.Var) :: _ => p.name.value
    case _ =>
      val names = pats.flatMap(_.collect { case p: Pat.Var => p.name.value })
      if (names.isEmpty) definition.structure else names.sorted.mkString("(", ",", ")")
  }

  /** Tells which definitions of the same scope are the same one. */
  private def statKey(stat: Stat): Option[String] = {
    def patKey(pats: List[Pat]): String = pats.map(_.syntax).mkString(",")
    Some(stat).collect {
      case s: Defn.Val              => s"val:${patsKey(s.pats, s)}"
      case s: Defn.Var              => s"var:${patsKey(s.pats, s)}"
      case s: Defn.Def              => s"def:${defSignatureKey(s)}"
      case s: Defn.Type             => s"type:${s.name.value}"
      case s: Defn.EnumCase         => s"case:${s.name.value}"
      case s: Defn.RepeatedEnumCase => s"cases:${s.cases.map(_.value).mkString(",")}"
      case s: Decl.Val              => s"abstract val:${patKey(s.pats)}"
      case s: Decl.Var              => s"abstract var:${patKey(s.pats)}"
      case s: Decl.Type             => s"abstract type:${s.name.value}"
      case s: Decl.Given            => s"abstract given:${s.name.value}"
      case s: Decl.Def =>
        s"abstract def:${s.name.value}${paramTypesKey(s.paramClauseGroups.flatMap(_.paramClauses))}"
    }
  }

  /** Last token of the last non-empty tree */
  private def lastToken(trees: Tree*): Token =
    trees.flatMap(_.tokens.lastOption).last

  private def headerEnd(name: Type.Name, typeParams: Type.ParamClause, ctor: Ctor.Primary): Token =
    lastToken(List(name, typeParams) ++ ctor.mods ++ ctor.paramClauses: _*)

  @tailrec
  private def patchTerms(
      origSourceLastToken: Token,
      hasBody: Boolean,
      originalTerm: Term,
      overwriteTerm: Term
  )(implicit keepMarkers: KeepMarkers): List[Patch] =
    (originalTerm, overwriteTerm) match {
      case (t1: Term.Block, t2: Term.Block) =>
        mergeBlockTerms(origSourceLastToken, hasBody, t1, t2)
      case (t1: Term.Apply, t2: Term.Apply) =>
        // Recurse into single-arg function applications when fun structures match
        // (handles both simple names like Response.withBody(...) and complex funs like HttpRoutes.of[IO](...))
        if (t1.args.length == 1 && t2.args.length == 1 && t1.fun.structure == t2.fun.structure) {
          patchTerms(origSourceLastToken, hasBody, t1.argClause.values.head, t2.argClause.values.head)
        } else {
          List.empty
        }
      case (t1: Term.Apply, t2: Term.Block) =>
        wrapInBlock(t1, withoutResult(t2.stats).filter(s => isStructuralTerm(s) || !s.is[Term]))
      case (t1: Term.PartialFunction, t2: Term.PartialFunction) =>
        patchCases(origSourceLastToken, hasBody, t1.cases, t2.cases)
      case (t1: Term.For, t2: Term.For) =>
        forComprehensionMergeStrategy match {
          case ForComprehensionMergeStrategy.OverwriteComprehensionFully =>
            Option.when(t1.structure != t2.structure)(Patch.replaceTree(t1, t2.syntax)).toList
          case ForComprehensionMergeStrategy.PreserveUserExpressions =>
            val merged = mergeForTerm(t1, t2)
            Option.when(merged.structure != t1.structure)(Patch.replaceTree(t1, merged.syntax)).toList
        }
      case (t1: Term.ForYield, t2: Term.ForYield) =>
        forComprehensionMergeStrategy match {
          case ForComprehensionMergeStrategy.OverwriteComprehensionFully =>
            Option.when(t1.structure != t2.structure)(Patch.replaceTree(t1, t2.syntax)).toList
          case ForComprehensionMergeStrategy.PreserveUserExpressions =>
            val merged = mergeForYieldTerm(t1, t2)
            Option.when(merged.structure != t1.structure)(Patch.replaceTree(t1, merged.syntax)).toList
        }
      case _ =>
        List.empty
    }

  /* Merge block contents: dispatch structural terms (ForYield, For, PartialFunction, Block) to
   * patchTerms, and def-level stats (Val, Def, etc.) to patchStats.
   * Terms are matched positionally. New generated structural terms are added, but never after the user's result. */
  private def mergeBlockTerms(
      origSourceLastToken: Token,
      hasBody: Boolean,
      originalBlock: Term.Block,
      generatedBlock: Term.Block
  )(implicit keepMarkers: KeepMarkers): List[Patch] = {
    val (origTerms, origDefs) = originalBlock.stats.partition(isStructuralTerm)
    val (genTerms, genDefs) = generatedBlock.stats.partition(isStructuralTerm)

    // Positional matching for structural terms
    val termPatches = List.newBuilder[Patch]
    val matchedGenTerms = Set.newBuilder[Stat]
    origTerms.foreach { origTerm =>
      genTerms.find(gt => !matchedGenTerms.result().contains(gt)) match {
        case Some(genTerm) =>
          matchedGenTerms += genTerm
          if (!keepMarkers.isKept(origTerm))
            termPatches ++= patchTerms(
              origSourceLastToken,
              hasBody,
              origTerm.asInstanceOf[Term],
              genTerm.asInstanceOf[Term]
            )
        case None =>
        // leave unchanged
      }
    }

    def startWithMarker(stat: Stat): Token = keepMarkers.commentOf(stat).getOrElse(stat.tokens.head)
    // the last expression is the result, so the user's one replaces the generated one
    val originalResult = originalBlock.stats.lastOption.filter(_.is[Term])
    val unmatchedGenTerms =
      (if (originalResult.isEmpty) genTerms else withoutResult(generatedBlock.stats).filter(isStructuralTerm))
        .filterNot(matchedGenTerms.result())
    val beforeResultPatches = originalResult.toList.flatMap { result =>
      val start = startWithMarker(result)
      val column = start.pos.startColumn
      unmatchedGenTerms.map(t => Patch.addLeft(start, indent(t, column).drop(column) + "\n" + " " * column))
    }
    // without a result they go after the last original term (or last original stat)
    if (originalResult.isEmpty) {
      val insertionPoint = origTerms.lastOption.orElse(originalBlock.stats.lastOption)
      insertionPoint.foreach { ref =>
        unmatchedGenTerms.foreach { term =>
          val indented = indent(term, ref.pos.startColumn)
          termPatches += Patch.addRight(ref, "\n" + indented)
        }
      }
    }

    // Def-level stats (Val, Def, Import, Class, etc.) handled via patchStats
    // new ones go before the first stat (they can use the local imports), but not between it and its marker comment
    val insertBefore = originalBlock.stats
      .find(!_.is[Import])
      .orElse(originalBlock.stats.headOption)
      .map(startWithMarker)
    insertBefore match {
      case Some(_) =>
        termPatches.result() ++
          patchStats(origSourceLastToken, hasBody, origDefs, genDefs, insertNewDefinitionsBefore = insertBefore) ++
          // after the definitions, because they can use them
          beforeResultPatches
      case None =>
        fillEmptyBlock(originalBlock, generatedBlock.stats.filter(s => isStructuralTerm(s) || !s.is[Term]))
    }
  }

  /** Terms that have meaningful merge semantics (vs. leaf expressions like Term.Apply) */
  private def isStructuralTerm(stat: Stat): Boolean = stat match {
    case _: Term.For | _: Term.ForYield | _: Term.PartialFunction | _: Term.Block => true
    case _                                                                        => false
  }

  private def withoutResult(stats: List[Stat]): List[Stat] =
    if (stats.lastOption.exists(_.is[Term])) stats.dropRight(1) else stats

  /** Turns an expression like `foo()` into a block, with new stats before it. */
  private def wrapInBlock(expression: Term, newStats: List[Stat]): List[Patch] =
    if (newStats.isEmpty) List.empty
    else {
      val first = expression.tokens.head
      val indentation = lineBefore(first).takeWhile(_ == ' ').length
      val before = newStats.map(s => "\n" + indent(s, indentation + 2)).mkString
      List(
        Patch.addLeft(first, "{" + before + "\n" + " " * (indentation + 2)),
        Patch.addRight(expression.tokens.last, "\n" + " " * indentation + "}")
      )
    }

  /** The original of the first generated element after `element` that has one. None if there isn't any, or if the
    * originals are in a different order, so that `element` would end up before something that it follows.
    */
  private def nextInOrder[T <: Tree](generated: List[T], element: T)(originalOf: T => Option[T]): Option[T] = {
    val (before, after) = generated.span(_ ne element)
    after.drop(1).flatMap(originalOf(_)).headOption.filter { next =>
      before.flatMap(originalOf(_)).forall(_.pos.start < next.pos.start)
    }
  }

  /** Adds a new stat on its own line before an original one and the comments directly above it. */
  private def addBefore(original: Tree, tree: Tree): Patch = {
    val anchor = startWithComments(original)
    val column = anchor.pos.startColumn
    Patch.addLeft(anchor, indent(tree, column).drop(column) + "\n" + " " * column)
  }

  /** First token of the comments directly above the stat (without empty lines), or of the stat itself. */
  private def startWithComments(stat: Tree): Token = {
    val before = sourceTokens(stat).takeWhile(_.start < stat.pos.start).filterNot(_.text.trim.isEmpty).reverse.toList
    before
      .zip(before.drop(1).map(_.pos.endLine) :+ -1)
      .foldLeft((stat.tokens.head, true)) { case ((start, isAdjacent), (token, previousEndLine)) =>
        val isAbove = isAdjacent && token.is[Token.Comment] && !token.text.startsWith("//>") &&
          token.pos.endLine == start.pos.startLine - 1 && token.pos.startLine != previousEndLine
        if (isAbove) (token, true) else (start, false)
      }
      ._1
  }

  /** Last token of the stat, or of the comment after it in the same line. */
  private def endOfLine(stat: Tree): Token = {
    val last = stat.tokens.last
    sourceTokens(stat)
      .dropWhile(_.start < stat.pos.end)
      .takeWhile(t => t.is[Token.Comment] || t.text.nonEmpty && t.text.forall(c => c == ' ' || c == '\t'))
      .findLast(t => t.is[Token.Comment] && t.pos.startLine == last.pos.endLine)
      .getOrElse(last)
  }

  @tailrec
  private def sourceTokens(tree: Tree): Tokens = tree.parent match {
    case Some(parent) => sourceTokens(parent)
    case None         => tree.tokens
  }

  /** Like `tree.syntax` with indented lines, but without changing multi-line string literals. */
  private def indent(tree: Tree, spaces: Int): String = {
    val text = tree.syntax
    val literals = text.tokenize.get.collect {
      case t @ (_: Token.Constant.String | _: Token.Interpolation.Part) if t.text.contains('\n') => (t.start, t.end)
    }.toList
    val indentation = " " * spaces
    // the syntax of a parsed tree is its original text: only the first line comes without its old indentation
    val oldIndentation =
      if (tree.pos.text == text) tree.tokens.headOption.fold(0)(lineBefore(_).takeWhile(_ == ' ').length) else 0
    def withoutOldIndentation(line: String): String =
      line.drop(line.takeWhile(_ == ' ').length.min(oldIndentation))
    text
      .split("\n", -1)
      .foldLeft((new StringBuilder, 0)) { case ((sb, lineStart), line) =>
        if (lineStart > 0) sb.append('\n')
        val isInLiteral = literals.exists { case (start, end) => start < lineStart && lineStart <= end }
        val newLine =
          if (isInLiteral) line
          else indentation + (if (lineStart > 0) withoutOldIndentation(line) else line)
        (sb.append(newLine), lineStart + line.length + 1)
      }
      ._1
      .toString
  }

  /** Adds the missing imports after the last original one, or before the first stat. Not with scalafix's
    * `addGlobalImport`: it can't handle `given` imports.
    */
  @tailrec
  private def addImports(originalStats: List[Stat], importers: List[Importer]): List[Patch] = originalStats match {
    case List(pkg: Pkg) if pkg.stats.nonEmpty => addImports(pkg.stats, importers)
    case _ =>
      val existing = originalStats.collect { case i: Import => i.importers }.flatten
      def keys(importer: Importer) = importer.importees.map(i => (importer.ref.structure, i.structure))
      val (_, missing) = importers.foldLeft((existing.flatMap(keys).toSet, List.empty[Importer])) {
        case ((seen, acc), importer) =>
          val importees = importer.importees.zip(keys(importer)).filterNot(i => seen(i._2)).map(_._1)
          val added = Option.when(importees.nonEmpty)(importer.copy(importees = importees))
          (seen ++ keys(importer), acc ++ added)
      }
      val imports = missing.map(i => Import(List(i)))
      originalStats.findLast(_.is[Import]) match {
        case Some(last) =>
          imports.map(i => Patch.addRight(endOfLine(last), "\n" + indent(i, last.pos.startColumn)))
        case None =>
          imports.map(i => addBefore(originalStats.head, i))
      }
  }

  private def fillEmptyPkg(pkg: Pkg, stats: List[Stat]): List[Patch] =
    if (stats.isEmpty) List.empty
    else if (pkg.tokens.last.is[Token.RightBrace]) {
      val brace = pkg.tokens.last
      val indentation = lineBefore(brace).takeWhile(_ == ' ').length
      val newStats = stats.map(indent(_, indentation + 2)).mkString("\n", "\n", "\n" + " " * indentation)
      List(Patch.addLeft(brace, newStats))
    } else {
      // after the comments, if there is nothing else in the file
      val after = sourceTokens(pkg).dropWhile(_.start < pkg.ref.pos.end).filterNot(_.text.trim.isEmpty).toList
      val last = if (after.forall(_.is[Token.Comment])) after.lastOption else None
      val newStats = stats.map(_.syntax).mkString("\n\n", "\n", "")
      List(Patch.addRight(last.getOrElse(pkg.ref.tokens.last), newStats))
    }

  /** Text between the start of the line and the token */
  private def lineBefore(token: Token): String =
    token.input.text.take(token.start).reverse.takeWhile(_ != '\n').reverse

  /** Adds the stats before the closing brace. A block without braces is an empty `case` body, see [[patchCases]]. */
  private def fillEmptyBlock(block: Term.Block, stats: List[Stat]): List[Patch] =
    block.tokens.lastOption.filter(t => stats.nonEmpty && t.is[Token.RightBrace]).toList.map { brace =>
      val beforeBrace = lineBefore(brace)
      val indentation = beforeBrace.takeWhile(_ == ' ').length
      val newStats = stats.map(s => indent(s, indentation + 2)).mkString("\n")
      // the brace can already be on its own line
      val newText = if (beforeBrace.length == indentation) newStats.drop(indentation) else "\n" + newStats
      Patch.addLeft(brace, newText + "\n" + " " * indentation)
    }

  private def mergeForTerm(original: Term.For, generated: Term.For): Term.For = {
    val mergedEnums = mergeEnumerators(original.enums, generated.enums)
    val mergedBody = mergeForBodyTerm(original.body, generated.body)
    original.copy(enums = mergedEnums, body = mergedBody)
  }

  private def mergeForYieldTerm(original: Term.ForYield, generated: Term.ForYield): Term.ForYield = {
    val mergedEnums = mergeEnumerators(original.enums, generated.enums)
    val mergedBody = mergeForBodyTerm(original.body, generated.body)
    original.copy(enums = mergedEnums, body = mergedBody)
  }

  private def mergeForBodyTerm(original: Term, generated: Term): Term =
    (original, generated) match {
      case (o: Term.For, g: Term.For) =>
        mergeForTerm(o, g)
      case (o: Term.ForYield, g: Term.ForYield) =>
        mergeForYieldTerm(o, g)
      case (o: Term.Block, g: Term.Block) =>
        // Unwrap single-statement blocks containing for-comprehensions (e.g. yield { for { ... } yield expr })
        (o.stats.headOption, g.stats.headOption) match {
          case (Some(os: Term), Some(gs: Term)) if o.stats.size == 1 && g.stats.size == 1 =>
            val merged = mergeForBodyTerm(os, gs)
            Term.Block(List(merged))
          case _ =>
            // Multi-statement blocks: preserve user expression
            original
        }
      case _ =>
        // preserve existing user expression by default
        original
    }

  private def mergeEnumerators(originalEnums: List[Enumerator], generatedEnums: List[Enumerator]): List[Enumerator] = {
    // the same qualifier can be there more than once, e.g. `_ <- step(1); _ <- step(2)`, so they are paired in order
    def withKeys(enums: List[Enumerator]): List[((String, Int), Enumerator)] = {
      val keys = enums.map(enumeratorMergeKey)
      keys.zipWithIndex.map { case (key, i) => key -> keys.take(i).count(_ == key) }.zip(enums)
    }
    val originalWithKeys = withKeys(originalEnums)
    val generatedWithKeys = withKeys(generatedEnums)
    val generatedByKey = generatedWithKeys.toMap
    val mergedExisting = originalWithKeys.map { case (key, qualifier) => generatedByKey.getOrElse(key, qualifier) }
    val replacedKeys = originalWithKeys.map(_._1).toSet.intersect(generatedByKey.keySet)
    val existingBindings = originalEnums.flatMap(enumeratorBindingKey).toSet
    val newGenerated = generatedWithKeys.filterNot { case (key, qualifier) =>
      // A changed callee can be the user's implementation of a scaffold qualifier.
      // Keep it rather than appending a second qualifier for the same binding.
      replacedKeys.contains(key) || enumeratorBindingKey(qualifier).exists(existingBindings)
    }.map(_._2)
    mergedExisting ++ newGenerated
  }

  private def enumeratorBindingKey(qualifier: Enumerator): Option[(String, List[String])] = {
    val bindingPattern = qualifier match {
      case Enumerator.Generator(pat, _) => Some("gen" -> pat)
      case Enumerator.Val(pat, _)       => Some("val" -> pat)
      case _                            => None
    }
    bindingPattern.flatMap { case (kind, pat) =>
      val names = pat.collect { case name: Pat.Var => name.name.value }
      Option.when(names.nonEmpty)(kind -> names)
    }
  }

  private def enumeratorMergeKey(qualifier: Enumerator): String = qualifier match {
    // Prefixes separate enumerator kinds to avoid key collisions across types.
    case Enumerator.Generator(pat, rhs) =>
      s"gen:${pat.structure}:${termShape(rhs)}"
    case Enumerator.Val(pat, rhs) =>
      s"val:${pat.structure}:${termShape(rhs)}"
    case Enumerator.Guard(cond) =>
      s"guard:${termShape(cond)}"
    case other =>
      s"${other.productPrefix}:${other.structure}"
  }

  private def termShape(term: Term): String = term match {
    case Term.Apply(fun, _) =>
      s"apply(${termShape(fun)})"
    case Term.ApplyType(fun, _) =>
      s"applyType(${termShape(fun)})"
    case Term.Select(qual, name) =>
      s"select(${termShape(qual)}.${name.value})"
    case Term.Name(name) =>
      s"name($name)"
    case Term.This(qual) =>
      s"this(${qual.value})"
    case Term.Super(thisp, superp) =>
      s"super(${thisp.value}.${superp.value})"
    case Term.Tuple(values) =>
      s"tupleArity=${values.size}"
    case Term.Block(stats) =>
      s"blockArity=${stats.size}"
    case other =>
      other.productPrefix
  }

  private def defParamClauses(d: Defn.Def): List[Term.ParamClause] =
    d.paramClauseGroups.flatMap(_.paramClauses)

  /** Source text without whitespace. Unlike `structure`, it is the same for a parsed tree and a quasiquoted one. */
  private def normalizedSyntax(tree: Tree): String =
    tree.syntax.replaceAll("\\s+", "")

  /** Name and param types, to tell overloads apart. Built from the trees, not tokens: the token positions of a
    * quasiquoted def and of its body are relative to each one, so they can't be compared.
    */
  private def defSignatureKey(d: Defn.Def): String =
    d.name.value + paramTypesKey(defParamClauses(d))

  private def paramTypesKey(paramClauses: List[Term.ParamClause]): String =
    paramClauses
      .map(_.values.map(p => p.decltpe.map(normalizedSyntax).getOrElse("")).mkString("(", ",", ")"))
      .mkString

  /** Patches the param clauses and the return type of `d1` to those of `d2`, or None when the clauses differ in number.
    */
  private def signaturePatches(d1: Defn.Def, d2: Defn.Def): Option[List[Patch]] = {
    val clauses1 = defParamClauses(d1)
    val clauses2 = defParamClauses(d2)
    Option.when(clauses1.size == clauses2.size) {
      val returnTypePatches = (d1.decltpe, d2.decltpe) match {
        case (Some(tpe1), Some(tpe2)) if normalizedSyntax(tpe1) != normalizedSyntax(tpe2) =>
          List(Patch.replaceTree(tpe1, tpe2.syntax))
        case _ => List.empty
      }
      patchParamClauseGroups(d1.paramClauseGroups, d2.paramClauseGroups) ++ returnTypePatches
    }
  }

  private def patchParamClauseGroups(
      original: List[Member.ParamClauseGroup],
      generated: List[Member.ParamClauseGroup]
  ): List[Patch] = {
    val clauses1 = original.flatMap(_.paramClauses)
    val clauses2 = generated.flatMap(_.paramClauses)
    val originalParams = clauses1.flatMap(_.values)
    def annots(clause: Term.ParamClause): List[List[String]] =
      clause.values.map(_.mods.filter(_.is[Mod.Annot]).map(_.structure))
    val clausePatches = clauses1.zip(clauses2).flatMap { case (clause1, generatedClause) =>
      val clause2 = mergeParamAnnots(originalParams, generatedClause)
      // whitespace in annotation arguments is significant
      val isChanged = normalizedSyntax(clause1) != normalizedSyntax(clause2) || annots(clause1) != annots(clause2)
      Option.when(isChanged)(Patch.replaceTree(clause1, clause2.syntax))
    }
    val typeParamPatches = original.zip(generated).flatMap { case (group1, group2) =>
      patchTypeParamAnnots(group1.tparamClause, group2.tparamClause)
    }
    typeParamPatches ++ clausePatches
  }

  private def toUniqueMap[T <: Tree](
      values: List[T],
      key: T => String,
      elementDescription: String
  ): Map[String, T] = {
    val grouped = values.groupBy(key)
    val ambiguousKeys = grouped.collect { case (k, v) if v.size > 1 => k }.toList.sorted
    if (ambiguousKeys.nonEmpty) {
      val details = ambiguousKeys.map { k =>
        val examples =
          grouped(k).take(2).map(_.syntax.take(MaxDiagnosticSyntaxLength)).mkString(" | ")
        s"$k => $examples"
      }
      throw new IllegalArgumentException(
        s"[regenesca] Ambiguous merge keys for $elementDescription: ${details.mkString("; ")}"
      )
    }
    grouped.collect { case (k, v) if v.size == 1 => k -> v.head }.toMap
  }

  private def fillEmptyCase(original: Case, generated: Case): List[Patch] = {
    val stats = generated.body match {
      case block: Term.Block => block.stats
      case term              => List(term)
    }
    val newStats = stats.map(s => "\n" + indent(s, original.pos.startColumn + 2)).mkString
    original.tokens.findLast(_.is[Token.RightArrow]).filter(_ => stats.nonEmpty).map(Patch.addRight(_, newStats)).toList
  }

  private def patchCases(
      origSourceLastToken: Token,
      hasBody: Boolean,
      originalCases: List[Case],
      overwritingCases: List[Case]
  )(implicit keepMarkers: KeepMarkers): List[Patch] = {
    val pairs = pairCases(originalCases, overwritingCases)
    val overwritePatches: List[Patch] = originalCases.flatMap { c1 =>
      pairs.get(c1) match {
        case Some(c2) =>
          if (keepMarkers.isKept(c1)) List.empty
          else if (c1.body.tokens.isEmpty) fillEmptyCase(c1, c2)
          else
            (c1.body, c2.body) match {
              // a case doesn't need braces
              case (body1: Term.Apply, body2: Term.Block) =>
                mergeBlockTerms(origSourceLastToken, hasBody, Term.Block(List(body1)), body2)
              case (body1, body2) =>
                patchTerms(origSourceLastToken, hasBody, body1, body2)
            }
        case None =>
          List.empty
      }
    }
    val originalsByGenerated = pairs.map(_.swap)
    // nothing after it can be reached
    val catchAll = originalCases.lastOption.filter(c => c.cond.isEmpty && (c.pat.is[Pat.Wildcard] || c.pat.is[Pat.Var]))
    val newCases = overwritingCases.filterNot(originalsByGenerated.contains)
    overwritePatches ++ newCases.map { c =>
      nextInOrder(overwritingCases, c)(originalsByGenerated.get).orElse(catchAll) match {
        case Some(next) => addBefore(next, c)
        case None =>
          Patch.addRight(endOfLine(originalCases.last), "\n" + indent(c, originalCases.last.pos.startColumn))
      }
    }
  }

  /** Original cases with the generated ones: by pattern and guard, the remaining ones by pattern, in order. */
  private def pairCases(originals: List[Case], generateds: List[Case]): Map[Case, Case] = {
    def pairBy(originals: List[Case], generateds: List[Case])(key: Case => String): Map[Case, Case] = {
      val generatedByKey = generateds.groupBy(key)
      originals.groupBy(key).toList.flatMap { case (k, cases) => cases.zip(generatedByKey.getOrElse(k, Nil)) }.toMap
    }
    val same = pairBy(originals, generateds)(c => c.pat.structure + c.cond.map(_.structure))
    val used = same.values.toSet
    same ++ pairBy(originals.filterNot(same.contains), generateds.filterNot(used))(_.pat.structure)
  }
}

object SourceMerger {
  def apply(
      mergeDefBodies: Boolean = true,
      forComprehensionMergeStrategy: ForComprehensionMergeStrategy =
        ForComprehensionMergeStrategy.PreserveUserExpressions,
      defMatchStrategy: DefMatchStrategy = DefMatchStrategy.BySignatureOrName
  )(implicit dialect: Dialect): SourceMerger =
    new SourceMerger(mergeDefBodies, forComprehensionMergeStrategy, defMatchStrategy)

  // binary compatibility with 0.10.x
  def apply(mergeDefBodies: Boolean, forComprehensionMergeStrategy: ForComprehensionMergeStrategy)(implicit
      dialect: Dialect
  ): SourceMerger =
    new SourceMerger(mergeDefBodies, forComprehensionMergeStrategy)
}
