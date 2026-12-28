package ba.sake.regenesca

import scala.meta._

/** Definitions and cases of a source marked with `// regenesca: keep`, which must not be changed.
  *
  * @param comments
  *   marker comments, by start offset of the code right after them
  */
private[regenesca] class KeepMarkers private (comments: Map[Int, Token], val keptTrees: List[Tree]) {

  def isKept(tree: Tree): Boolean =
    commentOf(tree).isDefined

  def commentOf(tree: Tree): Option[Token] =
    // a block without braces starts at the same place as its first statement
    if (comments.isEmpty || tree.is[Term.Block]) None else comments.get(tree.pos.start)

  def containsRange(start: Int, end: Int): Boolean =
    keptTrees.exists(t => t.pos.start <= start && end <= t.pos.end)

  /** Fails if some of the kept code is not the same in the merged source. */
  def checkPreservedIn(merged: KeepMarkers): Unit = {
    val lost = keptTrees.map(_.pos.text).diff(merged.keptTrees.map(_.pos.text))
    lost.headOption.foreach { text =>
      KeepMarkers.fail(
        s"can't keep this code, because the definition around it is overwritten. Mark that definition instead: ${KeepMarkers
            .excerpt(text)}"
      )
    }
  }
}

private[regenesca] object KeepMarkers {
  private val Prefix = "regenesca:"
  private val MaxExcerptLength = 120

  def apply(source: Source): KeepMarkers = {
    // without whitespace and the empty tokens (e.g. begin of file)
    val tokens = source.tokens.filter(_.text.trim.nonEmpty).toVector
    val comments = tokens.zipWithIndex.collect {
      case (comment: Token.Comment, i) if directive(comment).isDefined =>
        val at = s"line ${comment.pos.startLine + 1}"
        directive(comment).filter(_ != "keep").foreach { unknown =>
          fail(s"unknown directive '$unknown' at $at, expected '$Prefix keep'")
        }
        if (i > 0 && tokens(i - 1).pos.endLine == comment.pos.startLine)
          fail(s"'$Prefix keep' at $at must be on its own line, above the code to keep")
        val nextStart = tokens.drop(i + 1).find(!_.is[Token.Comment]).map(_.start)
        val kept = nextStart.flatMap(keptTree(source, _)).getOrElse {
          fail(s"'$Prefix keep' at $at must be above a definition, a statement or a case")
        }
        (comment: Token) -> kept
    }
    new KeepMarkers(comments.map { case (comment, kept) => kept.pos.start -> comment }.toMap, comments.map(_._2).toList)
  }

  private def directive(comment: Token.Comment): Option[String] =
    comment.value.linesIterator
      .map(_.trim.dropWhile(_ == '*').trim)
      .collectFirst { case line if line.startsWith(Prefix) => line.drop(Prefix.length).trim }

  /** The biggest statement or case that starts there */
  private def keptTree(source: Source, start: Int): Option[Tree] =
    source
      .collect {
        case t: Stat if t.pos.start == start && isStatement(t) => t
        case t: Case if t.pos.start == start                   => t
      }
      .maxByOption(_.pos.end)

  /** Expressions are also `Stat`s, even the name of a param */
  private def isStatement(stat: Stat): Boolean = stat match {
    case _: Term.Block => false
    case term: Term =>
      term.parent.exists(p => p.is[Term.Block] || p.is[Template.Body] || p.is[Pkg.Body] || p.is[Source])
    case _ => true
  }

  private def excerpt(text: String): String =
    if (text.length > MaxExcerptLength) text.take(MaxExcerptLength) + "..." else text

  private def fail(message: String): Nothing =
    throw new IllegalArgumentException(s"[regenesca] $message")
}
