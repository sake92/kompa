package ba.sake.kompa

import scala.meta._

/** A `kompa: data` line in a comment (`//` or Scaladoc) above a class. */
private[kompa] final case class Marker(line: Int, codeStart: Int, optionWithers: Boolean)

private[kompa] object Markers {
  private val Prefix = "kompa:"
  private val Data = "data"
  private val OptionWithers = "optionWithers"

  def mayHaveAny(text: String): Boolean = text.contains(Prefix)

  /** @return error messages, or markers */
  def find(source: Source): (List[String], List[Marker]) = {
    val tokens = codeAndComments(source)
    val found = tokens.zipWithIndex.toList.flatMap {
      case (comment: Token.Comment, i) =>
        val codeStart = tokens.drop(i + 1).find(!_.is[Token.Comment]).fold(-1)(_.start)
        commentLines(comment).zipWithIndex.collect {
          case (text, offset) if text.startsWith(Prefix) =>
            val line = comment.pos.startLine + offset
            text.stripPrefix(Prefix).trim.split("\\s+").toList match {
              case List(Data)                => Right(Marker(line, codeStart, optionWithers = false))
              case List(Data, OptionWithers) => Right(Marker(line, codeStart, optionWithers = true))
              case other =>
                Left(
                  s"line ${line + 1}: unknown directive '${other.mkString(" ")}', " +
                    s"expected '$Prefix $Data' or '$Prefix $Data $OptionWithers'"
                )
            }
        }
      case _ => Nil
    }
    found.partitionMap(identity)
  }

  /** The Scaladoc right before some code, as it is written. */
  def scaladocBefore(source: Source, codeStart: Int): Option[String] =
    commentsBefore(source, codeStart).lastOption.map(_.text).filter(_.startsWith("/**"))

  def hasRegenescaKeep(source: Source, codeStart: Int): Boolean =
    commentsBefore(source, codeStart).exists(commentLines(_).exists(_.startsWith("regenesca:")))

  private def commentsBefore(source: Source, codeStart: Int): List[Token.Comment] = {
    val before = codeAndComments(source).takeWhile(_.start < codeStart)
    before.reverseIterator.takeWhile(_.is[Token.Comment]).collect { case c: Token.Comment => c }.toList.reverse
  }

  // without whitespace and the empty tokens (e.g. begin of file)
  private def codeAndComments(source: Source): Vector[Token] =
    source.tokens.iterator.filter(_.text.trim.nonEmpty).toVector

  private def commentLines(comment: Token.Comment): List[String] =
    comment.value.linesIterator.map(_.trim.dropWhile(_ == '*').trim).toList
}
