package ba.sake.kompa

import scala.meta._
import scala.meta.dialects.Scala34

private[kompa] final case class Field(name: String, tpe: Type, isPublic: Boolean, hasDefault: Boolean, start: Int) {
  def term: String = Term.Name(name).syntax
  def witherName: String = "with" + name.capitalize
  def param: String = s"$term: ${tpe.syntax}"
}

/** A member Kompa generates. */
private[kompa] final case class GeneratedDef(text: String, docOf: Option[Field] = None) {
  val defn: Defn.Def = text.parse[Stat].get.asInstanceOf[Defn.Def]
}

/** The code of a data class. Every method takes the fields to use, so that it can also tell what Kompa generated for an
  * older version of the class.
  */
private[kompa] final class DataClass(cls: Defn.Class, val fields: List[Field], optionWithers: Boolean) {
  private val MaxLineLength = 100

  val name: String = cls.name.value
  private val typeParams = cls.tparamClause.values
  private val typeParamsText = if (typeParams.isEmpty) "" else typeParams.map(_.syntax).mkString("[", ", ", "]")
  private def typeArgs(arg: Type.Param => String): String =
    if (typeParams.isEmpty) "" else typeParams.map(arg).mkString("[", ", ", "]")
  private val tpe = cls.name.syntax + typeArgs(_.name.syntax)
  private val anyTpe = cls.name.syntax + typeArgs(_ => "?")

  def required: List[Field] = fields.filterNot(_.hasDefault)

  def withers: List[GeneratedDef] = fields.filter(_.isPublic).flatMap { f =>
    val wither = Term.Name(f.witherName).syntax
    def wrap(signature: String, body: String) =
      if (signature.length + body.length < MaxLineLength) s"$signature $body" else s"$signature\n  $body"
    val main = GeneratedDef(wrap(s"def $wither(${f.param}): $tpe =", s"copy(${f.term} = ${f.term})"), Some(f))
    val some = DataClass.optionArg(f.tpe).filter(arg => optionWithers && DataClass.optionArg(arg).isEmpty).map { arg =>
      GeneratedDef(
        wrap(s"def $wither(${f.term}: ${arg.syntax}): $tpe =", s"copy(${f.term} = Some(${f.term}))"),
        Some(f)
      )
    }
    main :: some.toList
  }

  /** With named arguments, so that it stays correct when the fields are reordered. */
  def apply: GeneratedDef = {
    val args = required.map(f => s"${f.term} = ${f.term}")
    GeneratedDef(s"def apply$typeParamsText${list(required.map(_.param))}: $tpe = new $tpe${list(args)}")
  }

  def copy(fields: List[Field]): GeneratedDef = {
    val params = fields.map(f => s"${f.param} = ${f.term}")
    GeneratedDef(s"private def copy${list(params)}: $tpe = new $tpe${list(fields.map(_.term))}")
  }

  def equalsDef(names: List[String]): GeneratedDef = {
    val comparisons = names.map(Term.Name(_).syntax).map(n => s"this.$n == that.$n")
    val oneLine = comparisons.mkString(" && ")
    val condition =
      if (comparisons.isEmpty) " true"
      else if (oneLine.length + anyTpe.length <= MaxLineLength - 24) " " + oneLine
      else comparisons.mkString("\n    ", " &&\n    ", "")
    // nothing to compare, so `that` would be unused
    val pattern = if (comparisons.isEmpty) "_" else "that"
    GeneratedDef(
      s"""override def equals(other: Any): Boolean = other match {
         |  case $pattern: $anyTpe =>$condition
         |  case _ => false
         |}""".stripMargin
    )
  }

  def hashCodeDef(names: List[String]): GeneratedDef =
    GeneratedDef(s"override def hashCode(): Int = Seq[Any]${list(names.map(Term.Name(_).syntax))}.hashCode()")

  def toStringDef(names: List[String]): GeneratedDef = {
    val parts = names.map { n =>
      val label = n.replace("\\", "\\\\").replace("$", "$$").replace("\"", "'")
      val isPlain = n.matches("[A-Za-z][A-Za-z0-9]*") && Term.Name(n).syntax == n
      s"$label = $$${if (isPlain) n else s"{${Term.Name(n).syntax}}"}"
    }
    GeneratedDef(s"""override def toString(): String = s"$name(${parts.mkString(", ")})"""")
  }

  /** On one line if it is short enough, or one per line. */
  private def list(items: List[String]): String = {
    val oneLine = items.mkString("(", ", ", ")")
    if (oneLine.length <= MaxLineLength - 40) oneLine else items.mkString("(\n  ", ",\n  ", "\n)")
  }
}

private[kompa] object DataClass {

  /** `T` of an `Option[T]` */
  def optionArg(tpe: Type): Option[Type] = tpe match {
    case Type.Apply.After_4_6_0(Type.Name("Option"), args) => args.values.headOption
    case _                                                 => None
  }
}
