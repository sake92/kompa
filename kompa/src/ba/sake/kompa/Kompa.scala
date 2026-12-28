package ba.sake.kompa

import scala.meta._
import scala.meta.dialects.Scala34
import ba.sake.regenesca.{DefMatchStrategy, SourceMerger}

final class KompaException(message: String) extends RuntimeException(message)

/** Adds withers, `apply` overloads and a private `unapply` to case classes marked with `// kompa: data`.
  *
  * The `apply` overloads already in the companion are the history of the class: there is one for each older set of
  * fields, so they also tell which fields are new.
  */
object Kompa {

  private val Directive = "kompa:"
  private val DataDirective = "data"

  // a changed signature is a new overload, the old one must stay
  private val merger = SourceMerger(defMatchStrategy = DefMatchStrategy.BySignature)

  /** @return the new source text; the same text if there is nothing to do */
  def generate(text: String): String =
    if (!text.contains(Directive)) text
    else {
      val source = text.parse[Source].fold(e => throw new KompaException(e.toString), identity)
      val marked = markedLines(source)
      val generated = generateStats(source.stats, marked)
      val used = markedClasses(source, marked).map(_._2).toSet
      (marked -- used).toList.sorted.headOption.foreach { line =>
        fail(line, "'// kompa: data' must be directly above a case class at top level or in an object")
      }
      if (generated.isEmpty) text
      else {
        val merged = merger.merge(source, Source(generated))
        if (text.endsWith("\n") && !merged.endsWith("\n")) merged + "\n" else merged
      }
    }

  /** Lines with a `// kompa: data` comment. */
  private def markedLines(source: Source): Set[Int] =
    source.tokens.collect {
      case c: Token.Comment if c.value.trim.startsWith(Directive) =>
        val directive = c.value.trim.stripPrefix(Directive).trim
        if (directive != DataDirective)
          fail(c.pos.startLine, s"unknown directive '$directive', expected '$Directive $DataDirective'")
        c.pos.startLine
    }.toSet

  private def markedClasses(tree: Tree, marked: Set[Int]): List[(Defn.Class, Int)] = tree match {
    case s: Source     => s.stats.flatMap(markedClasses(_, marked))
    case p: Pkg        => p.stats.flatMap(markedClasses(_, marked))
    case o: Pkg.Object => o.templ.body.stats.flatMap(markedClasses(_, marked))
    case o: Defn.Object => o.templ.body.stats.flatMap(markedClasses(_, marked))
    case c: Defn.Class => markerOf(c, marked).map(c -> _).toList
    case _             => Nil
  }

  private def markerOf(cls: Defn.Class, marked: Set[Int]): Option[Int] =
    Some(cls.pos.startLine - 1).filter(marked)

  /** Only the containers and the marked classes, so that the rest of the file is not merged at all. */
  private def generateStats(stats: List[Stat], marked: Set[Int]): List[Stat] = stats.flatMap {
    case p: Pkg =>
      nonEmpty(generateStats(p.stats, marked)).map(s => Pkg(p.ref, s))
    case o: Pkg.Object =>
      nonEmpty(generateStats(o.templ.body.stats, marked)).map(s => q"package object ${o.name} { ..$s }")
    case o: Defn.Object =>
      nonEmpty(generateStats(o.templ.body.stats, marked)).map(s => q"object ${o.name} { ..$s }")
    case c: Defn.Class if markerOf(c, marked).nonEmpty =>
      val companion = stats.collectFirst { case o: Defn.Object if o.name.value == c.name.value => o }
      generateClass(c, companion)
    case _ => Nil
  }

  private def nonEmpty(stats: List[Stat]): Option[List[Stat]] = Option.when(stats.nonEmpty)(stats)

  private def generateClass(cls: Defn.Class, companion: Option[Defn.Object]): List[Stat] = {
    val params = validate(cls)
    checkHistory(cls, params, companion)

    val clsName = cls.name
    val typeParams = cls.tparamClause.values
    val typeArgs = typeParams.map(p => Type.Name(p.name.value))
    val clsType: Type = if (typeArgs.isEmpty) clsName else t"$clsName[..$typeArgs]"
    val objName = Term.Name(clsName.value)

    val withers = params.map { p =>
      val name = Term.Name(p.name.value)
      val wither = Term.Name(witherName(p))
      q"def $wither($name: ${p.decltpe.get}): $clsType = copy($name = $name)"
    }
    val applyParams = params.map(p => Term.Param(Nil, p.name, p.decltpe, None))
    val applyArgs = params.map(p => Term.Name(p.name.value))
    val apply = q"def apply[..$typeParams](..$applyParams): $clsType = new $clsType(..$applyArgs)"
    val unapply = q"private def unapply[..$typeParams](value: $clsType): $clsType = value"

    val header = Defn.Class(
      cls.mods.filterNot(_.is[Mod.Annot]),
      clsName,
      cls.tparamClause,
      cls.ctor,
      template"{ ..$withers }"
    )
    List(header, q"object $objName { ..${List(apply, unapply)} }")
  }

  private def witherName(param: Term.Param): String = "with" + param.name.value.capitalize

  private def validate(cls: Defn.Class): List[Term.Param] = {
    val line = cls.pos.startLine
    def failCls(message: String) = fail(line, s"${cls.name.value}: $message")
    if (!cls.mods.exists(_.is[Mod.Case])) failCls("must be a case class")
    if (!cls.ctor.mods.exists { case Mod.Private(Name.Anonymous()) => true; case _ => false })
      failCls(s"constructor must be private: 'case class ${cls.name.value} private (...)'")
    if (cls.tparamClause.values.exists(_.mods.exists(m => m.is[Mod.Covariant] || m.is[Mod.Contravariant])))
      failCls("type params with variance are not supported")
    if (cls.tparamClause.values.exists(p => p.bounds.context.nonEmpty))
      failCls("context bounds are not supported")
    cls.ctor.paramClauses.toList match {
      case List(clause) =>
        clause.values.foreach { p =>
          if (p.decltpe.exists(_.is[Type.Repeated])) failCls(s"varargs are not supported: ${p.name.value}")
        }
        clause.values.groupBy(witherName).foreach { case (wither, params) =>
          if (params.size > 1)
            failCls(s"fields ${params.map(_.name.value).mkString(" and ")} would have the same wither '$wither'")
        }
        clause.values
      case _ => failCls("must have exactly one param list")
    }
  }

  /** Fails if the change can't be binary compatible. */
  private def checkHistory(cls: Defn.Class, params: List[Term.Param], companion: Option[Defn.Object]): Unit = {
    def sig(p: Term.Param) = (p.name.value, p.decltpe.map(_.syntax).getOrElse(""))
    val current = params.map(sig)
    val versions = companion.toList.flatMap(_.templ.body.stats).collect {
      case d: Defn.Def if d.name.value == "apply" && isGeneratedApply(d, cls.name.value) =>
        d.paramClauses.flatMap(_.values).toList
    }
    versions.foreach { old =>
      val oldSig = old.map(sig)
      if (!current.startsWith(oldSig))
        fail(
          cls.pos.startLine,
          s"${cls.name.value}: fields can only be added at the end, " +
            s"but there was a version with (${oldSig.map { case (n, t) => s"$n: $t" }.mkString(", ")}). " +
            "If it was never released, delete its 'apply' and withers"
        )
    }
    versions.map(_.size).minOption.foreach { oldest =>
      params.drop(oldest).find(_.default.isEmpty).foreach { p =>
        fail(p.pos.startLine, s"${cls.name.value}: new field '${p.name.value}' must have a default value")
      }
    }
  }

  /** `def apply(a, b) = new P(a, b)`; other `apply`s are the user's own. */
  private def isGeneratedApply(d: Defn.Def, clsName: String): Boolean = d.body match {
    case Term.New(init) =>
      val names = d.paramClauses.flatMap(_.values).map(_.name.value).toList
      val args = init.argClauses.flatMap(_.values).map(_.syntax).toList
      val tpeName = init.tpe match {
        case Type.Apply.After_4_6_0(tpe, _) => tpe.syntax
        case tpe                            => tpe.syntax
      }
      tpeName == clsName && names == args
    case _ => false
  }

  private def fail(line: Int, message: String): Nothing =
    throw new KompaException(s"line ${line + 1}: $message")
}
