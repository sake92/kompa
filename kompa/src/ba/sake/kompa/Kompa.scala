package ba.sake.kompa

import scala.meta._
import scala.meta.dialects.Scala34
import ba.sake.regenesca.{DefMatchStrategy, SourceMerger}

/** Writes the boilerplate of data classes that can get new fields without breaking binary compatibility.
  *
  * Members that callers use (withers and `apply`) are only added, never changed or removed. The private `copy` and
  * `equals`, `hashCode` and `toString` are updated when the fields change, unless they were edited by hand.
  */
object Kompa {

  // everything that exists is left out of the generated code, so this only adds
  private val merger = SourceMerger(defMatchStrategy = DefMatchStrategy.BySignature)

  /** @return
    *   the new source text; the same text if there is nothing to do
    * @throws KompaException
    *   if the text can't be parsed, or some class is not supported or was changed incompatibly
    */
  def generate(text: String): String =
    if (!Markers.mayHaveAny(text)) text
    else {
      val targets = findTargets(text)
      if (targets.isEmpty) text
      else {
        // after this only additions are left
        val updated = applyEdits(text, targets.flatMap(t => staleMembers(t) ++ newBodies(t) ++ newWithers(t)))
        val updatedTargets = findTargets(updated)
        val source = parse(updated)
        val generated = missingStats(source.stats, updatedTargets.map(t => t.cls.pos.start -> t).toMap)
        if (generated.isEmpty) updated
        else {
          val merged =
            try merger.merge(source, Source(generated))
            catch { case e: IllegalArgumentException => throw new KompaException(List(e.getMessage)) }
          val formatted = formatAdded(merged, updatedTargets)
          if (text.endsWith("\n") && !formatted.endsWith("\n")) formatted + "\n" else formatted
        }
      }
    }

  /** A marked class, with its companion if there is one. */
  private final class Target(
      val source: Source,
      val cls: Defn.Class,
      val clsEnd: Int,
      val companion: Option[Defn.Object],
      val data: DataClass
  ) {
    def members: List[Stat] = cls.templ.body.stats
    def companionMembers: List[Stat] = companion.toList.flatMap(_.templ.body.stats)

    def missingMembers: List[GeneratedDef] = {
      val signatures = members.collect { case d: Defn.Def => signature(d) }.toSet
      val names = memberNames(members)
      data.withers.filterNot(w => signatures(signature(w.defn))) ++
        ownedMembers(this).collect { case (name, member) if !names(name) => member }
    }

    def missingApply: Option[GeneratedDef] = {
      // a different order of the same fields would only be an ambiguous overload
      val required = data.required.map(f => f.name -> f.tpe.syntax).toSet
      val exists = companionMembers.exists {
        case d: Defn.Def if d.name.value == "apply" =>
          signature(d) == signature(data.apply.defn) ||
          ClassChecks.params(d).map(p => p.name.value -> p.decltpe.fold("")(_.syntax)).toSet == required
        case _ => false
      }
      Option.when(!exists)(data.apply)
    }
  }

  private def signature(d: Defn.Def): (String, List[String]) =
    d.name.value -> ClassChecks.params(d).map(_.decltpe.fold("")(_.syntax))

  private def memberNames(stats: List[Stat]): Set[String] = stats.flatMap {
    case d: Defn.Def => List(d.name.value)
    case v: Defn.Val => v.pats.collect { case Pat.Var(name) => name.value } // e.g. a cached hashCode
    case _           => Nil
  }.toSet

  /** Not a part of the API, so these change together with the fields. */
  private def ownedMembers(target: Target): List[(String, GeneratedDef)] = {
    val data = target.data
    val names = data.fields.map(_.name)
    // a private field can be a secret
    val publicNames = data.fields.filter(_.isPublic).map(_.name)
    val copy = Option.when(data.fields.nonEmpty)("copy" -> data.copy(data.fields))
    copy.toList ++ List(
      "equals" -> data.equalsDef(names),
      "hashCode" -> data.hashCodeDef(names),
      "toString" -> data.toStringDef(publicNames)
    )
  }

  private def parse(text: String): Source = text.parse[Source] match {
    case Parsed.Success(source) => source
    case e: Parsed.Error        => throw new KompaException(List(s"line ${e.pos.startLine + 1}: ${e.message}"))
  }

  private def findTargets(text: String): List[Target] = {
    val source = parse(text)
    val (directiveErrors, markers) = Markers.find(source)
    val classes = classesIn(source.stats)
    val results = markers.map { marker =>
      classes.find(_._1.pos.start == marker.codeStart) match {
        case None =>
          Left(List(s"line ${marker.line + 1}: 'kompa: data' must be above a class at top level or in an object"))
        case Some((cls, clsEnd, companion)) =>
          val result = ClassChecks.fields(cls).flatMap { fields =>
            val data = new DataClass(cls, fields, marker.optionWithers)
            val target = new Target(source, cls, clsEnd, companion, data)
            val errors = ClassChecks.historyErrors(data, target.members, target.companionMembers) ++ copyErrors(target)
            if (errors.isEmpty) Right(target) else Left(errors)
          }
          result.left.map(_.map(e => s"line ${cls.name.pos.startLine + 1}: ${cls.name.value}: $e"))
      }
    }
    val errors = directiveErrors ++ results.flatMap(_.left.toSeq).flatten
    if (errors.nonEmpty) throw new KompaException(errors)
    results.flatMap(_.toSeq)
  }

  /** With the end (after the `end` marker) and the companion. */
  private def classesIn(stats: List[Stat]): List[(Defn.Class, Int, Option[Defn.Object])] =
    stats.zip(stats.drop(1).map(Option(_)) :+ None).flatMap {
      case (p: Pkg, _)         => classesIn(p.body.stats)
      case (o: Pkg.Object, _)  => classesIn(o.templ.body.stats)
      case (o: Defn.Object, _) => classesIn(o.templ.body.stats)
      case (c: Defn.Class, next) =>
        val end = next.collect { case m: Term.EndMarker => m.pos.end }.getOrElse(c.pos.end)
        List((c, end, stats.collectFirst { case o: Defn.Object if o.name.value == c.name.value => o }))
      case _ => Nil
    }

  private def copyErrors(target: Target): List[String] =
    target.members.collect { case d: Defn.Def if d.name.value == "copy" => d }.flatMap { d =>
      val paramNames = ClassChecks.params(d).map(_.name.value).toSet
      if (!d.mods.exists(_.is[Mod.Private]))
        List("'copy' must be private, because its signature changes with every field")
      else if (!isGenerated(target, d))
        target.data.fields.filterNot(f => paramNames(f.name)).map(f => s"your own 'copy' has no param for '${f.name}'")
      else Nil
    }

  /** If it is the same as what Kompa generates for the fields that it uses. */
  private def isGenerated(target: Target, d: Defn.Def): Boolean = {
    val data = target.data
    val same = d.name.value match {
      case "copy" =>
        val params = ClassChecks.params(d)
        Option.when(params.forall(_.decltpe.nonEmpty)) {
          data.copy(params.map(p => Field(p.name.value, p.decltpe.get, isPublic = true, hasDefault = true, 0)))
        }
      case "equals" =>
        Some(data.equalsDef(d.body.collect { case Term.Select(Term.This(_), Term.Name(n)) => n }))
      case "hashCode" =>
        d.body match {
          case Term.Apply.After_4_6_0(Term.Select(Term.Apply.After_4_6_0(_, args), _), _) =>
            Some(data.hashCodeDef(args.values.collect { case Term.Name(n) => n }))
          case _ => None
        }
      case "toString" =>
        d.body match {
          case i: Term.Interpolate =>
            Some(data.toStringDef(i.args.collect {
              case Term.Name(n)                   => n
              case Term.Block(List(Term.Name(n))) => n
            }))
          case _ => None
        }
      case _ => None
    }
    same.exists(_.defn.structure == d.structure)
  }

  private final case class Edit(start: Int, end: Int, text: String)

  private def staleMembers(target: Target): List[Edit] = {
    val wanted = ownedMembers(target).toMap
    target.members.collect { case d: Defn.Def => d }.flatMap { d =>
      wanted.get(d.name.value).collect {
        case member
            if member.defn.structure != d.structure && isGenerated(target, d) &&
              !Markers.hasRegenescaKeep(target.source, d.pos.start) &&
              !Markers.hasRegenescaKeep(target.source, target.cls.pos.start) =>
          Edit(d.pos.start, d.pos.end, indent(member.text, d.pos.startColumn))
      }
    }
  }

  /** Only the containers and what is missing, so that the rest of the file is not merged at all. */
  private def missingStats(stats: List[Stat], targets: Map[Int, Target]): List[Stat] = stats.flatMap {
    case p: Pkg => nonEmpty(missingStats(p.body.stats, targets)).map(s => Pkg(p.ref, Pkg.Body(s)))
    case o: Pkg.Object =>
      nonEmpty(missingStats(o.templ.body.stats, targets)).map(s => q"package object ${o.name} { ..$s }")
    case o: Defn.Object => nonEmpty(missingStats(o.templ.body.stats, targets)).map(s => q"object ${o.name} { ..$s }")
    case c: Defn.Class  => targets.get(c.pos.start).toList.flatMap(missingStats(_))
    case _              => Nil
  }

  private def missingStats(target: Target): List[Stat] = {
    val cls = target.cls
    val cs = nonEmpty(target.missingMembers.map(_.defn)).map { members =>
      Defn.Class(cls.mods.filterNot(_.is[Mod.Annot]), cls.name, cls.tparamClause, cls.ctor, template"{ ..$members }")
    }
    val companion = target.missingApply.map(a => q"object ${Term.Name(cls.name.value)} { ..${List(a.defn)} }")
    cs.toList ++ companion
  }

  private def nonEmpty(stats: List[Stat]): Option[List[Stat]] = Option.when(stats.nonEmpty)(stats)

  /** Whole bodies of the class and its companion, when they have none: there is nothing to merge with. */
  private def newBodies(target: Target): List[Edit] = {
    val cls = target.cls
    val column = cls.pos.startColumn
    val text = target.source.pos.text
    def body(defs: List[GeneratedDef]): String = {
      val texts = defs.zipWithIndex.map { case (d, i) =>
        val withDoc = textWithDoc(target, d)
        val separator = if (i > 0 && withDoc.startsWith("/**")) "\n" else ""
        separator + indent("  " + withDoc, 2)
      }
      indent(texts.mkString("{\n", "\n", "\n}"), column).linesIterator.map(_.stripTrailing).mkString("\n")
    }
    // `{}` is replaced too, but not if it has comments
    def edit(tree: Tree, template: Template, defs: List[GeneratedDef]): Option[Edit] = {
      val templateText = template.pos.text
      val isEmpty = template.body.stats.isEmpty && templateText.filterNot(_.isWhitespace).matches("(\\{\\})?")
      val isKept = List(tree, cls).exists(t => Markers.hasRegenescaKeep(target.source, t.pos.start))
      Option.when(isEmpty && !isKept && defs.nonEmpty) {
        val start = tree.pos.end - (if (templateText.trim.isEmpty) 0 else templateText.trim.length)
        val space = if (text.charAt(start - 1).isWhitespace) "" else " "
        Edit(start, tree.pos.end, space + body(defs))
      }
    }
    val clsBody = edit(cls, cls.templ, target.missingMembers)
    val companion = target.companion match {
      case Some(o) => edit(o, o.templ, target.missingApply.toList)
      case None =>
        val at = afterComment(text, target.clsEnd)
        val newLine = "\n" + " " * column
        Some(Edit(at, at, s"\n${newLine}object ${cls.name.syntax} ${body(target.missingApply.toList)}"))
    }
    clsBody.toList ++ companion
  }

  /** New withers go next to the ones that exist, if there are any. */
  private def newWithers(target: Target): List[Edit] = {
    val missing = target.missingMembers.filter(_.docOf.nonEmpty)
    val isKept = Markers.hasRegenescaKeep(target.source, target.cls.pos.start)
    val fieldNames = target.data.fields.map(_.name)
    val existing = target.data.fields.zipWithIndex.flatMap { case (f, i) =>
      target.members.collect { case d: Defn.Def if d.name.value == f.witherName => i -> d }
    }
    if (existing.isEmpty || isKept) Nil
    else
      missing.map { wither =>
        val index = wither.docOf.fold(-1)(f => fieldNames.indexOf(f.name))
        val (_, previous) = existing.filter(_._1 <= index).lastOption.getOrElse(existing.last)
        val at = afterComment(target.source.pos.text, previous.pos.end)
        Edit(at, at, indent("\n" + textWithDoc(target, wither), previous.pos.startColumn))
      }
  }

  /** After a comment in the same line, if there is one. */
  private def afterComment(text: String, end: Int): Int = {
    val restOfLine = text.substring(end).takeWhile(_ != '\n').stripSuffix("\r")
    if (restOfLine.trim.startsWith("//")) end + restOfLine.length else end
  }

  /** With the Scaladoc of its field. */
  private def textWithDoc(target: Target, d: GeneratedDef): String = {
    val doc = d.docOf.flatMap(f => Markers.scaladocBefore(target.source, f.start)).map { text =>
      text.linesIterator.map(_.trim).map(l => if (l.startsWith("*")) s"  $l" else l).mkString("", "\n", "\n")
    }
    doc.getOrElse("") + d.text
  }

  /** The merger works with trees, so this puts back the line breaks, and copies Scaladocs of fields to their withers.
    */
  private def formatAdded(merged: String, before: List[Target]): String = {
    val edits = before.zip(findTargets(merged)).flatMap { case (oldTarget, newTarget) =>
      def format(added: List[GeneratedDef], stats: List[Stat]) = {
        val addedBySignature = added.map(m => signature(m.defn) -> m).toMap
        for {
          d <- stats.collect { case d: Defn.Def => d }
          member <- addedBySignature.get(signature(d))
        } yield {
          Edit(d.pos.start, d.pos.end, indent(textWithDoc(oldTarget, member), d.pos.startColumn))
        }
      }
      format(oldTarget.missingMembers, newTarget.members) ++
        format(oldTarget.missingApply.toList, newTarget.companionMembers)
    }
    applyEdits(merged, edits)
  }

  private def indent(text: String, column: Int): String = text.replace("\n", "\n" + " " * column)

  private def applyEdits(text: String, edits: List[Edit]): String =
    // edits at the same place stay in their order
    edits.reverse.sortBy(-_.start).foldLeft(text)((res, e) => res.substring(0, e.start) + e.text + res.substring(e.end))
}
