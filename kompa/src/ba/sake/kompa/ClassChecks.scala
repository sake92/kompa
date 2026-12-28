package ba.sake.kompa

import scala.meta._

/** Tells if a class can evolve, and if its last change was compatible. */
private[kompa] object ClassChecks {

  // members Kompa generates
  private val ReservedNames = Set("copy", "equals", "hashCode", "toString")

  /** @return errors, or the fields */
  def fields(cls: Defn.Class): Either[List[String], List[Field]] =
    cls.ctor.paramClauses.toList match {
      case List(clause) =>
        val errors = headerErrors(cls, clause.values) ++ clause.values.flatMap(fieldErrors)
        if (errors.nonEmpty) Left(errors)
        else {
          val fields = clause.values.map { p =>
            Field(p.name.value, p.decltpe.get, !p.mods.exists(isNonPublic), p.default.nonEmpty, p.pos.start)
          }
          val errors = nameErrors(fields)
          if (errors.isEmpty) Right(fields) else Left(errors)
        }
      case _ => Left(List("must have exactly one param list"))
    }

  private def headerErrors(cls: Defn.Class, params: List[Term.Param]): List[String] = {
    val isPrivate = cls.ctor.mods.exists { case Mod.Private(Name.Anonymous()) => true; case _ => false }
    val isFinalClass = cls.mods.exists(_.is[Mod.Final]) && !cls.mods.exists(_.is[Mod.Case])
    val typeParams = cls.tparamClause.values
    val header = Option.when(!isPrivate || !isFinalClass || !params.forall(_.mods.exists(_.is[Mod.ValParam]))) {
      val vals = params.map { p =>
        val mods = p.mods.filter(isNonPublic).map(_.syntax + " ").mkString
        val default = p.default.fold("")(d => s" = ${d.syntax}")
        s"${mods}val ${p.name.syntax}: ${p.decltpe.fold("?")(_.syntax)}$default"
      }
      val typeParamsText = if (typeParams.isEmpty) "" else typeParams.map(_.syntax).mkString("[", ", ", "]")
      s"must be a final class with a private constructor and vals (not a case class, those can't evolve): " +
        s"final class ${cls.name.syntax}$typeParamsText private (${vals.mkString(", ")})"
    }
    val variance = Option.when(typeParams.exists(_.mods.exists(m => m.is[Mod.Covariant] || m.is[Mod.Contravariant])))(
      "type params with variance are not supported"
    )
    val contextBounds = Option.when(typeParams.exists(_.bounds.context.nonEmpty))("context bounds are not supported")
    val higherKinded = Option.when(typeParams.exists(_.tparamClause.values.nonEmpty))(
      "higher-kinded type params are not supported"
    )
    List(header, variance, contextBounds, higherKinded).flatten
  }

  private def fieldErrors(p: Term.Param): List[String] =
    if (p.decltpe.exists(_.is[Type.Repeated])) List(s"varargs are not supported: '${p.name.value}'")
    else if (ReservedNames(p.name.value)) List(s"a field can't be named '${p.name.value}'")
    else Nil

  private def nameErrors(fields: List[Field]): List[String] = {
    val sameWithers = fields.groupBy(_.witherName).toList.collect {
      case (wither, same) if same.size > 1 =>
        s"fields ${same.map(f => s"'${f.name}'").mkString(" and ")} would have the same wither '$wither'"
    }
    val fieldNames = fields.map(_.name).toSet
    sameWithers ++ fields.map(_.witherName).filter(fieldNames).map(w => s"field '$w' has the same name as a wither")
  }

  private def isNonPublic(mod: Mod): Boolean = mod.is[Mod.Private] || mod.is[Mod.Protected]

  /** Withers and `apply`s already in the code tell how the class looked before. */
  def historyErrors(data: DataClass, members: List[Stat], companionMembers: List[Stat]): List[String] = {
    val byName = data.fields.map(f => f.name -> f).toMap

    def changed(where: String, param: Term.Param, toField: Type => String): Option[String] = {
      val name = param.name.value
      val before = param.decltpe.fold("")(toField)
      byName.get(name) match {
        case None =>
          Some(
            s"field '$name' is missing, but '$where' uses it. Put it back, or delete '$where' if it was never released"
          )
        case Some(f) if f.tpe.syntax != before =>
          Some(
            s"type of field '$name' was '$before' in '$where', and now it is '${f.tpe.syntax}'. " +
              s"Put it back and add a new field, or delete '$where' if it was never released"
          )
        case _ => None
      }
    }

    val witherErrors = members.flatMap {
      case d: Defn.Def =>
        (params(d), d.body) match {
          case (List(p), Term.Apply.After_4_6_0(Term.Name("copy"), args)) =>
            args.values match {
              case List(Term.Assign(Term.Name(n), value)) if n == p.name.value =>
                value match {
                  case Term.Name(`n`) => changed(d.name.value, p, _.syntax)
                  case Term.Apply.After_4_6_0(Term.Name("Some"), someArgs)
                      if someArgs.values.map(_.syntax) == List(p.name.syntax) =>
                    changed(d.name.value, p, t => s"Option[${t.syntax}]")
                  case _ => None
                }
              case _ => None
            }
          case _ => None
        }
      case _ => None
    }
    val applyErrors = companionMembers.collect { case d: Defn.Def if isPlainApply(d, data.name) => d }.flatMap { d =>
      val names = params(d).map(_.name.value)
      val where = s"apply(${names.mkString(", ")})"
      params(d).flatMap(changed(where, _, _.syntax)) ++ data.required.filterNot(f => names.contains(f.name)).map { f =>
        s"new field '${f.name}' must have a default value, because '$where' doesn't set it. " +
          s"If that 'apply' was never released, delete it"
      }
    }
    (witherErrors ++ applyErrors).distinct
  }

  def params(d: Defn.Def): List[Term.Param] = d.paramClauses.flatMap(_.values).toList

  /** `def apply(a, b) = new P(a = a, b = b)`; other `apply`s are the user's own. */
  private def isPlainApply(d: Defn.Def, clsName: String): Boolean = d.name.value == "apply" && (d.body match {
    case Term.New(init) =>
      val tpeName = init.tpe match {
        case Type.Apply.After_4_6_0(tpe, _) => tpe
        case tpe                            => tpe
      }
      val args = init.argClauses.flatMap(_.values).toList.map {
        case Term.Assign(Term.Name(name), Term.Name(value)) if name == value => Some(value)
        case Term.Name(value)                                                => Some(value)
        case _                                                               => None
      }
      tpeName.is[Type.Name] && tpeName.asInstanceOf[Type.Name].value == clsName &&
      args == params(d).map(p => Some(p.name.value))
    case _ => false
  })
}
