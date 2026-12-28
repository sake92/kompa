package ba.sake.kompa

import org.scalacheck.{Gen, Prop}
import scala.meta._
import scala.meta.dialects.Scala34

class KompaProps extends munit.ScalaCheckSuite {

  private case class Field(name: String, tpe: String, default: String) {
    def required = s"$name: $tpe"
    def optional = s"$name: $tpe = $default"
  }

  private val names =
    List("a", "b", "name", "x1", "copy2", "value", "URL", "`type`", "`my field`", "snake_case", "`with`", "P")
  private val types =
    List("Int" -> "0", "String" -> "\"\"", "Option[P]" -> "None", "List[(Int, String)]" -> "Nil", "Int => Int" -> "identity")

  private val genFields: Gen[List[Field]] = for {
    n <- Gen.choose(1, 6)
    ns <- Gen.pick(n, names)
    ts <- Gen.listOfN(n, Gen.oneOf(types))
  } yield ns.toList.zip(ts).map { case (name, (tpe, default)) => Field(name, tpe, default) }

  /** Released versions: how many fields each one has. */
  private val genEvolution: Gen[(List[Field], List[Int], Boolean, String)] = for {
    fields <- genFields
    sizes <- Gen.someOf(1 to fields.size).map(s => (s.toList :+ fields.size).distinct.sorted)
    braceless <- Gen.oneOf(true, false)
    around <- Gen.oneOf("", "object Other { def   x = for (a <- b) yield a }\n", "import x.{y, given}\n")
  } yield (fields, sizes, braceless, around)

  private def header(fields: List[Field], oldest: Int) =
    "case class P private (" + fields.zipWithIndex
      .map { case (f, i) => if (i < oldest) f.required else f.optional }.mkString(", ") + ")"

  private def applyArities(source: String): List[Int] = source.parse[Source].get.collect {
    case d: Defn.Def if d.name.value == "apply" => d.paramClauses.flatMap(_.values).size
  }.sorted

  private def defs(source: String): Set[String] = source.parse[Source].get.collect { case d: Defn.Def => d.structure }.toSet

  property("every released version stays, and a second run changes nothing") {
    Prop.forAllNoShrink(genEvolution) { case (fields, sizes, braceless, around) =>
      val body = if (braceless) ":\n  def mine = 1\n" else " {\n  def mine = 1\n}\n"
      val start = s"package a\n$around\n// kompa: data\n${header(fields.take(sizes.head), sizes.head)}$body"
      val released = sizes.tail.scanLeft(Kompa.generate(start)) { (previous, size) =>
        val oldHeader = previous.linesIterator.find(_.startsWith("case class P private")).get
        val tail = oldHeader.substring(oldHeader.lastIndexOf(")") + 1)
        Kompa.generate(previous.replace(oldHeader, header(fields.take(size), sizes.head) + tail))
      }
      released.foreach(r => assertEquals(Kompa.generate(r), r, "second run"))
      released.sliding(2).foreach {
        case List(older, newer) => assert(defs(older).subsetOf(defs(newer)), s"lost a def:\n$older\n---\n$newer")
        case _                  =>
      }
      assertEquals(applyArities(released.last), sizes, released.last)
      assert(released.last.contains(around), "code around it changed")
    }
  }
}
