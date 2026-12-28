package ba.sake.kompa

import org.scalacheck.{Gen, Prop}
import scala.meta._
import scala.meta.dialects.Scala34

class KompaProps extends munit.ScalaCheckSuite {

  private case class Param(name: String, tpe: String, default: String, isRequired: Boolean) {
    def code = s"val $name: $tpe" + (if (isRequired) "" else s" = $default")
  }

  private val names =
    List("a", "b", "name", "x1", "that", "other", "value", "URL", "`type`", "`my field`", "snake_case", "`with`", "P")
  private val types =
    List(
      "Int" -> "0",
      "String" -> "\"\"",
      "Option[P]" -> "None",
      "List[(Int, String)]" -> "Nil",
      "Int => Int" -> "identity"
    )

  /** Released versions. New fields go anywhere. */
  private val genVersions: Gen[List[List[Param]]] = for {
    n <- Gen.choose(1, 8)
    ns <- Gen.pick(n, names)
    ts <- Gen.listOfN(n, Gen.oneOf(types))
    requiredCount <- Gen.choose(0, n)
    params = ns.toList.zip(ts).zipWithIndex.map { case ((name, (tpe, default)), i) =>
      Param(name, tpe, default, isRequired = i < requiredCount)
    }
    sizes <- Gen.someOf(requiredCount to n).map(s => (s.toList :+ n).distinct.sorted)
    order <- Gen.pick(n, params)
  } yield sizes.map(size => order.toList.filter(params.take(size).contains))

  private def header(params: List[Param]) = s"final class P private (${params.map(_.code).mkString(", ")})"

  private def publicDefs(source: String): Set[String] = source
    .parse[Source]
    .get
    .collect {
      case d: Defn.Def if !d.mods.exists(m => m.is[Mod.Private] || m.is[Mod.Override]) => d.structure
    }
    .toSet

  private def privateDefs(source: String): List[String] = source
    .parse[Source]
    .get
    .collect {
      case d: Defn.Def if d.mods.exists(m => m.is[Mod.Private] || m.is[Mod.Override]) => d.structure
    }
    .sorted

  property("public methods stay, internals are the same as in a new class, and a second run changes nothing") {
    val gen = Gen.zip(
      genVersions,
      Gen.oneOf("", ":\n  def mine = 1\n", " {\n  def mine = 1\n}\n", " {}\n"),
      Gen.oneOf("", "object Other { def   x = for (a <- b) yield a }\n", "import x.{y, given}\n")
    )
    Prop.forAllNoShrink(gen) { case (versions, body, around) =>
      def fresh(params: List[Param]) = Kompa.generate(s"package a\n$around\n// kompa: data\n${header(params)}$body")
      val released = versions.tail.scanLeft(fresh(versions.head)) { (previous, params) =>
        val oldHeader = header(versions.find(v => previous.contains(header(v))).get)
        Kompa.generate(previous.replace(oldHeader, header(params)))
      }
      released.foreach(r => assertEquals(Kompa.generate(r), r, "second run"))
      released.zip(released.drop(1)).foreach { case (older, newer) =>
        assert(publicDefs(older).subsetOf(publicDefs(newer)), s"lost a def:\n$older\n---\n$newer")
      }
      released.zip(versions).foreach { case (evolved, params) =>
        assertEquals(publicDefs(evolved), publicDefs(fresh(params)), evolved)
        assertEquals(privateDefs(evolved), privateDefs(fresh(params)), evolved)
        assert(evolved.contains(around), "code around it changed")
      }
    }
  }
}
