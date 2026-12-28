package ba.sake.kompa

import java.io.File
import java.nio.file.{Files, Path}
import scala.concurrent.{Await, ExecutionContext, Future}
import scala.concurrent.duration._
import scala.sys.process._
import com.typesafe.tools.mima.lib.MiMaLib

class Scala3CompatSuite extends KompaCompatSuite("3.3.6")
class Scala213CompatSuite extends KompaCompatSuite("2.13.18")

/** Compiles real versions of a class, and runs an old app against the new ones. Needs scala-cli. */
abstract class KompaCompatSuite(scalaVersion: String) extends munit.FunSuite {

  override def munitTimeout: Duration = 5.minutes

  private implicit val ec: ExecutionContext = ExecutionContext.global

  private val V1 =
    """package lib
      |// kompa: data
      |final class P private (val name: String, val age: Int, val tag: Option[String] = None)
      |// kompa: data
      |final class Box[A] private (val value: A)
      |""".stripMargin
  private val App =
    """package app
      |object Main {
      |  def main(args: Array[String]): Unit = {
      |    val p = lib.P("a", 1).withName("b").withAge(2).withTag(Some("t"))
      |    val same = lib.P("b", 2).withTag(Some("t"))
      |    println(s"${p.name} ${p.age} ${p.tag} ${p == same} ${p.hashCode == same.hashCode} ${p == same.withAge(3)}")
      |    println(lib.Box("x").withValue("y") == lib.Box("y"))
      |  }
      |}
      |""".stripMargin

  private def replace(source: String, old: String, by: String) = {
    assert(source.contains(old), source)
    source.replace(old, by)
  }

  private def scalaCli(args: String*): String = {
    val err = new StringBuilder
    val out = new StringBuilder
    val code =
      Process("scala-cli" +: args).!(ProcessLogger(l => out.append(l).append('\n'), l => err.append(l).append('\n')))
    assertEquals(code, 0, s"$out\n$err")
    out.toString.trim
  }

  /** @return jar */
  private def compile(dir: Path, source: String, classpath: Seq[Path] = Nil): Path = {
    Files.createDirectories(dir)
    val file = Files.writeString(dir.resolve("Main.scala"), source)
    val jar = dir.resolve("classes.jar")
    val jars = classpath.flatMap(p => Seq("--jar", p.toString))
    scalaCli(
      Seq("--power", "package", "--library", "--server=false", "-S", scalaVersion, "-f", "-o", jar.toString) ++
        jars :+ file.toString: _*
    )
    jar
  }

  test("an app compiled against v1 runs with newer versions, and MiMa agrees") {
    val tmp = Files.createTempDirectory("kompa-compat")
    val src1 = Kompa.generate(V1)
    // a field in the middle
    val src2 = Kompa.generate(replace(src1, "val age: Int,", "val email: Option[String] = None, val age: Int,"))
    // a required field becomes optional, and the fields are reordered
    val src3 = Kompa.generate(
      replace(
        src2,
        "val name: String, val email: Option[String] = None, val age: Int, val tag: Option[String] = None",
        "val age: Int = 0, val tags: List[String] = Nil, val tag: Option[String] = None, val name: String, val email: Option[String] = None"
      )
    )
    // what one would write without kompa
    val plain = "package lib\nfinal case class P(name: String, age: Int)\n"
    val plain2 = replace(plain, "age: Int", "age: Int, x: Int = 1")
    val sources = List("v1" -> src1, "v2" -> src2, "v3" -> src3, "plain1" -> plain, "plain2" -> plain2)
    val jars = Await
      .result(
        Future.sequence(sources.map { case (name, src) => Future(name -> compile(tmp.resolve(name), src)) }),
        4.minutes
      )
      .toMap
    val app = compile(tmp.resolve("app"), App, Seq(jars("v1")))
    val scalaLibs = scalaCli(
      "compile",
      "--server=false",
      "-S",
      scalaVersion,
      "--print-class-path",
      tmp.resolve("app/Main.scala").toString,
      "--jar",
      jars("v1").toString
    ).split(File.pathSeparator).filter(p => p.contains("scala") && p.endsWith(".jar")).toSeq

    Seq("v1", "v2", "v3").foreach { v =>
      val cp = (Seq(app, jars(v)).map(_.toString) ++ scalaLibs).mkString(File.pathSeparator)
      assertEquals(Seq("java", "-cp", cp, "app.Main").!!.trim, "b 2 Some(t) true true false\ntrue", v)
    }
    def problems(from: String, to: String) =
      new MiMaLib(scalaLibs.map(new File(_)))
        .collectProblems(jars(from).toFile, jars(to).toFile, Nil)
        .map(_.description("new"))
    assertEquals(problems("v1", "v2"), Nil)
    assertEquals(problems("v2", "v3"), Nil)
    assertEquals(problems("v1", "v3"), Nil)
    assert(problems("plain1", "plain2").nonEmpty, "MiMa must notice a plain case class change")
  }
}
