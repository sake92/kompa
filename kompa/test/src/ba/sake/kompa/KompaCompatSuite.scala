package ba.sake.kompa

import java.io.File
import java.nio.file.{Files, Path}
import scala.concurrent.duration._
import scala.sys.process._
import com.typesafe.tools.mima.lib.MiMaLib

/** Compiles real versions of a class, and runs an old app against the new one. Needs scala-cli. */
class KompaCompatSuite extends munit.FunSuite {

  override def munitTimeout: Duration = 5.minutes

  private val V1 = "package lib\n// kompa: data\nfinal case class P private (name: String, age: Int)\n"
  private val App =
    """package app
      |@main def main() =
      |  val p = lib.P("a", 1).withName("b").withAge(2)
      |  println(s"${p.name} ${p.age} ${p == lib.P("b", 2)}")
      |""".stripMargin

  private def addField(source: String, field: String) = {
    val res = source.replaceFirst("(private \\([^)]*)\\)", "$1, " + java.util.regex.Matcher.quoteReplacement(field) + ")")
    assertNotEquals(res, source)
    res
  }

  /** @return folder with the classes */
  private def compile(dir: Path, source: String, classpath: Seq[Path] = Nil): Path = {
    Files.createDirectories(dir)
    Files.writeString(dir.resolve("Main.scala"), source)
    val classes = dir.resolve("classes.jar")
    val cp = classpath.flatMap(p => Seq("--jar", p.toString))
    val cmd = Seq("scala-cli", "--power", "package", "--library", "--server=false", "-S", "3.3.6", "-f", "-o", classes.toString) ++ cp :+
      dir.resolve("Main.scala").toString
    val out = new StringBuilder
    val code = Process(cmd).!(ProcessLogger(l => out.append(l).append('\n')))
    assertEquals(code, 0, s"$out\n$source")
    classes
  }

  test("an app compiled against v1 runs with v2 and v3, and MiMa agrees") {
    val tmp = Files.createTempDirectory("kompa-compat")
    val src1 = Kompa.generate(V1)
    val src2 = Kompa.generate(addField(src1, "email: Option[String] = None"))
    val src3 = Kompa.generate(addField(src2, "tags: List[String] = Nil"))
    // what one would write without kompa
    val plain = "package lib\nfinal case class P(name: String, age: Int)\n"
    import scala.concurrent.{Await, Future, ExecutionContext}
    implicit val ec: ExecutionContext = ExecutionContext.global
    val jars = Await.result(
      Future.sequence(
        List("v1" -> src1, "v2" -> src2, "v3" -> src3, "plain1" -> plain, "plain2" -> addField(plain.replace("P(", "P private ("), "x: Int = 1").replace("P private (", "P("))
          .map { case (name, src) => Future(name -> compile(tmp.resolve(name), src)) }
      ),
      4.minutes
    ).toMap
    val app = compile(tmp.resolve("app"), App, Seq(jars("v1")))
    val scalaLibs = Seq("scala-cli", "compile", "--server=false", "-S", "3.3.6", "--print-class-path", tmp.resolve("app/Main.scala").toString, "--jar", jars("v1").toString).!!.trim
      .split(File.pathSeparator).filter(_.contains("scala")).filter(_.endsWith(".jar")).toSeq
    Seq("v1", "v2", "v3").foreach { v =>
      val cp = (Seq(app, jars(v)).map(_.toString) ++ scalaLibs).mkString(File.pathSeparator)
      assertEquals(Seq("java", "-cp", cp, "app.main").!!.trim, "b 2 true", v)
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
