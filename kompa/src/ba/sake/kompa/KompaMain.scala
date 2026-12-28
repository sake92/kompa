package ba.sake.kompa

import java.nio.file.{Files, Path, Paths}
import scala.jdk.CollectionConverters._
import scala.util.Using

object KompaMain {

  private val Usage =
    """Usage: kompa [--check] <file or folder>...
      |
      |Adds withers and apply overloads to case classes marked with '// kompa: data'.
      |  --check   write nothing, exit with 1 if some file is out of date""".stripMargin

  def main(args: Array[String]): Unit = sys.exit(run(args.toList))

  /** @return exit code: 0 ok, 1 out of date (--check) or failed, 2 bad usage */
  def run(args: List[String]): Int = {
    val (flags, paths) = args.partition(_.startsWith("-"))
    if (flags.contains("--help")) { println(Usage); 0 }
    else if (paths.isEmpty || flags.exists(_ != "--check")) { Console.err.println(Usage); 2 }
    else paths.map(Paths.get(_)).find(!Files.exists(_)) match {
      case Some(missing) => Console.err.println(s"No such file or folder: $missing"); 2
      case None          => process(paths.map(Paths.get(_)), check = flags.contains("--check"))
    }
  }

  private def process(paths: List[Path], check: Boolean): Int = {
    val results = paths.flatMap(scalaFiles).map { file =>
      val text = Files.readString(file)
      try file -> Right(text -> Kompa.generate(text))
      catch { case e @ (_: KompaException | _: IllegalArgumentException) => file -> Left(e.getMessage) }
    }
    val errors = results.collect { case (file, Left(error)) => s"$file: $error" }
    val changed = results.collect { case (file, Right((before, after))) if before != after => file -> after }
    if (errors.nonEmpty) { errors.foreach(Console.err.println(_)); 1 } // nothing is written
    else if (check) { changed.foreach { case (file, _) => println(s"out of date: $file") }; if (changed.isEmpty) 0 else 1 }
    else { changed.foreach { case (file, after) => Files.writeString(file, after); println(s"updated: $file") }; 0 }
  }

  private def scalaFiles(path: Path): List[Path] =
    if (Files.isDirectory(path))
      Using.resource(Files.walk(path))(_.iterator.asScala.filter(p => p.toString.endsWith(".scala") && Files.isRegularFile(p)).toList.sorted)
    else List(path)
}
