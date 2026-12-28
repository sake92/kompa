package ba.sake.kompa.cli

import java.io.IOException
import java.nio.charset.StandardCharsets.{ISO_8859_1, UTF_8}
import java.nio.file.{FileVisitResult, Files, Path, Paths, SimpleFileVisitor}
import java.nio.file.attribute.BasicFileAttributes
import scala.collection.mutable
import mainargs.{Flag, Leftover, ParserForMethods, arg, main}
import ba.sake.kompa.{Kompa, KompaException}

object KompaMain {

  private val Ok = 0
  private val Failed = 1
  private val BadUsage = 2

  @main(
    name = "kompa",
    doc = "Generates the code of data classes marked with a '// kompa: data' comment, in place. " +
      "Exits with 0 if all is well, 1 on errors (or files out of date, with --check), and 2 on bad usage."
  )
  def kompa(
      @arg(doc = "Write nothing, exit with 1 if some file is out of date")
      check: Flag,
      @arg(doc = "Scala files, or folders to search for them. Hidden folders and 'target' are skipped")
      paths: Leftover[String]
  ): Int = {
    val files = paths.value.map(Paths.get(_))
    files.find(!Files.exists(_)) match {
      case Some(option) if option.toString.startsWith("-") => badUsage(s"Unknown option: $option, see --help")
      case _ if files.isEmpty                              => badUsage("Missing files or folders, e.g. kompa src/")
      case Some(missing)                                   => badUsage(s"No such file or folder: $missing")
      case None => process(files.toList.flatMap(scalaFiles).distinct, check.value)
    }
  }

  def main(args: Array[String]): Unit = sys.exit(run(args.toSeq))

  /** @return exit code */
  private[cli] def run(args: Seq[String]): Int = {
    val parser = ParserForMethods(this)
    if (args.exists(Set("--help", "-h"))) { println(parser.helpText()); Ok }
    // mainargs takes everything after the first path as a path
    else
      parser.runEither(args.filter(_.startsWith("-")) ++ args.filterNot(_.startsWith("-"))) match {
        case Right(code: Int) => code
        case Right(other)     => sys.error(s"Unexpected result: $other")
        case Left(error)      => badUsage(error)
      }
  }

  private def badUsage(message: String): Int = { Console.err.println(message); BadUsage }

  private def process(files: List[Path], check: Boolean): Int = {
    val results = files.map(file => file -> generate(file))
    val errors = results.collect { case (file, Left(errors)) => errors.map(e => s"$file: $e") }.flatten
    val changed = results.collect { case (file, Right(Some(text))) => file -> text }
    if (errors.nonEmpty) {
      errors.foreach(Console.err.println(_))
      Console.err.println("Nothing was written")
      Failed
    } else if (check) {
      changed.foreach { case (file, _) => println(s"out of date: $file") }
      if (changed.isEmpty) Ok else Failed
    } else {
      changed.foreach { case (file, text) =>
        Files.write(file, text.getBytes(UTF_8))
        println(s"updated: $file")
      }
      Ok
    }
  }

  /** @return errors, or the new text if it is different */
  private def generate(file: Path): Either[List[String], Option[String]] =
    try {
      val bytes = Files.readAllBytes(file)
      // other files can be in any encoding
      if (!new String(bytes, ISO_8859_1).contains("kompa:")) Right(None)
      else {
        val text = Files.readString(file)
        Right(Some(Kompa.generate(text)).filter(_ != text))
      }
    } catch {
      case e: KompaException => Left(e.errors)
      case e: IOException    => Left(List(s"can't read it: $e"))
    }

  private def scalaFiles(path: Path): List[Path] =
    if (!Files.isDirectory(path)) List(path)
    else {
      val files = mutable.ListBuffer.empty[Path]
      Files.walkFileTree(
        path,
        new SimpleFileVisitor[Path] {
          override def preVisitDirectory(dir: Path, attrs: BasicFileAttributes): FileVisitResult = {
            val name = dir.getFileName.toString
            val isSkipped = dir != path && (name.startsWith(".") || name == "target")
            if (isSkipped) FileVisitResult.SKIP_SUBTREE else FileVisitResult.CONTINUE
          }
          override def visitFile(file: Path, attrs: BasicFileAttributes): FileVisitResult = {
            if (file.toString.endsWith(".scala") && attrs.isRegularFile) files += file
            FileVisitResult.CONTINUE
          }
        }
      )
      files.toList.sorted
    }
}
