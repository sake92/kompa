package ba.sake.kompa.cli

import java.nio.charset.StandardCharsets.ISO_8859_1
import java.nio.file.{Files, Path}

class KompaMainSuite extends munit.FunSuite {

  private val Good = "// kompa: data\nfinal class P private (val a: Int)\n"
  private val Bad = "// kompa: data\ncase class P(a: Int)\n"

  private val tmp = FunFixture[Path](_ => Files.createTempDirectory("kompa-cli"), _ => ())

  private def write(dir: Path, name: String, text: String): Path = {
    val file = dir.resolve(name)
    Files.createDirectories(file.getParent)
    Files.writeString(file, text)
  }

  tmp.test("should update files, and check if they are up to date") { dir =>
    val file = write(dir, "a/P.scala", Good)
    assertEquals(KompaMain.run(Seq("--check", dir.toString)), 1)
    assertEquals(KompaMain.run(Seq(dir.toString, "--check")), 1)
    assertEquals(Files.readString(file), Good)
    assertEquals(KompaMain.run(Seq(dir.toString)), 0)
    assert(Files.readString(file).contains("def withA"))
    assertEquals(KompaMain.run(Seq("--check", dir.toString)), 0)
  }

  tmp.test("should write nothing if some file has an error") { dir =>
    val good = write(dir, "Good.scala", Good)
    write(dir, "Bad.scala", Bad)
    assertEquals(KompaMain.run(Seq(dir.toString)), 1)
    assertEquals(Files.readString(good), Good)
  }

  tmp.test("should skip hidden and target folders, and files in other encodings") { dir =>
    val skipped = List(write(dir, ".deder/P.scala", Good), write(dir, "x/target/P.scala", Good))
    Files.write(dir.resolve("Latin.scala"), "// š é".getBytes(ISO_8859_1))
    assertEquals(KompaMain.run(Seq(dir.toString)), 0)
    skipped.foreach(f => assertEquals(Files.readString(f), Good))
  }

  tmp.test("should fail with 2 on bad usage") { dir =>
    assertEquals(KompaMain.run(Seq()), 2)
    assertEquals(KompaMain.run(Seq("--nope", dir.toString)), 2)
    assertEquals(KompaMain.run(Seq(dir.resolve("missing").toString)), 2)
    assertEquals(KompaMain.run(Seq("--help")), 0)
  }
}
