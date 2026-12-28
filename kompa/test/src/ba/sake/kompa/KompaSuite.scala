package ba.sake.kompa

import scala.meta._
import scala.meta.dialects.Scala34

class KompaSuite extends munit.FunSuite {

  private def check(original: String, expected: String)(implicit loc: munit.Location): Unit = {
    val obtained = Kompa.generate(original)
    assertEquals(obtained.parse[Source].get.structure, expected.parse[Source].get.structure, obtained)
    assertEquals(Kompa.generate(obtained), obtained, "second run")
  }

  private def checkFails(original: String, message: String)(implicit loc: munit.Location): Unit = {
    val e = intercept[KompaException](Kompa.generate(original))
    assert(e.getMessage.contains(message), e.getMessage)
  }

  test("should generate withers, apply and unapply") {
    check(
      """package a
        |// kompa: data
        |case class P private (name: String, age: Int)
        |""".stripMargin,
      """package a
        |// kompa: data
        |case class P private (name: String, age: Int) {
        |  def withName(name: String): P = copy(name = name)
        |  def withAge(age: Int): P = copy(age = age)
        |}
        |object P {
        |  def apply(name: String, age: Int): P = new P(name, age)
        |  private def unapply(value: P): P = value
        |}
        |""".stripMargin
    )
  }

  test("should keep the old apply and edited withers when a field is added") {
    check(
      """// kompa: data
        |case class P private (name: String, age: Int = 0) {
        |  def withName(name: String): P = copy(name = name.trim)
        |}
        |object P {
        |  val mine = 1
        |  def apply(name: String): P = new P(name)
        |  private def unapply(value: P): P = value
        |}
        |""".stripMargin,
      """// kompa: data
        |case class P private (name: String, age: Int = 0) {
        |  def withName(name: String): P = copy(name = name.trim)
        |  def withAge(age: Int): P = copy(age = age)
        |}
        |object P {
        |  val mine = 1
        |  def apply(name: String): P = new P(name)
        |  private def unapply(value: P): P = value
        |  def apply(name: String, age: Int): P = new P(name, age)
        |}
        |""".stripMargin
    )
  }

  test("should handle generic classes nested in objects") {
    check(
      """object O {
        |  // kompa: data
        |  final case class Box[A] private (value: A)
        |}
        |""".stripMargin,
      """object O {
        |  // kompa: data
        |  final case class Box[A] private (value: A) {
        |    def withValue(value: A): Box[A] = copy(value = value)
        |  }
        |  object Box {
        |    def apply[A](value: A): Box[A] = new Box[A](value)
        |    private def unapply[A](value: Box[A]): Box[A] = value
        |  }
        |}
        |""".stripMargin
    )
  }

  test("should leave files without the comment as they are") {
    val text = "case class P(a: Int)\n  def   x = for (a <- b) yield a"
    assertEquals(Kompa.generate(text), text)
  }

  test("should not reformat the rest of the file") {
    val rest = "\n\nobject Other {\n  def x = for (a <- b) yield a\n}\n"
    val obtained = Kompa.generate("// kompa: data\ncase class P private (a: Int)" + rest)
    assert(obtained.contains("for (a <- b) yield a"), obtained)
  }

  test("should fail on unsupported classes and comments") {
    checkFails("// kompa: data\ncase class P(a: Int)", "constructor must be private")
    checkFails("// kompa: data\nclass P private (a: Int)", "must be a case class")
    checkFails("// kompa: data\ncase class P private (a: Int*)", "varargs")
    checkFails("// kompa: data\ncase class P[+A] private (a: A)", "variance")
    checkFails("// kompa: data\ncase class P private (p: Int, P: Int)", "same wither 'withP'")
    checkFails("// kompa: dta\ncase class P private (a: Int)", "line 1: unknown directive 'dta'")
    checkFails("// kompa: data\nval x = 1", "must be directly above a case class")
  }

  test("should fail on incompatible changes") {
    def evolved(params: String) =
      s"// kompa: data\ncase class P private ($params)\nobject P { def apply(a: Int, b: Int): P = new P(a, b) }"
    checkFails(evolved("a: Int, b: Int, c: Int"), "new field 'c' must have a default value")
    checkFails(evolved("a: Int"), "there was a version with (a: Int, b: Int)")
    checkFails(evolved("a: Int, x: Int"), "there was a version with")
    checkFails(evolved("a: Int, b: Long"), "there was a version with")
    checkFails(evolved("a: Int, c: Int = 1, b: Int"), "there was a version with")
  }
}
