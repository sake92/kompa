package ba.sake.kompa

class KompaSuite extends munit.FunSuite {

  private def check(original: String, expected: String)(implicit loc: munit.Location): Unit = {
    val obtained = Kompa.generate(original)
    assertNoDiff(obtained, expected)
    assertEquals(Kompa.generate(obtained), obtained, "second run")
  }

  private def checkFails(original: String, messages: String*)(implicit loc: munit.Location): Unit = {
    val e = intercept[KompaException](Kompa.generate(original))
    assertEquals(e.errors.size, messages.size, e.getMessage)
    e.errors.zip(messages).foreach { case (error, message) => assert(error.contains(message), error) }
  }

  private val UserV1 =
    """package a
      |// kompa: data
      |final class User private (val name: String, val age: Int) {
      |  def withName(name: String): User = copy(name = name)
      |  def withAge(age: Int): User = copy(age = age)
      |  private def copy(name: String = name, age: Int = age): User = new User(name, age)
      |  override def equals(other: Any): Boolean = other match {
      |    case that: User => this.name == that.name && this.age == that.age
      |    case _ => false
      |  }
      |  override def hashCode(): Int = Seq[Any](name, age).hashCode()
      |  override def toString(): String = s"User(name = $name, age = $age)"
      |}
      |
      |object User {
      |  def apply(name: String, age: Int): User = new User(name = name, age = age)
      |}
      |""".stripMargin

  test("should generate everything for a new class") {
    check("package a\n// kompa: data\nfinal class User private (val name: String, val age: Int)\n", UserV1)
  }

  test("should add a wither and update the internals when a field is added") {
    check(
      UserV1.replace("private (val name: String,", "private (val name: String, val email: Option[String] = None,"),
      """package a
        |// kompa: data
        |final class User private (val name: String, val email: Option[String] = None, val age: Int) {
        |  def withName(name: String): User = copy(name = name)
        |  def withEmail(email: Option[String]): User = copy(email = email)
        |  def withAge(age: Int): User = copy(age = age)
        |  private def copy(
        |    name: String = name,
        |    email: Option[String] = email,
        |    age: Int = age
        |  ): User = new User(name, email, age)
        |  override def equals(other: Any): Boolean = other match {
        |    case that: User =>
        |      this.name == that.name &&
        |      this.email == that.email &&
        |      this.age == that.age
        |    case _ => false
        |  }
        |  override def hashCode(): Int = Seq[Any](name, email, age).hashCode()
        |  override def toString(): String = s"User(name = $name, email = $email, age = $age)"
        |}
        |
        |object User {
        |  def apply(name: String, age: Int): User = new User(name = name, age = age)
        |}
        |""".stripMargin
    )
  }

  test("should keep the old apply when a field becomes optional") {
    val obtained = Kompa.generate(UserV1.replace("val age: Int)", "val age: Int = 0)"))
    assert(obtained.contains("def apply(name: String, age: Int): User = new User(name = name, age = age)"), obtained)
    assert(obtained.contains("def apply(name: String): User = new User(name = name)"), obtained)
  }

  test("should not add an apply when the fields are only reordered") {
    val obtained =
      Kompa.generate(UserV1.replace("(val name: String, val age: Int)", "(val age: Int, val name: String)"))
    assertEquals(obtained.linesIterator.count(_.contains("def apply")), 1, obtained)
    assert(obtained.contains("new User(age, name)"), obtained)
  }

  test("should keep members that were edited by hand") {
    val edited = UserV1
      .replace("copy(name = name)", "copy(name = name.trim)")
      .replace("""s"User(name = $name, age = $age)"""", """s"User($name)"""")
      .replace(
        "override def hashCode(): Int = Seq[Any](name, age).hashCode()",
        "override lazy val hashCode: Int = name.##"
      )
      .replace(
        "new User(name = name, age = age)",
        "{\n    require(age >= 0)\n    new User(name = name, age = age)\n  }"
      )
    assertEquals(Kompa.generate(edited), edited)
    val obtained = Kompa.generate(edited.replace("val age: Int)", "val age: Int, val x: Int = 0)"))
    List("name.trim", """s"User($name)"""", "lazy val hashCode: Int = name.##", "require(age >= 0)", "this.x == that.x")
      .foreach(code => assert(obtained.contains(code), obtained))
    assert(!obtained.contains("def hashCode"), obtained)
  }

  test("should respect '// regenesca: keep'") {
    val kept = UserV1.replace("  override def toString", "  // regenesca: keep\n  override def toString")
    val obtained = Kompa.generate(kept.replace("val age: Int)", "val age: Int, val x: Int = 0)"))
    assert(obtained.contains("""s"User(name = $name, age = $age)""""), obtained)
    assert(obtained.contains("Seq[Any](name, age, x)"), obtained)
  }

  test("should not change the code after it was reformatted") {
    val reformatted = UserV1
      .replace("other match {\n", "other match\n")
      .replace("    case _ => false\n  }\n", "    case _          => false\n")
      .replace(
        "copy(name: String = name, age: Int = age): User =",
        "copy(\n      name: String = name,\n      age: Int = age\n  ): User =\n   "
      )
    assertEquals(Kompa.generate(reformatted), reformatted)
  }

  test("should copy scaladocs of fields to withers, and accept the marker in a scaladoc") {
    check(
      """/** A thing.
        |  *
        |  * kompa: data optionWithers
        |  */
        |@deprecated
        |final class P private (
        |    /** Size,
        |      * in bytes.
        |      */
        |    val size: Option[Int] = None,
        |    private val secret: String
        |)
        |
        |object Other { def   x = for (a <- b) yield a }
        |""".stripMargin,
      """/** A thing.
        |  *
        |  * kompa: data optionWithers
        |  */
        |@deprecated
        |final class P private (
        |    /** Size,
        |      * in bytes.
        |      */
        |    val size: Option[Int] = None,
        |    private val secret: String
        |) {
        |  /** Size,
        |    * in bytes.
        |    */
        |  def withSize(size: Option[Int]): P = copy(size = size)
        |
        |  /** Size,
        |    * in bytes.
        |    */
        |  def withSize(size: Int): P = copy(size = Some(size))
        |  private def copy(size: Option[Int] = size, secret: String = secret): P = new P(size, secret)
        |  override def equals(other: Any): Boolean = other match {
        |    case that: P => this.size == that.size && this.secret == that.secret
        |    case _ => false
        |  }
        |  override def hashCode(): Int = Seq[Any](size, secret).hashCode()
        |  override def toString(): String = s"P(size = $size)"
        |}
        |
        |object P {
        |  def apply(secret: String): P = new P(secret = secret)
        |}
        |
        |object Other { def   x = for (a <- b) yield a }
        |""".stripMargin
    )
  }

  test("should handle generic classes in objects, with bodies without braces") {
    check(
      """object O:
        |  // kompa: data
        |  final class Box[A <: AnyRef] private (val value: A):
        |    def mine = 1
        |  end Box
        |""".stripMargin,
      """object O:
        |  // kompa: data
        |  final class Box[A <: AnyRef] private (val value: A):
        |    def mine = 1
        |    def withValue(value: A): Box[A] = copy(value = value)
        |    private def copy(value: A = value): Box[A] = new Box[A](value)
        |    override def equals(other: Any): Boolean = other match {
        |      case that: Box[?] => this.value == that.value
        |      case _ => false
        |    }
        |    override def hashCode(): Int = Seq[Any](value).hashCode()
        |    override def toString(): String = s"Box(value = $value)"
        |  end Box
        |
        |  object Box {
        |    def apply[A <: AnyRef](value: A): Box[A] = new Box[A](value = value)
        |  }
        |""".stripMargin
    )
  }

  test("should leave files without a marker as they are") {
    val text = "case class P(a: Int)\n  def   x = for (a <- b) yield a // see kompa: data"
    assertEquals(Kompa.generate(text), text)
  }

  test("should fail on unsupported classes, and tell how to declare them") {
    checkFails(
      "// kompa: data\ncase class P[A](a: Int = 1, private val b: A)",
      "line 2: P: must be a final class with a private constructor and vals (not a case class, those can't evolve): " +
        "final class P[A] private (val a: Int = 1, private val b: A)"
    )
    checkFails("// kompa: data\nclass P private (val a: Int)", "final class P private (val a: Int)")
    checkFails("// kompa: data\nfinal class P private (var a: Int)", "final class P private (val a: Int)")
    checkFails("// kompa: data\nfinal class P private (val a: Int*)", "varargs")
    checkFails("// kompa: data\nfinal class P[+A] private (val a: A)", "variance")
    checkFails("// kompa: data\nfinal class P[A: Ordering] private (val a: A)", "context bounds")
    checkFails("// kompa: data\nfinal class P[F[_]] private (val a: F[Int])", "higher-kinded")
    checkFails("// kompa: data\nfinal class P private (val a: Int)(val b: Int)", "exactly one param list")
    checkFails("// kompa: data\nfinal class P private (val p: Int, val P: Int)", "same wither 'withP'")
    checkFails("// kompa: data\nfinal class P private (val a: Int, val withA: Int)", "same name as a wither")
    checkFails("// kompa: data\nfinal class P private (val copy: Int)", "can't be named 'copy'")
  }

  test("should fail on misplaced and unknown markers") {
    checkFails("// kompa: dta\nfinal class P private (val a: Int)", "line 1: unknown directive 'dta'")
    checkFails("// kompa: data\nval x = 1", "must be above a class")
    checkFails(
      "class A {\n  // kompa: data\n  final class P private (val a: Int)\n}",
      "line 2: 'kompa: data' must be above"
    )
    checkFails("val x = 1\n// kompa: data", "must be above a class")
  }

  test("should report all errors of a file") {
    checkFails(
      "// kompa: data\nval x = 1\n// kompa: data\nclass P(a: Int)\n// kompa: x\n",
      "directive 'x'",
      "must be above",
      "P: must be"
    )
  }

  test("should fail on incompatible changes") {
    def evolved(params: String) = UserV1.replace("val name: String, val age: Int", params)
    checkFails(evolved("val name: String, val age: Int, val x: Int"), "new field 'x' must have a default value")
    checkFails(evolved("val name: String"), "'withAge' uses it", "'apply(name, age)' uses it")
    checkFails(
      evolved("val name: String, val age: Long"),
      "type of field 'age' was 'Int' in 'withAge', and now it is 'Long'",
      "'apply(name, age)'"
    )
  }

  test("should fail on a copy that can't be used") {
    checkFails(UserV1.replace("private def copy", "def copy"), "'copy' must be private")
    val custom = UserV1.replace("new User(name, age)", "new User(name.trim, age)")
    assertEquals(Kompa.generate(custom), custom)
    checkFails(custom.replace("val age: Int)", "val age: Int, val x: Int = 0)"), "'copy' has no param for 'x'")
  }
}
