package example

// kompa: data
final class User private (
    /** Display name. */
    val name: String,
    /** Empty if it is not verified yet. */
    val email: Option[String] = None,
    val age: Int
) {
  /** Display name. */
  def withName(name: String): User = copy(name = name)
  /** Empty if it is not verified yet. */
  def withEmail(email: Option[String]): User = copy(email = email)
  def withAge(age: Int): User = copy(age = age)
  private def copy(
    name: String = name,
    email: Option[String] = email,
    age: Int = age
  ): User = new User(name, email, age)
  override def equals(other: Any): Boolean = other match {
    case that: User =>
      this.name == that.name &&
      this.email == that.email &&
      this.age == that.age
    case _ => false
  }
  override def hashCode(): Int = Seq[Any](name, email, age).hashCode()
  override def toString(): String = s"User(name = $name, email = $email, age = $age)"
}

object User {
  def apply(name: String, age: Int): User = new User(name = name, age = age)
}
