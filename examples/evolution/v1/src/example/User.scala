package example

// kompa: data
final class User private (
    /** Display name. */
    val name: String,
    val age: Int
) {
  /** Display name. */
  def withName(name: String): User = copy(name = name)
  def withAge(age: Int): User = copy(age = age)
  private def copy(name: String = name, age: Int = age): User = new User(name, age)
  override def equals(other: Any): Boolean = other match {
    case that: User => this.name == that.name && this.age == that.age
    case _ => false
  }
  override def hashCode(): Int = Seq[Any](name, age).hashCode()
  override def toString(): String = s"User(name = $name, age = $age)"
}

object User {
  def apply(name: String, age: Int): User = new User(name = name, age = age)
}
