package ba.sake.kompa

/** @param errors
  *   everything that is wrong in a file, each starting with its line
  */
final class KompaException(val errors: List[String]) extends RuntimeException(errors.mkString("\n"))
