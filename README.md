# Kompa

Data classes that can get new fields without breaking binary compatibility.
Like [data-class](https://github.com/alexarchambault/data-class), but there are no macros, compiler plugins or
annotations. Kompa writes plain source code, with [Regenesca](https://github.com/sake92/regenesca).
You commit it, read it, and edit it. It works with Scala 3 and 2.13, and adds no dependencies to your library.

You write this:

```scala
// kompa: data
final class User private (
    /** Display name. */
    val name: String,
    val email: Option[String] = None
)
```

`kompa src/` adds the rest:

```scala
// kompa: data
final class User private (
    /** Display name. */
    val name: String,
    val email: Option[String] = None
) {
  /** Display name. */
  def withName(name: String): User = copy(name = name)
  def withEmail(email: Option[String]): User = copy(email = email)
  private def copy(name: String = name, email: Option[String] = email): User = new User(name, email)
  override def equals(other: Any): Boolean = other match {
    case that: User => this.name == that.name && this.email == that.email
    case _ => false
  }
  override def hashCode(): Int = Seq[Any](name, email).hashCode()
  override def toString(): String = s"User(name = $name, email = $email)"
}

object User {
  def apply(name: String): User = new User(name = name)
}
```

Users of your library write `User("Mujo").withEmail(Some("mujo@example.com"))`.

## Usage

```sh
cs launch --scala-version 2.13.18 ba.sake::kompa-cli:<version> -M ba.sake.kompa.cli.KompaMain -- src/
```

| Argument | Description |
|---|---|
| `<paths>...` | Scala files, or folders to search for them. Hidden folders and `target` are skipped |
| `--check` | Write nothing, and exit with 1 if some file is out of date. For CI |

It exits with 0 if all is well, 1 on errors, and 2 on bad usage. If any file has an error, nothing is written.

Build tools can run the CLI, or call `ba.sake.kompa.Kompa.generate(text)` from the `ba.sake::kompa` library.

## Changing a class

Kompa generates the boilerplate, it doesn't enforce binary compatibility. It catches common mistakes, but only
[MiMa](https://github.com/lightbend-labs/mima) compares your code with what you released, so run it in CI,
e.g. with the [Deder plugin](https://sake92.github.io/deder-plugins/plugins/mima.html).
See [examples/evolution](examples/evolution).

Add a field **with a default value**, anywhere in the list, and run Kompa again. It adds the wither and updates the
private and overridden methods. `apply` takes only the fields without a default value, so it stays the same.

Why the default value? Code that was compiled with the old version still calls the old `apply`, which knows nothing
about the new field, so its value has to come from somewhere. If there is no sensible one, use an `Option` with `None`.
The position doesn't matter because the constructor is private, so only the generated code depends on it.

| Change | Compatible? |
|---|---|
| Add a field with a default value | yes |
| Add a default value to a field | yes, the old `apply` is kept and a shorter one is added |
| Reorder fields | yes |
| Add a field without a default value | no, Kompa fails |
| Remove, rename or retype a field | no, Kompa fails |

Kompa finds these mistakes by looking at the withers and `apply`s in your code, so there is no need for `@since`.
If a field was never released, delete its wither (and `apply`) and run Kompa again.

It can't see what you deleted or edited by hand, e.g. if you delete an old `apply`, it can't know that it was released.
MiMa can.

## Your own code

- Methods that you edited stay as they are, e.g. a wither that validates, or a `toString` that hides a password.
  Kompa updates `copy`, `equals`, `hashCode` and `toString` only while they are the same as the generated ones,
  so add new fields to the edited ones yourself.
- `// regenesca: keep` above a method also keeps it as it is.
- Scaladocs of fields are copied to their new withers.
- `private val` fields get no wither, and are not in `toString`.
- `// kompa: data optionWithers` also adds `withEmail(email: String)` for an `Option[String]`.
- The marker can also be a line in the Scaladoc of the class.

## Why not a case class?

Its `copy`, `unapply`, `_1`, `productElement` and `Mirror` change with every field. A private constructor and a private
`unapply` [hide some of that](https://docs.scala-lang.org/overviews/core/binary-compatibility-for-library-authors.html),
but they also take away pattern matching, which is the main reason to have a case class. The rest stays public.
A final class has nothing to hide. This is what Scala.js does, e.g. in
[`StandardConfig`](https://github.com/scala-js/scala-js/blob/main/linker-interface/shared/src/main/scala/org/scalajs/linker/interface/StandardConfig.scala),
and what its author [recommends](http://lampwww.epfl.ch/~doeraene/presentations/binary-compat-scala-sphere-2018/).

The price is that `derives` doesn't work on it. For JSON, derive it for a private case class and map between them.

## Similar projects

They all need a default value for a new field too, for the same reason. In Contraband it is `None` if you don't set one.

| Project | You write | You get | History |
|---|---|---|---|
| Kompa | a Scala class with a comment | source code that you commit and can edit | existing withers and `apply`s |
| [data-class](https://github.com/alexarchambault/data-class) | a Scala class with `@data` | code from a macro (Scala 2) or a compiler plugin (Scala 3) | `@since` on fields |
| [Contraband](https://www.scala-sbt.org/contraband/) | a schema, similar to GraphQL | Scala or Java source code, and JSON codecs | `@since` on fields |
| [`@unroll`](https://docs.scala-lang.org/scala3/reference/preview/unrolled-defs.html) | a case class or a method | hidden overloads from the Scala 3 compiler | `@unroll` on params |

The first three add withers, `@unroll` doesn't. data-class adds them only on Scala 2.

## Not supported

- varargs, several param lists, context bounds, higher-kinded type params and type params with variance
- classes nested in classes, traits or methods

## Development

```sh
deder exec -t test                          # needs scala-cli
deder exec -t run -m cli -- --check /path/to/src
```
