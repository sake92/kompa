# Kompa

Proof of concept: case classes that can grow without breaking binary compatibility.
Like [data-class](https://github.com/alexarchambault/data-class), but it writes plain source code,
with [Regenesca](https://github.com/sake92/regenesca), instead of being a macro. Generated code is Scala 3.

```scala
// kompa: data
final case class User private (name: String, age: Int)
```

After `kompa src/`:

```scala
// kompa: data
final case class User private (name: String, age: Int) {
  def withName(name: String): User = copy(name = name)
  def withAge(age: Int): User = copy(age = age)
}
object User {
  def apply(name: String, age: Int): User = new User(name, age)
  private def unapply(value: User): User = value
}
```

To add a field, put it last, give it a default value, and run Kompa again.
It adds `withEmail` and `apply(name, age, email)`, and keeps the old `apply(name, age)`.
Your own members and edited withers stay.

The constructor is private, so `copy` is private too. That's on purpose: their signatures change with every field.

## Rules

- The `apply`s in the companion are the history of the class. Removing, renaming, retyping or reordering their fields
  is an error, and so is a new field without a default value.
- If a field was never released, delete its `apply` and wither, then run Kompa again.
- `kompa --check src/` writes nothing, and exits with 1 if some file is out of date.
- If any file has an error, nothing is written.

## Not supported

- varargs, several param lists, context bounds, type params with variance
- classes nested in classes or traits
- code that sees all the fields, like `Mirror`-based derivation, `productArity` or `toString`, notices new fields

Keep [MiMa](https://github.com/lightbend-labs/mima) in your CI, Kompa doesn't replace it.

## Development

Needs `ba.sake::regenesca:0.10.3-SNAPSHOT`, published with `deder exec -t publishLocal -m regenesca` in Regenesca.

```sh
deder exec -t test   # needs scala-cli
deder exec -t run -m kompa --check src/
```
