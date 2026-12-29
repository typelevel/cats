{%
  laika.firstHeaderAsTitle = false
%}

[![Typelevel Organization Project](https://img.shields.io/badge/typelevel-organization%20project-ff6169)](https://typelevel.org)
[![GitHub Actions](https://img.shields.io/github/actions/workflow/status/typelevel/cats/ci.yml?branch=main)](https://github.com/typelevel/cats/actions)
[![Discord](https://img.shields.io/discord/632277896739946517?color=5865f2)](https://discord.gg/XF3CXcMzqD)
[![Version](https://img.shields.io/maven-central/v/org.typelevel/cats-core_3?label=version&color=orange)](https://index.scala-lang.org/typelevel/cats)


The Cats library provides tools for functional programming in [Scala](https://scala-lang.org). Add Cats to your project to:

## Make Collections More Powerful

Cats extends Scala's standard library collections to simplify complex logic. For example, we can easily merge several @:api(scala.collection.immutable.Map)s together, summing the duplicate keys' values.

```scala mdoc
import cats.syntax.all._

List(
  Map("John" -> 1, "Alice" -> 2, "Bob" -> 3),
  Map("John" -> 5, "Alice" -> 0, "Eve" -> 10),
  Map("Dan" -> 4, "Bob" -> 2),
).combineAll
```

## Reuse Abstractions

The APIs provided by Cats are defined in terms of [type classes](typeclasses/index.md), implicit types that extend the functionality of other types in a generic way. By implementing appropriate type class instances for your own types, they become compatible with Cats' APIs. For example, to make a map with non-numerical `Score`s combinable, we can define a [`Monoid`](typeclasses/monoid.md) instance:

```scala mdoc:silent
import cats.Monoid

case class Score(correct: Int, incorrect: Int)

implicit val scoreMonoid: Monoid[Score] = new Monoid[Score] {
  def empty: Score = Score(0, 0)
  def combine(x: Score, y: Score): Score =
    Score(x.correct + y.correct, x.incorrect + y.incorrect)
}
```

Then we can use `combineAll` with our own type:

```scala mdoc
List(
  Map(
    "Alice" -> Score(2, 1),
    "Bob" ->   Score(3, 0),
    "John" ->  Score(1, 2),
  ),
  Map(
    "Alice" -> Score(0, 5),
    "Eve" ->   Score(2, 3),
    "John" ->  Score(5, 0),
  ),
  Map(
    "Bob" -> Score(2, 3),
    "Dan" -> Score(4, 1),
  ),
).combineAll
```


## Make Your Type Constraints Stronger

Cats provides several data types that enforce stronger type restrictions than the standard library collections. For example, @:api(cats.data.NonEmptyList) ensures that a list always contains at least one element, preventing runtime errors related to empty collections. A function that would require runtime validation:

```scala mdoc:silent
def multiply(list: List[Int]): Unit = {
  require(list.nonEmpty)
  list.reduceLeft(_ * _)
}
```

can have the restriction be expressed with a type instead:

```scala mdoc:silent
import cats.data.NonEmptyList

def multiply(list: NonEmptyList[Int]): Unit = list.reduceLeft(_ * _)
```

Alternatively, you can use a type class to allow any collection that has a `reduceLeft` function :

```scala mdoc:silent
def multiply[F[_]: cats.Reducible](list: F[Int]): Int = list.reduceLeft(_ * _)
```

## Cats is Everywhere

Cats is supported on JVM, Scala.js, and Scala Native and for Scala 2.12, 2.13 and Scala 3. Add it to your project:

**SBT:**`"org.typelevel" %% "cats-core" % "@VERSION@"`

**Mill / Scala CLI:**`"org.typelevel::cats-core:@VERSION@"`

Read on in the [documentation](intro.md) to learn more about what Cats offers.
