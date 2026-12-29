[<img src="https://user-images.githubusercontent.com/3338307/227219594-609eb6d3-c982-447a-ba49-5d34ac86230b.png" width="120" align="left" />](icon)


# slowparse

[![build](https://img.shields.io/github/actions/workflow/status/wlad031/slowparse/scala.yml?label=CI&logo=GitHub&style=flat-square)](https://github.com/wlad031/slowparse/actions)

This is just my experiment with parser combinators and Scala 3. Highly inspired by [fastparse from Li Haoyi](https://com-lihaoyi.github.io/fastparse) and [talk from Scott Wlaschin](https://youtube.com/watch?v=RDalzi7mhdY). If you want to use parser combinators in your project, probably better use [fastparse](https://github.com/com-lihaoyi/fastparse).

## Install (sbt)

1. Install [GitHub packages plugin](https://github.com/djspiewak/sbt-github-packages).
2. Add `Resolver.githubPackages("wlad031")` resolver.
3. Add the dependency for your chosen version. For example, to use `0.1.4`, add this to `build.sbt`.

```scala
libraryDependencies += "dev.vgerasimov" %% "slowparse" % "0.1.4"
```

## Quick start

Try this in `sbt console` from the repository root. The examples and [combinator reference](#combinator-reference) below follow the [current source](src/main/scala/dev/vgerasimov/slowparse/parser.scala).

```scala
import dev.vgerasimov.slowparse.*
import dev.vgerasimov.slowparse.Parsers.*
import dev.vgerasimov.slowparse.Parsers.given

val key = alpha.+.!
val number = digit.+.!
val setting: P[(String, String)] = key ~~ P("=") ~~ number

assert(setting("port = 8080!") == POut.Success(("port", "8080"), "port = 8080", "!"))
val complete = setting ~ end
assert(complete("port=80") == POut.Success(("port", "80"), "port=80", ""))
assert(complete("port=80!").isInstanceOf[POut.Failure])
```

A `P[A]` reads a prefix of a string. On success, `POut.Success(value, parsed, remaining, parserLabel)` gives you the result, the text it consumed, the unused suffix and an optional label. On failure, `POut.Failure(message, parserLabel)` describes what went wrong. Append `~ end` to reject trailing input.

Here `.+` matches one or more characters and `.!` captures their text. The two `~~` operators allow whitespace around the equals sign. The imported `Parsers.given` instances combine results in a sequence. For example, `P("=")` consumes the equals sign, but its `Unit` result drops out of the tuple. A single non-`Unit` value is returned on its own. A sequence of only `Unit` parsers returns `Unit`.

## Combinator reference

- [Basic parsers](#basic-parsers)
- [Sequences and alternatives](#sequences-and-alternatives)
- [Values and lookahead](#values-and-lookahead)
- [Repetition and delimiters](#repetition-and-delimiters)
- [Deferred parsing](#deferred-parsing)

The tables use `p` and `q` for parsers. With the imports above, use the `Parsers.` prefix when a function shares its name with an extension method. For example, `p ~ q` calls `Parsers.andThen(p, q)`.

### Basic parsers

| Parser | What it matches |
| --- | --- |
| `P('a')`, `char('a')` | The literal character `a`. |
| `P("abc")`, `string("abc")` | The exact string `abc`. |
| `anyChar`, `anyCharValue` | One character. `anyChar` returns `Unit` and `anyCharValue` returns the matched `Char`. |
| `anyFrom("abc")` | One of the listed characters. An empty set always fails. |
| `fromRange('a' to 'z')`, `fromRange("a-zA-Z")` | One character from an inclusive range or a series of ranges. |
| `d`, `digit` | One ASCII digit. |
| `alphaLower`, `alphaUpper` | One lowercase or uppercase ASCII letter, respectively. |
| `alpha`, `alphaNum` | `alpha` matches an ASCII letter of either case. `alphaNum` also accepts an ASCII digit. |
| `space`, `tab`, `eol` | A space, a tab, or one CR or LF character, respectively. |
| `s`, `s0`, `s1` | `s` matches one space or tab. `s0` matches zero or more and `s1` one or more. |
| `ws`, `ws0`, `ws1` | The same counts as `s`, `s0` and `s1`, also accepting CR and LF. |
| `end`, `eolOrEnd` | `end` requires empty remaining input. `eolOrEnd` also accepts and consumes one line-ending character. |
| `success`, `fail[A]` | Always succeed with `Unit` or always fail, consuming nothing. |

### Sequences and alternatives

| Combinator | What it does |
| --- | --- |
| `p ~ q`, `Parsers.andThen(p, q)` | Run `q` immediately after `p` and combine the values. |
| `p ~~ q`, `p ~-~ q` | Insert `ws0` (optional whitespace) or `ws1` (required whitespace) between the parsers. |
| `p.andThenFlatMap(f)`, `Parsers.andThenFlatMap(p, f)` | Use the value of `p` to choose the next parser, then combine both results. |
| `concat(p, q, ...)` | Run one or more parsers in sequence and collect their values in a list. |
| `p \| q`, `p.orElse(q)`, `Parsers.orElse(p, q)` | Try `p` first. On an uncommitted failure, retry from the original position with `q`. |
| `choice(p, q, ...)`, `choice(parsers)` | Try alternatives in order using `orElse`. Accepts individual parsers or an iterable. Empty choices fail. |
| `p ~/ q`, `cut(p, q)` | Once `p` succeeds, a failure of `q` commits this branch and prevents `orElse` from trying the fallback. |

For example, with the imports above, both alternatives start with the letter `a`. A cut makes a difference after that letter matches.

```scala
val retry = (P("a") ~ P("b")) | P("ac")
val committed = (P("a") ~/ P("b")) | P("ac")

assert(retry("ac") == POut.Success((), "ac", ""))
assert(committed("ac").isInstanceOf[POut.Failure])
```

### Values and lookahead

| Combinator | What it does |
| --- | --- |
| `p.!`, `capture(p)` | Return the exact text consumed by `p` as a string. |
| `p.!!`, `unCapture(p)` | Consume the same input and discard the value, returning `Unit`. |
| `Parsers.&(p)` | Require `p` to succeed and keep its value without advancing. |
| `!p`, `not(p)` | Succeed with `Unit` only if `p` fails. Consume nothing. |
| `p.?`, `optional(p)` | Return `Some(value)` on success or `None` without consuming input on failure. |
| `unOption(p)` | Unwrap a parsed `Some` and fail on `None`. |
| `p.map(f)`, `Parsers.map(p)(f)` | Transform the parsed value. |
| `p.flatMap(f)`, `Parsers.flatMap(p)(f)` | Run the parser chosen by `f` on the remaining input and return only its value. |
| `p.filter(test)`, `Parsers.filter(p)(test)` | Keep the result only if it satisfies the predicate. |
| `p.label(name)`, `Parsers.label(p)(name)` | Set the label on a success or failure. |
| `p.mkString` | Join a parsed list's elements into a string without a separator. |

### Repetition and delimiters

| Combinator | What it does |
| --- | --- |
| `p.*`, `p.+` | Collect matches in a list. `p.*` allows an empty list and `p.+` requires at least one match. |
| `p.rep(min, max, greedy, sep)` | Collect between `min` and `max` matches. The defaults are zero, `Int.MaxValue`, greedy matching and no separator. |
| `Parsers.rep(p)(min, max, greedy, sep, condition)` | Also allow a predicate on each value. A rejected item stays in the input. |
| `charsWhile(test)` | Return the longest prefix satisfying the character predicate, possibly empty. |
| `charsUntilIn(chars)`, `charsUntilEol` | Return text up to the first listed character or line ending. Leave the delimiter in the input. |
| `until(stop, collector = anyChar)` | Repeat the collector while `stop` fails. Leave the stop token unconsumed and return `Unit`. Use `.!` to get the text. |
| `surrounded(open, close, content)` | Parse the opening delimiter, content and closing delimiter in that order. Keep the content value. |
| `surrounded(delim, content)`, `surrounded(delim)` | Use the same delimiter on both sides. Omitting the content parser captures the enclosed text as a string. |

Use `sep = Some(P(","))` to require a comma between items. A separator without a following item stays in the remaining input. Setting `greedy = false` stops at the minimum. An accepted repetition must consume input or the parser fails.

The following examples use the imports and `number` from the quick start. Since `until` can reach the end of the input without finding the delimiter, match it explicitly when required.

```scala
val numbers = number.rep(min = 1, sep = Some(P(",")))
assert(numbers("12,34,") == POut.Success(List("12", "34"), "12,34", ","))

val field = until(P(":")).! ~ P(":")
assert(field("name:Ada") == POut.Success("name", "name:", "Ada"))
assert(field("name").isInstanceOf[POut.Failure])
```

### Deferred parsing

| Combinator | What it does |
| --- | --- |
| `P(parser)` | Defer evaluation of the parser expression until parsing begins. Useful for recursive definitions like the JSON example below. |
| `andLazyThen(p, q)` | Run `p` and return its value and a continuation. Call the continuation to run `q` and obtain the combined value. Its `parsed` field covers only the text consumed by `q`. |
| `mapAndLazyThen(lazyParser)(f)` | Transform the combined value when the continuation runs. |
| `evalAndLazyThen(lazyParser)` | Run both stages and return the combined value with the full consumed text. |

## JSON example

This example combines the parsers above to read JSON objects and arrays. See [JsonParserTest.scala](src/test/scala/dev/vgerasimov/slowparse/JsonParserTest.scala) for sample inputs and expected results.

```scala
import dev.vgerasimov.slowparse.POut.*
import dev.vgerasimov.slowparse.*
import dev.vgerasimov.slowparse.Parsers.given
import dev.vgerasimov.slowparse.Parsers.*

sealed trait Json
case object JNull extends Json
case class JBoolean(v: Boolean) extends Json
case class JNumber(v: Double) extends Json
case class JString(v: String) extends Json
case class JArray(v: List[Json]) extends Json
case class JObject(v: Map[String, Json]) extends Json

val pNull: P[JNull.type] = P("null").map(_ => JNull)
val pBool: P[JBoolean] = (P("true").! | P("false").!)
  .map(_.toBoolean)
  .map(JBoolean(_))
val pNum: P[JNumber] =
  (anyFrom("+-").? ~ d.+ ~ (P(".") ~ d.*).? ~ (anyFrom("Ee") ~ anyFrom("+-").? ~ d.*).?).!.map(_.toDouble)
    .map(JNumber(_))
val pStr: P[JString] =
  (P("\"") ~ until(!P("\\") ~ P("\""), (P("\\\"") | anyChar)).! ~ (!P("\\") ~ P("\"")))
    .map(JString(_))
lazy val pChoice: P[Json] = P(choice(pNull, pBool, pNum, pStr, pArr, pObj))
lazy val pArr: P[JArray] = P("[") ~~ pChoice
  .rep(sep = Some(ws0 ~ P(",") ~ ws0))
  .map(JArray(_)) ~~ P("]")
lazy val pObj: P[JObject] =
  val pair: P[(String, Json)] = pStr.map(_.v) ~~ P(":") ~~ pChoice
  val pairs: P[List[(String, Json)]] = pair.rep(sep = Some(ws0 ~ P(",") ~ ws0))
  P("{") ~~ pairs.map(_.toMap).map(JObject(_)) ~~ P("}")

// final parser: accepts optional surrounding whitespace and requires all input
val json: P[Json] = ws0 ~~ P(pObj | pArr) ~~ ws0 ~~ end
```

## Performance benchmarks

Manual JMH benchmarks exercise slowparse public combinator API against deterministic valid JSON fixtures:

| Scenario | Fixture | Approximate size |
| --- | --- | ---: |
| `parseSmall` | `benchmark/src/main/resources/fixtures/small.json` | 482 B |
| `parseMedium` | `benchmark/src/main/resources/fixtures/medium.json` | 9 KiB |
| `parseLarge` | `benchmark/src/main/resources/fixtures/large.json` | 148 KiB |

Compile benchmark code:

```bash
sbt --batch "benchmark/Jmh/compile"
```

Run short, repeatable measurements for each metric:

```bash
# Throughput operations per second
sbt --batch "benchmark/Jmh/run -bm thrpt -i 3 -wi 3 -f 1 -t 1 .*JsonParserBenchmark.*"

# Average per-operation time (latency)
sbt --batch "benchmark/Jmh/run -bm avgt -i 3 -wi 3 -f 1 -t 1 .*JsonParserBenchmark.*"

# Allocation rate and allocation per operation
sbt --batch "benchmark/Jmh/run -bm thrpt -prof gc -i 3 -wi 3 -f 1 -t 1 .*JsonParserBenchmark.*"
```

Results are advisory comparisons only: benchmarks do not run in CI and no performance threshold is enforced.
