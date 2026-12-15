package okay.sandbox.simple

import okay.effects.*
import okay.effects.std.*
import okay.effects.parsing.*

type P = Choose + Expect + Input

def number: Int ! P = takeWhile1[P](_.isDigit, "a digit").map(_.toInt)
def factor: Int ! P =
  orElse[Int, P](number, char[P]('(').andThen(expr).flatMap(e => char[P](')').as(e)))
def term: Int ! P =
  factor.flatMap(f => many[Int, P](char[P]('*').andThen(factor)).map(fs => (f :: fs).product))
def expr: Int ! P =
  term.flatMap(t => many[Int, P](char[P]('+').andThen(term)).map(ts => (t :: ts).sum))

@main def mainParsing(): Unit =

  assert(run(parse("2+3*(4+1)")(expr)) == Right(17))
  assert(run(parse("2+3)")(expr)).left.map(_.message) == Left(
    "at line 1, column 4: expected '*' or '+' or end of input, found ')'",
  ))
  assert(run(parse("letter")(orElse[String, P](string[P]("let"), string[P]("letter")))) == Right(
    "letter",
  ))
  assert(run(parse("(" * 100000 + "1" + ")" * 100000)(expr)) == Right(1))
