package okay.sandbox.simple

import munit.FunSuite
import okay.effects.*
import okay.effects.parsing.*
import org.scalatest.matchers.should.Matchers.*

class ParsingTest extends FunSuite:

  test("parse some"):

    run(parse("32")(number)) shouldBe Right(32)
    run(parse("32")(term)) shouldBe Right(32)
    run(parse("32")(expr)) shouldBe Right(32)
    run(parse("32")(factor)) shouldBe Right(32)
    run(parse("3+2")(expr)) shouldBe Right(5)
    run(parse("2+3*(4+1)")(expr)) shouldBe Right(17)
    run(parse("2+3)")(expr)).left.map(_.message) shouldBe Left(
      "at line 1, column 4: expected '*' or '+' or end of input, found ')'",
    )
    run(parse("letter")(orElse[String, P](string[P]("let"), string[P]("letter")))) shouldBe Right(
      "letter",
    )
    run(parse("(" * 100000 + "1" + ")" * 100000)(expr)) shouldBe Right(1)
