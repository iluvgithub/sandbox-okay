package okay.sandbox.tutorial.ch1

import munit.FunSuite
import okay.*
import okay.sandbox.tutorial.ch1.ProgramIsValue
import okay.sandbox.tutorial.ch1.ProgramIsValue.RowOfTwoEffects
import okay.std.*
import org.scalatest.matchers.should.Matchers.*

// https://github.com/okay-effects/okay/blob/master/docs/tutorial.md
class ProgramIsValueTest extends FunSuite:

  import ProgramIsValue.*

  test("chapter 1: a program is a value: single Signature"):
    ran shouldBe (40, 42L)
    ranViaHandle shouldBe (40, 42L)

  test("chapter 1: a program is a value: union of 2 Signatures, no error"):
    both shouldBe Right((5, 6L))                                  // state init to 0
    bothWithTypeDecompositionReverseOrder shouldBe Right((6, 7L)) // state init to 1
    bothWithTypeDecomposition shouldBe Right((7, 8L))             // state init to 2

  test("chapter 1: a program is a value: union of 2 Signatures, with error"):
    bothBad shouldBe Left("negative")
    bothBadReverse shouldBe (0, Left("negative"))

  test("twice effects"):

    // arrange
    def prg(i: Int): Long ! RowOfTwoEffects = ProgramIsValue.risky(i)

    def p(i: Int): Long ! RowOfTwoEffects =
      for
        o1 <- prg(i)
        o2 <- prg(i)
      yield o1 + o2

    // act
    val out: Either[String, (Int, Long)] = p(3).handle(State(0)).handle(Throws.either[String]).run
    val ou2: Either[String, (Int, Long)] = p(-3).handle(State(0)).handle(Throws.either[String]).run
    // assert
    out shouldBe Right((6, 11))
    ou2 shouldBe Left("negative")
