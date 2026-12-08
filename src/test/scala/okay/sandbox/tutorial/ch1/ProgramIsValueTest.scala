package okay.sandbox.tutorial.ch1

import munit.FunSuite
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
