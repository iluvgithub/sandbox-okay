package okay.sandbox.tutorial.ch2

import munit.FunSuite
import okay.*
import okay.std.*
import org.scalatest.matchers.should.Matchers.*

class CombineStateErrorTellTest extends FunSuite:

  import CombineStateErrorTell.*

  val ef1: Unit ! RowOfThreeEffects = CombineStateErrorTell.program(2)
  val ef2: Unit ! RowOfThreeEffects = CombineStateErrorTell.program(-1)

  test("three effects, IN SOME ORDER"):

    // arrange
    def runIt(eff: Unit ! RowOfThreeEffects): Either[String, (Int, (Seq[Int], Unit))] = eff
      .handle(Writer.log)
      .handle(State(0))
      .handle(Throws.either[String])
      .run

    // act
    val x1 = runIt(ef1)
    val x2 = runIt(ef2)
    // assert
    x1 shouldBe Right((2, (List(1, 3, 2, 1), ())))
    x2 shouldBe Left("negative")


  test("three effects, IN another ORDER"):

    // arrange
    def runIt(eff: Unit ! RowOfThreeEffects) = eff
      .handle(State(0))
      .handle(Throws.either[String])
      .handle(Writer.log)
      .run

    // act
    val x1 = runIt(ef1)
    val x2 = runIt(ef2)
    // assert
    x1 shouldBe(List(1, 3, 2, 1), Right((2, ())))
    x2 shouldBe(List(1), Left("negative"))


  test("three effects, IN yet another ORDER"):

    // arrange
    def runIt(eff: Unit ! RowOfThreeEffects) = eff
      .handle(Throws.either[String])
      .handle(State(0))
      .handle(Writer.log)
      .run

    // act
    val x1 = runIt(ef1)
    val x2 = runIt(ef2)
    // assert
    x1 shouldBe(List(1, 3, 2, 1), (2, Right(())))
    x2 shouldBe(List(1), (0, Left("negative")))




