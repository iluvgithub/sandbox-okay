package okay.sandbox.book

import munit.FunSuite
import okay.sandbox.book.ApplyHandler.handle
import okay.sandbox.book.BankProgram.pay
import okay.sandbox.book.Runner.run
import org.scalatest.matchers.should.Matchers.*

import scala.util.*
// https://okay-effects.github.io/language.html
class BankExampleTest extends FunSuite:

  test("Bank account"):
    // arrange
    val bank: InMemory = InMemory(Map("ann" -> 100L))
    // act
    val ok = run(
      handle(Refusals[String]())(
        handle(FixedClock[String](42))(
          handle(bank)(pay("ann", "bob", 30)),
        ),
      ),
    )
    // assert
    ok shouldBe Right("moved 30 from ann to bob at 42")
    bank.balances shouldBe Map("ann" -> 70L, "bob" -> 30L)

  test("Bank account too small"):
    // arrange
    val poor            = InMemory(Map("ann" -> 10L))
    val z: Prog[String] = handle(poor)(pay("ann", "bob", 30))
    // act
    val no = run(handle(Refusals[String]())(z))
    // assert
    no shouldBe Left("ann has 10, needs 30")
    poor.balances shouldBe Map("ann" -> 10L)

  test("Bank account with journal"):
    // arrange
    val bank2                                 = InMemory(Map("ann" -> 100L))
    val journal: Journal[String]              = Journal[String](Vector())
    val prog: Prog[String]                    = pay("ann", "bob", 30)
    val handler: Prog[String] => Prog[String] = handle(journal)
    // act
    run(
      handle(Refusals[String]())(handle(FixedClock[String](42))(handle(bank2)(handler(prog)))),
    ) // assert
    journal.lines shouldBe Vector("Balance(ann) -> 100", "Move(ann,bob,30) -> ()")

  test("Bank account nobody cares"):
    // arrange
    // act
    val forgotten: Prog[String] = pay("ann", "bob", 30)
    // assert
    Try(run(forgotten)).isFailure shouldBe true

  test("many resumptions"):
    // arrange
    val split =
      for
        a <- Prog.ask(Choose(List(10, 20)))
        b <- Prog.ask(Choose(List(1, 2)))
      yield (a, b)
    // act
    val out = run(handle(AllChoices[(Int, Int)]())(split))
    // assert
    out shouldBe List((10, 1), (10, 2), (20, 1), (20, 2))
