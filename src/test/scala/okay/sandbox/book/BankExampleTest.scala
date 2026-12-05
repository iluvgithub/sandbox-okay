package okay.sandbox.book

import munit.FunSuite
import org.scalatest.matchers.should.Matchers.*
import ApplyHandler.handle
import Runner.run

import BankProgram.pay
class BankExampleTest extends FunSuite:

  test("Bank account"):
    // arrange
    val bank = InMemory(Map("ann" -> 100L))
    // act
    val ok = run(handle(Refusals[String]())(handle(FixedClock[String](42))(handle(bank)(pay("ann", "bob", 30)))))
    // assert
    ok shouldBe Right("moved 30 from ann to bob at 42")
    bank.balances shouldBe Map("ann" -> 70L, "bob" -> 30L)

  test("Bank account too small"):
    // arrange
    val poor = InMemory(Map("ann" -> 10L))
    val z: Prog[String] = handle(poor)(pay("ann", "bob", 30))
    // act
    val no = run(handle(Refusals[String]())(z))
    // assert
    no shouldBe Left("ann has 10, needs 30")
    poor.balances shouldBe Map("ann" -> 10L)


  test("Bank account with journal"):
    // arrange
    val bank2 = InMemory(Map("ann" -> 100L))
    val journal: Journal[String] = Journal[String](Vector())
    val prog: Prog[String] = pay("ann", "bob", 30)
    val handler: Prog[String] => Prog[String] = handle(journal)
    // act
    run(handle(Refusals[String]())(handle(FixedClock[String](42))(handle(bank2)(handler(prog)))))    // assert
    journal.lines shouldBe Vector("Balance(ann) -> 100", "Move(ann,bob,30) -> ()")



