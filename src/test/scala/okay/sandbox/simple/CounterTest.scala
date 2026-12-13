package okay.sandbox.simple

import munit.FunSuite
import okay.effects.*
import okay.effects.machine.Machine
import org.scalatest.matchers.should.Matchers.*

class CounterTest extends FunSuite:
  test("counter "):
    // arrange
    val prg: Int ! Counter = tick[Counter].andThen(tick[Counter]).andThen(peek[Counter])
    val cmp: (Int, Int) ! Pure = counting(prg)
    // act
    val o: (Int, Int) = run(cmp)
    // assert
    o shouldBe(2, 2)

  test("counter with another handler"):
    ???