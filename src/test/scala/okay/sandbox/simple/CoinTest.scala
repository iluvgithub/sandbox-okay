package okay.sandbox.simple

import munit.FunSuite
import okay.effects.*
import org.scalatest.matchers.should.Matchers.*

class CoinTest extends FunSuite:

  test("flip"):
    val prg: (Boolean, Boolean) ! Coin =
      for
        a <- flip[Coin]
        b <- flip[Coin]
      yield (a, b)

    val o = run(outcomes(prg))
    o shouldBe List((true, true), (true, false), (false, true), (false, false))
