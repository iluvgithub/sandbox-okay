package okay.sandbox.simple

import munit.FunSuite
import okay.effects.*
import okay.effects.std.*
import okay.sandbox.simple.Failing.half
import org.scalatest.matchers.should.Matchers.*

class FailingTest extends FunSuite:
  test(" fail "):
    run(attempt[String](half(10))) shouldBe Right(5)
    run(attempt[String](half(7))) shouldBe Left("7 is odd")
    run(recover[String](half(7))(_ => pure(-1))) shouldBe -1

  test(" fail with types"):
    val handler: ErrorHandler[String] = attempt[String]

    val prg10: Int ! Failing              = half(10)
    val out10: Either[String, Int] ! Pure = handler(prg10)
    run(out10) shouldBe Right(5)

    val prg7: Int ! Failing              = half(7)
    val out7: Either[String, Int] ! Pure = handler(prg7)
    run(out7) shouldBe Left("7 is odd")

    val handlerRecovery: RecoverHandler[String] = recover[String]
    val recoveryFun: String => Int ! Pure       = _ => pure(-1)
    val ok7: Int ! Pure                         = handlerRecovery(prg7)(recoveryFun)
    run(ok7) shouldBe -1
