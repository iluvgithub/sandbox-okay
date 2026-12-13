package okay.sandbox.simple

import munit.FunSuite
import okay.effects.*
import okay.effects.std.*
import org.scalatest.matchers.should.Matchers.*

// https://okay-effects.github.io/start.html
class ServiceTest extends FunSuite:

  val dayProgram: List[String] ! Service =
    for
      a <- service.serve("ann")
      b <- service.serve("bob")
      c <- service.serve("cid")
    yield List(a, b, c)

  test("chain effects"):
    // arrange
    val f: Int => Config => (List[String] ! Service) => (Int, (List[String], List[String])) ! Pure =
      s0 =>
        cfg =>
          prg =>
            state(s0)(
              writer[String](
                reader(cfg)(prg),
              ),
            )
    // act
    val o3 = run(f(1)(Config("Hello", 2))(dayProgram))
    val o4 = run(f(1)(Config("Hello", 3))(dayProgram))
    val o5 = run(f(0)(Config("Hello", 2))(dayProgram))

    // assert
    o3 shouldBe (
      2,
      (
        List("served ann", "refused bob: busy", "refused cid: busy"),
        List("Hello ann", "try later", "try later"),
      ),
    )

    o4 shouldBe (
      3,
      (
        List("served ann", "served bob", "refused cid: busy"),
        List("Hello ann", "Hello bob", "try later"),
      ),
    )
    o5 shouldBe (
      2,
      (
        List("served ann", "served bob", "refused cid: busy"),
        List("Hello ann", "Hello bob", "try later"),
      ),
    )
