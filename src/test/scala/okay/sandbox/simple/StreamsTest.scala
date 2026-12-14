package okay.sandbox.simple

import munit.FunSuite
import okay.effects.*
import okay.effects.std.*
import okay.effects.stream.*
import org.scalatest.matchers.should.Matchers.*

class StreamsTest extends FunSuite:

  test("stream 1"):
    val toRun: List[Int] ! Pure = range[Pure](1, 6).filter(_ % 2 == 1).map(_ * 10).toList
    val o                       = run(toRun)
    o shouldBe List(10, 30, 50)

  test("stream 2"):
    val toRun: (Int, List[Int]) ! Pure =
      state(0)(range[St](1, 4).evalMap(n => modify[Int, St](_ + n).andThen(get[Int, St])).toList)
    val o = run(toRun)
    o shouldBe (6, List(1, 3, 6))

  test("stream 2 with types"):
    val prg: Int => Int ! St           = (n: Int) => modify[Int, St](_ + n).andThen(get[Int, St])
    val st0: Stream[Int, St]           = range[St](1, 4).evalMap(prg)
    val state0: List[Int] ! St         = st0.toList
    val toRun: (Int, List[Int]) ! Pure = state(0)(state0)
    val o                              = run(toRun)
    o shouldBe (6, List(1, 3, 6))
