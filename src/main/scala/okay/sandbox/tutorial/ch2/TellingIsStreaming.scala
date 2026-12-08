package okay.sandbox.tutorial.ch2

import okay.*
import okay.std.*

/**
 * Tutorial: chapter 2 - Telling is streaming.
 *
 * A million-step program is a lazy value; readers stop where they have read enough (fold-until),
 * and `!.loop` is the tailRecM of programs.
 */
object TellingIsStreaming:

  def countdown(n0: Int): Unit ! Writer % Int =
    //   def loop[S, A, Es[_]](s: S)(f: S => Either[S, A] ! Es): A ! Es =
    !.loop(n0)((n: Int) =>
      if n == 0
      then {
        val o: Either[Int, Unit] ! Writer % Int = pure(Right[Int, Unit](()))
        o
      } else {
        val o: Either[Int, Unit] ! Writer % Int = Writer.tell(n).map(_ => Left(n - 1))
        o
      },
    )

  val first3: List[Int] = {
    val cDown: Unit ! Writer % Int = countdown(1000000)
    // def Gen.of[W](p: Unit ! okay.std.Writer % W): Gen[W] = ???
    val o: Gen[Int] = Gen.of(cDown)
    Gen.of(cDown).toLazyList.take(3).toList
  } // List(1000000, 999999, 999998)

  val found: Option[Int] =
    Gen.of(countdown(1000000)).foldUntil(using FoldUntil.find[Int](_ % 7 == 0)) // Some(999999)

  val foundInList: Option[Int] =
    List(3, 1, 4, 1, 5).foldUntilTo(using FoldUntil.find[Int](_ > 3)) // Some(4)

  // a LOOP whose state decides when to stop: !.loop, the tailRecM of programs
  val digits: Int ! Writer % Int =
    !.loop(2024)(n =>
      Writer.tell(n % 10).map(_ => if n < 10 then Right(1) else Left(n / 10)),
    )

  val told: (Seq[Int], Int) =
    digits.handle(Writer.log[Int]).run // (List(4, 2, 0, 2), 1)

  // Gen is a generator: the body runs to its next tell when asked
  val squares: Gen[Long] = Gen.unfold(1L)(i => Some((i, i + 1))).map(n => n * n)
  val sq3: List[Long]    = squares.take(3).toList // List(1, 4, 9)

  val fib: Gen[Long] = Gen.unfold((0L, 1L)) { case (a, b) => Some((a, (b, a + b))) }
  val fib11: Long    = fib.iterator.drop(10).next() // 55
