package okay.sandbox.simple

import okay.effects.*

// DSL
enum Counter[X]:
  case Tick extends Counter[Unit]
  case Peek extends Counter[Int]

// Comp builder
def tick[R[_]: Has[Counter]]: Unit ! R = perform[Counter](Counter.Tick)
def peek[R[_]: Has[Counter]]: Int ! R  = perform[Counter](Counter.Peek)

// Handler
def counting[R[_], Rest[_], A](p: A ! R)(using Split[Counter, R, Rest]): (Int, A) ! Rest =
  handle(
    p,
    0,
    new StatefulTailHandler[Counter, Int, Rest, A, (Int, A)]:
      def ret(n: Int, a: A) = pure((n, a))

      def answer[X](cell: Cell[Int], op: Counter[X]): X = op match
        case Counter.Tick => cell.set(cell.get + 1)
        case Counter.Peek => cell.get,
  )

object Main:

  @main def counterDemo(): Unit =
    val o = run(counting(tick[Counter].andThen(tick[Counter]).andThen(peek[Counter]))) // (2,2)
    println(s"o=$o")
