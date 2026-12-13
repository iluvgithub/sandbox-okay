package okay.sandbox.simple

import okay.effects.*

// DSL
enum Coin[X]:
  case Flip extends Coin[Boolean]

// comp helper
def flip[R[_]: Has[Coin]]: Boolean ! R = perform[Coin](Coin.Flip)

// handler
def outcomes[R[_], Rest[_], A](p: A ! R)(using Split[Coin, R, Rest]): List[A] ! Rest =
  handle(p,
    new Handler[Coin, Rest, A, List[A]]:
      def ret(a: A) = pure(List(a))

      def op[X](op: Coin[X], k: X => List[A] ! Rest) = op match
        case Coin.Flip =>
            for
              t <- k(true)
              f <- k(false)
            yield t ++ f
    )
