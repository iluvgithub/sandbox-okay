package okay.sandbox.book

// https://github.com/okay-effects/effects-book/blob/main/chapters/03-forty-lines.md
trait Op[A]

enum Prog[+A]:
  case Done(a: A)
  case Ask[X, A](op: Op[X], rest: X => Prog[A])
      extends Prog[A] // extends Prog[A] necessary here since Ask[X,A] has its own parameter X

  def flatMap[B](g: A => Prog[B]): Prog[B] = this match
    case Done(a)       => g(a)
    case Ask(op, rest) => Ask(op, x => rest(x).flatMap(g))

  def map[B](f: A => B): Prog[B] = flatMap(a => Done(f(a)))

object Prog:
  def ask[X](op: Op[X]): Prog[X] = Prog.Ask(op, Prog.Done(_))
  def done[A](a: A): Prog[A]     = Prog.Done(a)

trait Handler[A, B]:
  def done(a: A): Prog[B]
  def on[X](op: Op[X], rest: X => Prog[B]): Option[Prog[B]]

final class FixedClock[A](now: Long) extends Handler[A, A]:
  def done(a: A) = Prog.Done(a)

  def on[X](op: Op[X], rest: X => Prog[A]): Option[Prog[A]] = op match
    case Now => Some(rest(now))

final class AllChoices[A] extends Handler[A, List[A]]:
  def done(a: A) = Prog.Done(List(a))
  def on[X](op: Op[X], rest: X => Prog[List[A]]) = op match
    case Choose(options) =>
      val none: Prog[List[A]] = Prog.Done(List.empty[A])
      Some(options.foldLeft(none)((all, o) => all.flatMap(as => rest(o).map(as ++ _))))
    case _ => None

object ApplyHandler:
  def handle[A, B](h: Handler[A, B])(p: Prog[A]): Prog[B] = p match
    case Prog.Done(a) => h.done(a)
    case ask: Prog.Ask[x, a] =>
      val handled = (answer: x) => handle(h)(ask.rest(answer))
      h.on(ask.op, handled).getOrElse(Prog.Ask(ask.op, handled))

object Runner:

  def run[A](p: Prog[A]): A = p match
    case Prog.Done(a)    => a
    case Prog.Ask(op, _) => sys.error(s"nobody answers $op")
