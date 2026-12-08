package okay.sandbox.book

// algebra
case class Balance(account: String) extends Op[Long]

case class Move(from: String, to: String, amount: Long) extends Op[Unit]

case object Now extends Op[Long]

case class Refuse(why: String) extends Op[Nothing]

case class Choose[A](options: List[A]) extends Op[A]

// Program
object BankProgram:
  def pay(from: String, to: String, amount: Long): Prog[String] =
    for
      have <- Prog.ask(Balance(from))
      _ <-
        if have < amount then Prog.ask(Refuse(s"$from has $have, needs $amount")) else Prog.done(())
      _  <- Prog.ask(Move(from, to, amount))
      at <- Prog.ask(Now)
    yield s"moved $amount from $from to $to at $at"
// Handlers

final class InMemory(var balances: Map[String, Long]) extends Handler[String, String]:
  def done(a: String) = Prog.Done(a)

  def on[X](op: Op[X], rest: X => Prog[String]): Option[Prog[String]] = op match
    case Balance(a) => Some(rest(balances.getOrElse(a, 0L)))
    case Move(f, t, n) =>
      balances = balances.updated(f, balances(f) - n).updated(t, balances.getOrElse(t, 0L) + n)
      Some(rest(()))
    case _ => None

final class Refusals[A] extends Handler[A, Either[String, A]]:
  def done(a: A) = Prog.Done(Right(a))

  def on[X](op: Op[X], rest: X => Prog[Either[String, A]]): Option[Prog[Either[String, A]]] =
    op match
      case Refuse(why) => Some(Prog.Done(Left(why)))
      case _           => None

final class Journal[A](var lines: Vector[String] = Vector.empty) extends Handler[A, A]:
  def done(a: A) = Prog.Done(a)

  def on[X](op: Op[X], rest: X => Prog[A]): Option[Prog[A]] = op match
    case _: Balance | _: Move =>
      Some(Prog.Ask(
        op,
        (answer: X) => {
          lines :+= s"$op -> $answer"; rest(answer)
        },
      ))
    case _ => None
