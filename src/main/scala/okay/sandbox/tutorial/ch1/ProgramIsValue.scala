package okay.sandbox.tutorial.ch1

import okay.*
import okay.std.*

/**
 * https://github.com/okay-effects/okay/blob/master/docs/tutorial.md
 *
 * Tutorial: chapter 1 - A program is a value.
 *
 * `import okay.*` is the machine's facade -- the same words (`!`, `%`, `+`, `handle`, `run`,
 * `perform`, `raise`, `State`, `Writer`, `Throws`) over the kernel program (`okay.freer.*` is the
 * classic's spelling of the same words).
 *
 * A program is a value: nothing executes until a handler is installed and `run` pulls the answer.
 */
object ProgramIsValue:

  val prog: Long ! (State % Int) =
    for
      x <- State.get[Int]
      _ <- State.set(x + 40)
      y <- State.get[Int]
    yield y + 2L

  // show explicitly all types
  val running: (Long ! State % Int) => (Int, Long) = State.run(0)
  val ran: (Int, Long)                             = running(prog) // (40, 42L)
  // variant
  val init: Handler[State % Int, [A] =>> (Int, A)] = State(0)
  val ranViaHandle: (Int, Long)                    = prog.handle(init).run // (40, 42L)

  // signatures union freely
  type RowOfTwoEffects = State % Int + Throws % String

  def risky(n: Int): Long ! RowOfTwoEffects =
    if n < 0 then {
      val error: Long ! (Throws % String) = raise[String, Long]("negative")
      error.at[RowOfTwoEffects]
    } else {
      val state: Long ! State % Int = State.update[Int, Long](x => (x + n + 1L, x + n))
      state.at[RowOfTwoEffects]
    }

  val both: Either[String, (Int, Long)] =
    risky(5)
      .handle(State(0))
      .handle(Throws.either[String])
      .run // Right((5, 6L))

  def bothWithTypeDecomposition: Either[String, (Int, Long)] =
    val noRisk: Long ! RowOfTwoEffects = risky(5)

    val stateHandler2: Handler[State % Int, [A] =>> (Int, A)] = State(2) //
    val solveStatePart: (Int, Long) ! Throws % String         = risky(5).handle(stateHandler2)

    val errHandler: Handler[Throws % String, [A] =>> Either[String, A]] = Throws.either[String]
    val finalSolution: Either[String, (Int, Long)] ! Pure = solveStatePart.handle(errHandler)
    finalSolution.run

  def bothWithTypeDecompositionReverseOrder: Either[String, (Int, Long)] =
    val noRisk: Long ! RowOfTwoEffects                                  = risky(5)
    val errHandler: Handler[Throws % String, [A] =>> Either[String, A]] = Throws.either[String]
    val solveErrPart: Either[String, Long] ! (State % Int) = risky(5).handle(errHandler)

    val stateHandler1: Handler[State % Int, [A] =>> (Int, A)] = State(1) //
    val solveStatePart: (Int, Long) ! Throws % String         = risky(5).handle(stateHandler1)

    val finalSolution: Either[String, (Int, Long)] ! Pure = solveStatePart.handle(errHandler)
    finalSolution.run

  val bothBad: Either[String, (Int, Long)] =
    risky(-3)
      .handle(State(0)) // Handler[State % Int, [A] =>> (Int, A)]
      .handle(Throws.either[String])
      .run // Left("negative")

  val bothBadReverse: (Int, Either[String, Long]) =
    risky(-3)
      .handle(Throws.either[String]) // Handler[Throws % String
      .handle(State(0))              // Handler[State % Int, [A] =>> (Int, A)]
      .run                           // Left("negative")
