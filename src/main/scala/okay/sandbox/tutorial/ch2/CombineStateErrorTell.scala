package okay.sandbox.tutorial.ch2

import okay.*
import okay.sandbox.tutorial.ch1.ProgramIsValue
import okay.sandbox.tutorial.ch1.ProgramIsValue.RowOfTwoEffects
import okay.std.*

object CombineStateErrorTell:

  type RowOfThreeEffects = RowOfTwoEffects + (Writer % Int)

  def prg(i: Int): Long ! RowOfTwoEffects = ProgramIsValue.risky(i)
  def program(i:Int): Unit ! RowOfThreeEffects = {
    for
      _ <- TellingIsStreaming.countdown(1).at[RowOfThreeEffects]
      l <- ProgramIsValue.risky(i).at[RowOfThreeEffects]
      _ <- TellingIsStreaming.countdown(l.toInt).at[RowOfThreeEffects]
    yield ()
  }



