package okay.sandbox.simple
 
import okay.effects.*
import okay.effects.std.*
// Dsl
type Failing[X] = (Error % String)[X]

// constr
object Failing extends std.On[Failing]:
  def half(n: Int): Int ! Failing =
    if n % 2 == 0 then pure(n / 2)
    else raise(s"$n is odd")
