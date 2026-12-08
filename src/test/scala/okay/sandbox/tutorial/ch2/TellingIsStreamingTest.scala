package okay.sandbox.tutorial.ch2

import org.junit.Test
import org.scalatest.matchers.should.Matchers.*

class TellingIsStreamingTest:

  import TellingIsStreaming.*

  @Test
  def `chapter 2: telling is streaming`(): Unit =
    first3 shouldBe List(1000000, 999999, 999998)
    found shouldBe Some(999999)
    foundInList shouldBe Some(4)
    told shouldBe (List(4, 2, 0, 2), 1)
    sq3 shouldBe List(1L, 4L, 9L)
    fib11 shouldBe 55L
