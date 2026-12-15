package okay.sandbox.simple

import okay.effects.*
import okay.effects.std.*

case class Config(greeting: String, limit: Int)
// https://okay-effects.github.io/start.html
type Service[X] = (Reader % Config + Writer % String + State % Int)[X]

// the row named once; inside, the words need no types
object service extends std.On[Service]:
  def serve(user: String): String ! Service =
    for
      c <- ask[Config]
      n <- get
      reply <- if n >= c.limit then tell(s"refused $user: busy").as("try later")
      else put(n + 1).andThen(tell(s"served $user")).as(s"${c.greeting} $user")
    yield reply

  @main def serviceDemo(): Unit =
    val dayProgram: List[String] ! Service =
      for
        a <- service.serve("ann")
        b <- service.serve("bob")
        c <- service.serve("cid")
      yield List(a, b, c)

    val writerHandler: WriterHandler[String] = Writer.run[String]

    // the handlers: a config, a log collected, a counter from 0
    val readerConfig: ReaderHandler[Config] = Reader.run(Config("hello", 2))

    val st1: (Int, (List[String], List[String])) ! Pure = State.run(0)(
      writerHandler(
        readerConfig(dayProgram),
      ),
    )
    val o1: (Int, (List[String], List[String])) = run(st1)
    println(s"o1=$o1")
    // (2,(List(served ann, served bob, refused cid: busy),List(hello ann, hello bob, try later)))

    val readerConfig2: ReaderHandler[Config] = Reader.run(Config("hi", 5))
    val o2: (Int, (List[String], List[String])) = run(
      State.run(0)(
        writerHandler(
          readerConfig2(dayProgram),
        ),
      ),
    )
    println(s"o2=$o2")
    // (3,(List(served ann, served bob, served cid),List(hi ann, hi bob, hi cid)))

    val f: Int => Config => List[String] ! Service => (Int, (List[String], List[String])) ! Pure =
      s0 =>
        cfg =>
          prg =>
            State.run(s0)(
              writerHandler(
                Reader.run(cfg)(prg),
              ),
            )
    val o3 = run(f(1)(Config("Hello", 2))(dayProgram))
    println(s"o3=$o3")
    // o3=(2,(List(served ann, refused bob: busy, refused cid: busy),List(Hello ann, try later, try later)))
    //
