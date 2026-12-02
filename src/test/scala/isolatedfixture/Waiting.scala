package isolatedfixture

/** A program for the `Jobs` spec: says it's listening, then waits to be stopped. */
object Waiting:
  def main(args: Array[String]): Unit =
    println(s"starting ${args.mkString(" ")}")
    println(s"listening (MODE=${sys.env.getOrElse("MODE", "none")})")
    Thread.sleep(600_000)
