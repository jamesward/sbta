package isolatedfixture

import isolatedfixture.Registry.Version

/** References for `get-usages` to find. */
object Uses:
  val probe: Probe = Probe()
  def pinged: String = probe.ping
  def versions: List[Version] = List(Version.parse("2"), Registry.default)
  def isProbe(a: Any): Boolean = a match
    case _: Probe => true
    case _        => false
  def throughOverride: String = LoudProbe().ping
  def inLambda: List[String] = List(probe).map(_.ping)
  def greeting: String = greet("you")
  def xOf(p: Point): Int = p match
    case Point(x, _) => x
  val origin: Point = Point(0, 0)

/** An import inside an object, where `get-usages` reads it. */
object Imports:
  import isolatedfixture.Registry.Version
  def third: Version = Version.parse("3")

class LoudProbe extends Probe:
  override def ping: String = "PONG"

case class Point(x: Int, y: Int)
