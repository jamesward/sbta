package com.jamesward.sbta

import java.nio.file.{ Files, Path, Paths }

import zio.*
import zio.test.*

object IsolatedSymbolIndexSpec extends ZIOSpecDefault:

  /** The kinds `glob-search` reports: `SymbolKind`'s ids. */
  private val SymbolIndexKinds = SymbolKind.values.map(_.id).toSet

  private def codePath(clazz: Class[?]): Path =
    Paths.get(clazz.getProtectionDomain.getCodeSource.getLocation.toURI)

  def spec = suite("IsolatedSymbolIndexSpec")(
    test("loads the bridge and TASTy Query outside sbt's Scala classloader") {
      ZIO.attempt {
        val entries = List(
          codePath(classOf[isolatedfixture.Probe]),
          codePath(classOf[scala.Option[?]]),
          codePath(classOf[scala.deriving.Mirror]),
        ).distinct
        val searchEntries = List(codePath(classOf[isolatedfixture.Probe]))
        val session = IsolatedSymbolIndex.open(entries, searchEntries, searchEntries, scala.util.Properties.versionNumberString)
        try
          // A cold search reads the classpath first and has a 10 s budget, which a loaded
          // machine (the launcher specs run alongside) can exceed: warm the index up.
          Iterator.range(0, 3).map(_ => session.globSearch("Option", Some("scala"), 1)).find(_.nonEmpty)
          val hits              = session.globSearch("Probe", Some("isolatedfixture"), 100)
          val limitedHits       = session.globSearch("*", Some("isolatedfixture"), 1)
          val dependencyHits    = session.globSearch("Option", Some("scala"), 100)
          val inspect           = session.inspect("isolatedfixture.Probe")
          val dependencyInspect = session.inspect("scala.Option")
          val dependencyLocation = session.location("scala.Option")
          val opaqueType        = session.inspect("isolatedfixture.Registry.Version")
          val alias             = session.inspect("isolatedfixture.Registry.Id")
          val nested            = session.inspect("isolatedfixture.Registry.Nested")
          val term              = session.inspect("isolatedfixture.Registry.default")
          val opaqueLocation    = session.location("isolatedfixture.Registry.Version")
          val probe             = session.inspect("isolatedfixture.Probe")
          val codec             = session.inspect("isolatedfixture.Codec")
          val codecCompanion    = session.inspect("isolatedfixture.Codec$")
          val pkg               = session.inspect("isolatedfixture")
          val pkgObject         = session.inspect("isolatedfixture.package")
          // The package isn't in this build's own entries (only Probe's directory is): a dependency's.
          val dependencyPackage = session.globSearch("*", Some("scala.deriving"), 100)
          val globbed           = session.globSearch("*Cod?c*", Some("isolatedfixture"), 100)
          val anchored          = session.globSearch("Prob*", Some("isolatedfixture"), 100)
          val all               = session.globSearch("*", Some("isolatedfixture"), 1000)
          val traits            = session.globSearch("*", Some("isolatedfixture"), 1000, Set("trait"))
          val packages          = session.globSearch("*fixture", None, 100, Set("package"))
          val valsAndMethods    = session.globSearch("*", Some("isolatedfixture"), 1000, Set("val", "method"))
          val qualified         = session.globSearch("isolatedfixture.Registry.Vers*", None, 100)
          val inObject          = session.globSearch("*", Some("isolatedfixture.Registry"), 100)
          val inDependencyObject = session.globSearch("scala.Option.when", None, 100)
          assertTrue(
            session.isIsolated,
            session.readerVersion.startsWith("1.10"), // the reader for this spec's Scala (3.10)
            session.runtimeScalaVersion == scala.util.Properties.versionNumberString,
            hits.exists(_.fqn.contains("isolatedfixture.Probe")),
            limitedHits.size <= 1,
            // Nothing of the build's own in `scala`: its symbols come from the classpath.
            dependencyHits.exists(_.fqn == "scala.Option"),
            dependencyPackage.exists(_.fqn == "scala.deriving.Mirror"),
            inspect.exists(_.contains("ping")),
            dependencyInspect.exists(_.contains("Option")),
            dependencyLocation.nonEmpty,
            // An opaque type in an object, with its companion's members.
            opaqueType.exists(_.startsWith("opaque type Version — isolatedfixture.Registry.Version")),
            opaqueType.exists(_.contains("companion object Version:")),
            opaqueType.exists(_.contains("def parse(s: String): Version")),
            opaqueType.exists(_.contains("extension (v: Version) def value: String")),
            alias.exists(_.startsWith("type Id = Long")),
            nested.exists(_.contains("def answer: Int")),
            term.exists(_.startsWith("val default: Version")),
            // Scala signatures, not TASTy's types.
            probe.exists(_.contains("def ping: String")),
            probe.exists(_.contains("def each[A](f: A => Unit)(using codec: Codec[A]): (A, Int)")),
            // A trait with its companion's givens, and the companion alone as `Codec$`.
            codec.exists(_.startsWith("trait Codec — isolatedfixture.Codec")),
            codec.exists(_.contains("def read(s: String): A")),
            codec.exists(_.contains("companion object Codec:")),
            codecCompanion.exists(_.startsWith("object Codec — isolatedfixture.Codec")),
            codecCompanion.exists(_.contains("given intCodec: Codec[Int]")),
            codecCompanion.exists(_.contains("given listCodec[A](using a: Codec[A]): Codec[List[A]]")),
            !codecCompanion.exists(_.contains("def read")),
            // A package: its types, then its top-level definitions.
            pkg.exists(_.startsWith("package isolatedfixture")),
            pkg.exists(_.contains("  class Probe")),
            pkg.exists(_.contains("  object Registry")),
            pkg.exists(_.contains("  trait Codec")),
            pkg.exists(_.contains("def greet(name: String): String")),
            pkg.exists(_.contains("given defaultProbe: Probe")),
            pkgObject == pkg,
            // A glob matches whole names (ignoring an object's `$`); a plain query, any containing it.
            globbed.exists(_.fqn == "isolatedfixture.Codec"),
            globbed.exists(_.fqn == "isolatedfixture.Codec$.intCodec"),
            !globbed.exists(_.fqn.endsWith(".read")),
            anchored.exists(_.fqn == "isolatedfixture.Probe"),
            !anchored.exists(_.fqn == "isolatedfixture.defaultProbe"),
            opaqueLocation.exists(_.contains("Probe.scala:")),
            // Kinds: packages only when asked for, and an object once (as `object`, not also its value).
            !all.exists(_.kind == "package"),
            all.exists(h => h.kind == "object" && h.fqn == "isolatedfixture.Registry$"),
            !all.exists(_.fqn == "isolatedfixture.Registry"),
            all.forall(h => SymbolIndexKinds.contains(h.kind)),
            !all.exists(_.fqn.endsWith("<init>")),
            traits.map(_.fqn) == List("isolatedfixture.Codec"),
            packages.map(h => (h.kind, h.fqn)) == List(("package", "isolatedfixture")),
            valsAndMethods.exists(h => h.kind == "val" && h.fqn == "isolatedfixture.Registry$.default"),
            valsAndMethods.exists(h => h.kind == "method" && h.fqn == "isolatedfixture.Probe.ping"),
            valsAndMethods.forall(h => h.kind == "val" || h.kind == "method"),
            // A qualified query, and an object as the scope: its members only.
            qualified.map(_.fqn).toSet == Set("isolatedfixture.Registry$.Version", "isolatedfixture.Registry$.Version$"),
            inObject.exists(_.fqn == "isolatedfixture.Registry$.default"),
            inObject.forall(_.fqn.startsWith("isolatedfixture.Registry")),
            inDependencyObject.map(_.fqn) == List("scala.Option$.when"),
          )
        finally session.close()
      }
    },
    test("get-usages finds a symbol's references in the build's code, each at its name") {
      ZIO.attempt {
        val own     = List(codePath(classOf[isolatedfixture.Probe]))
        val entries = (own ++ List(codePath(classOf[scala.Option[?]]), codePath(classOf[scala.deriving.Mirror]))).distinct
        val session = IsolatedSymbolIndex.open(entries, own, own, scala.util.Properties.versionNumberString)
        try
          def usages(fqn: String) = session.usages(fqn)
          // The source line of each usage, from its column: it starts with the symbol's name.
          def at(u: IsolatedSymbolIndex.Usage): String =
            Files.readAllLines(Paths.get(u.path)).get(u.line - 1).drop(u.column - 1)
          def lines(found: Option[List[IsolatedSymbolIndex.Usage]], file: String) =
            found.toList.flatten.filter(_.path.endsWith(file)).map(u => Files.readAllLines(Paths.get(u.path)).get(u.line - 1).trim)
          val ping    = usages("isolatedfixture.Probe.ping")
          val probe   = usages("isolatedfixture.Probe")
          val version = usages("isolatedfixture.Registry.Version")
          val greet   = usages("isolatedfixture.greet")
          val point   = usages("isolatedfixture.Point")
          val missing = usages("isolatedfixture.Nope")
          def source(fqn: String) = session.definitions(fqn).toList.flatten.map { d =>
            Files.readAllLines(Paths.get(d.path)).subList(d.startLine - 1, d.endLine).toArray.mkString("\n")
          }
          val pingSource  = source("isolatedfixture.Probe.ping")
          val codecSource = source("isolatedfixture.Codec")
          val greetSource = source("isolatedfixture.greet")
          val named   = List(ping -> "ping", probe -> "Probe", version -> "Version", greet -> "greet", point -> "Point")
          assertTrue(
            // A call, a call in a lambda, and a call to an override.
            lines(ping, "Uses.scala").toSet == Set(
              "def pinged: String = probe.ping",
              "def throughOverride: String = LoudProbe().ping",
              "def inLambda: List[String] = List(probe).map(_.ping)",
            ),
            // A type, a construction, a type test and a parent; in another file too.
            Set("val probe: Probe = Probe()", "case _: Probe => true", "class LoudProbe extends Probe:")
              .subsetOf(lines(probe, "Uses.scala").toSet),
            lines(probe, "Uses.scala").count(_ == "val probe: Probe = Probe()") == 2,
            lines(probe, "package.scala") == List("given defaultProbe: Probe = Probe()", "given defaultProbe: Probe = Probe()"),
            // A type argument and its companion's member; an import in an object, and what it imports.
            Set(
              "def versions: List[Version] = List(Version.parse(\"2\"), Registry.default)",
              "import isolatedfixture.Registry.Version",
              "def third: Version = Version.parse(\"3\")",
            ).subsetOf(lines(version, "Uses.scala").toSet),
            // Its own file's references, where it is defined.
            lines(version, "Probe.scala").contains("val default: Version = Version.parse(\"1\")"),
            lines(greet, "Uses.scala") == List("def greeting: String = greet(\"you\")"),
            // A case class: its type, its pattern and its `apply`, and nothing the compiler generated.
            Set("def xOf(p: Point): Int = p match", "case Point(x, _) => x", "val origin: Point = Point(0, 0)")
              .subsetOf(lines(point, "Uses.scala").toSet),
            named.forall((found, name) => found.exists(_.nonEmpty) && found.toList.flatten.forall(at(_).startsWith(name))),
            missing.isEmpty,
            // Definitions: a member (and its override isn't one), a trait with its companion, a top-level def.
            pingSource == List("  def ping: String = \"pong\""),
            codecSource.size == 2,
            codecSource.head.startsWith("trait Codec[A]:") && codecSource.head.contains("def read(s: String): A"),
            codecSource(1).startsWith("object Codec:") && codecSource(1).contains("given listCodec"),
            greetSource == List("def greet(name: String): String = s\"hello $name\""),
            session.definitions("isolatedfixture.Nope").isEmpty,
          )
        finally session.close()
      }
    },
    test("reader failures remain distinct from symbol misses") {
      ZIO.attempt {
        val entries = List(codePath(classOf[isolatedfixture.Probe]))
        SymbolIndexState.update("unsupported", entries, Vector("unsupported"), "3.11.0")
        val result = try SymbolIndexState.inspectResult("isolatedfixture.Probe")
        finally SymbolIndexState.shutdown()
        assertTrue(result match {
          case SymbolIndexState.QueryResult.Unavailable(message) =>
            message.contains("No embedded TASTy reader supports Scala 3.11")
          case _ => false
        })
      }
    },
    test("shutdown clears process-global isolated sessions") {
      ZIO.attempt {
        SymbolIndexState.shutdown()
        assertTrue(!SymbolIndexState.isReady, SymbolIndexState.activeReaderVersion.isEmpty)
      }
    },
  ) @@ TestAspect.sequential
end IsolatedSymbolIndexSpec
