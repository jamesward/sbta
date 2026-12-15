package com.jamesward.sbta

import java.nio.file.Files

import zio.*
import zio.test.*

object LogViewSpec extends ZIOSpecDefault:

  private val output =
    (List("[info] compiling 3 Scala sources", "[warn] deprecated API", "timestamp=1 level=INFO message=\"served\"") ++
      (1 to 80).map(i => s"test line $i") ++ List("[error] boom", "+ FooSpec", "42 tests passed. 0 tests failed.")).mkString("\n")

  def spec = suite("LogView")(
    test("a short output is shown whole") {
      val short = "[info] welcome to sbt\n[info] app\n[success] Total time: 0 s"
      assertTrue(LogView.select(short, filter = None) == (short, false))
    },
    test("a long one shows its warnings and errors, and its last lines, once each, in order") {
      val lines = LogView.select(output, filter = None)._1.linesIterator.toList
      assertTrue(
        lines.head == "[warn] deprecated API",
        lines.size == 1 + LogView.Tail,
        lines.last == "42 tests passed. 0 tests failed.",
        lines.count(_ == "[error] boom") == 1,
        !lines.contains("test line 1"),
        !lines.exists(_.startsWith("timestamp=")),
      )
    },
    test("a filter selects the lines containing a match") {
      val filter = LogView.filter(Some("tests passed|✗|^\\+ ")).toOption.flatten
      assertTrue(
        LogView.select(output, filter)._1 == "+ FooSpec\n42 tests passed. 0 tests failed.",
        LogView.select(output, LogView.filter(Some("nothing like it")).toOption.flatten)._1.isEmpty,
      )
    },
    test("JVM startup notices (a fork's stderr, logged as [error]) are left out, counted; scripted's results are shown") {
      // As scripted's forked sbt prints them, many times over.
      val notices = List(
        "[error] Picked up JAVA_TOOL_OPTIONS: -Djavax.net.ssl.trustStore=/etc/ssl/certs/java/cacerts",
        "[error] NOTE: Picked up JDK_JAVA_OPTIONS: -Dsbt.override.build.repos=true",
        "[error] Picked up _JAVA_OPTIONS: -XX:+UnlockDiagnosticVMOptions",
        "[error] WARNING: A terminally deprecated method in sun.misc.Unsafe has been called",
        "[error] WARNING: sun.misc.Unsafe::objectFieldOffset has been called by scala.runtime.LazyVals$ (file:/x.jar)",
        "[error] WARNING: Please consider reporting this to the maintainers of class scala.runtime.LazyVals$",
        "[error] WARNING: sun.misc.Unsafe::objectFieldOffset will be removed in a future release",
        "[warn] WARNING: A restricted method in java.lang.System has been called",
        "[warn] WARNING: java.lang.System::load has been called by org.jline.nativ.JLineNativeLoader in an unnamed module",
        "[warn] WARNING: Use --enable-native-access=ALL-UNNAMED to avoid a warning for callers in this module",
        "[warn] WARNING: Restricted methods will be blocked in a future release unless native access is enabled",
      )
      val run = ((1 to 20).flatMap(i => notices :+ s"[info] Running scripted test $i") ++
        List("[info] + reload/basic", "[error] x reload/broken", "[error] (scripted) Failed tests: reload/broken")).mkString("\n")
      val filtered = LogView.select(run, LogView.filter(Some("\\[error\\]|\\+ ")).toOption.flatten)._1.linesIterator.toList
      // A long output: the result line of an early test is shown, not only the tail.
      val long     = (List("[info] + reload/first") ++ (1 to 100).map(i => s"[info] step $i")).mkString("\n") + "\n" + run
      val default  = LogView.select(long, None)._1.linesIterator.toList
      val left     = "(220 JVM startup notice lines left out"
      assertTrue(
        notices.forall(LogView.isJvmNotice),
        !LogView.isJvmNotice("[error] boom"),
        !LogView.isJvmNotice("[warn] WARNING: something else"),
        filtered.head.startsWith(left),
        filtered.tail == List("[info] + reload/basic", "[error] x reload/broken", "[error] (scripted) Failed tests: reload/broken"),
        default.head.startsWith(left),
        default.contains("[info] + reload/first"),
        !default.contains("[info] step 1"),
        !default.tail.exists(_.contains("Picked up")),
      )
    },
    test("an invalid filter is refused, saying why; an empty one is no filter") {
      assertTrue(
        LogView.filter(Some("[error")).left.toOption.exists(_.startsWith("`logFilter` is not a valid regular expression")),
        LogView.filter(Some("  ")) == Right(None),
      )
    },
    test("the whole output is saved, named relative to the build root, and logs are kept for a day or as the newest") {
      ZIO.attempt {
        val root    = Files.createTempDirectory("sbta-logs")
        val runtime = root.resolve("project/target/sbta")
        val views   = (1 to LogView.Kept + 5).map(i => LogView.of(runtime, root, s"testOnly Foo$i", output, None))
        val last    = views.last
        def logs()  = Files.list(runtime.resolve("logs")).count()
        val recent  = logs()
        // A day later, only the newest are kept.
        val dayAgo  = java.nio.file.attribute.FileTime.fromMillis(java.lang.System.currentTimeMillis() - LogView.KeptFor.toMillis - 60_000)
        Files.list(runtime.resolve("logs")).forEach(f => Files.setLastModifiedTime(f, dayAgo))
        LogView.of(runtime, root, "compile", output, None)
        assertTrue(
          recent == LogView.Kept + 5L,
          logs() == LogView.Kept.toLong,
          last.file.exists(f => f.startsWith("project/target/sbta/logs/") && f.endsWith("-testOnly-Foo35.log")),
          last.file.map(f => Files.readString(root.resolve(f))).contains(output),
          last.lines == output.linesIterator.size,
        )
      }
    },
  )
