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
