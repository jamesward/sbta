package com.jamesward.sbta

import java.nio.file.Files

import zio.*
import zio.test.*

object LogViewSpec extends ZIOSpecDefault:

  private val output =
    (List("[info] compiling 3 Scala sources", "[warn] deprecated API", "timestamp=1 level=INFO message=\"served\"") ++
      (1 to 40).map(i => s"test line $i") ++ List("[error] boom", "+ FooSpec", "42 tests passed. 0 tests failed.")).mkString("\n")

  def spec = suite("LogView")(
    test("a command that succeeded shows its warnings and errors only") {
      val (text, cut) = LogView.select(output, success = true, filter = None)
      assertTrue(text == "[warn] deprecated API\n[error] boom", !cut)
    },
    test("a command that failed also shows its last lines, once each, in order") {
      val lines = LogView.select(output, success = false, filter = None)._1.linesIterator.toList
      assertTrue(
        lines.head == "[warn] deprecated API",
        lines.size == 1 + LogView.FailureTail,
        lines.last == "42 tests passed. 0 tests failed.",
        lines.count(_ == "[error] boom") == 1,
        !lines.contains("test line 1"),
      )
    },
    test("a filter selects the lines containing a match, whatever the outcome") {
      val filter = LogView.filter(Some("tests passed|✗|^\\+ ")).toOption.flatten
      assertTrue(
        LogView.select(output, success = true, filter)._1 == "+ FooSpec\n42 tests passed. 0 tests failed.",
        LogView.select(output, success = true, LogView.filter(Some("nothing like it")).toOption.flatten)._1.isEmpty,
      )
    },
    test("an invalid filter is refused, saying why; an empty one is no filter") {
      assertTrue(
        LogView.filter(Some("[error")).left.toOption.exists(_.startsWith("`logFilter` is not a valid regular expression")),
        LogView.filter(Some("  ")) == Right(None),
      )
    },
    test("the whole output is saved, named relative to the build root, and only the newest logs are kept") {
      ZIO.attempt {
        val root    = Files.createTempDirectory("sbta-logs")
        val runtime = root.resolve("project/target/sbta")
        val views   = (1 to LogView.Kept + 5).map(i => LogView.of(runtime, root, s"testOnly Foo$i", output, success = true, None))
        val last    = views.last
        val logs    = Files.list(runtime.resolve("logs")).count()
        assertTrue(
          last.file.exists(f => f.startsWith("project/target/sbta/logs/") && f.endsWith("-testOnly-Foo35.log")),
          last.file.map(f => Files.readString(root.resolve(f))).contains(output),
          last.lines == output.linesIterator.size,
          logs == LogView.Kept.toLong,
        )
      }
    },
  )
