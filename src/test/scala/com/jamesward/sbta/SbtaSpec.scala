package com.jamesward.sbta

import zio.*
import zio.json.*
import zio.json.ast.Json
import zio.test.*

import java.io.{ BufferedInputStream, EOFException, InputStream, OutputStream }
import java.net.{ StandardProtocolFamily, UnixDomainSocketAddress }
import java.nio.channels.{ Channels, ServerSocketChannel, SocketChannel }
import java.nio.charset.StandardCharsets
import java.nio.file.{ Files, Path }

object SbtaSpec extends ZIOSpecDefault:

  // ---- a fake sbt server: LSP framing on a Unix domain socket ----

  private def readMessage(in: InputStream): Json =
    def line(): String =
      val b = StringBuilder()
      var c = in.read()
      while c != -1 && c != '\n' do { if c != '\r' then b.append(c.toChar); c = in.read() }
      if c == -1 then throw EOFException()
      b.toString
    var length = -1
    var l      = line()
    while l.nonEmpty do
      if l.toLowerCase.startsWith("content-length:") then length = l.drop(15).trim.toInt
      l = line()
    String(in.readNBytes(length), StandardCharsets.UTF_8).fromJson[Json].toOption.get

  private def write(out: OutputStream, message: String): Unit = out.synchronized {
    val body = message.getBytes(StandardCharsets.UTF_8)
    out.write(s"Content-Length: ${body.length}\r\n\r\n".getBytes(StandardCharsets.US_ASCII))
    out.write(body)
    out.flush()
  }

  private def field(m: Json, name: String): Option[Json] = m.asObject.flatMap(_.get(name))
  private def str(m: Json, name: String): String         = field(m, name).collect { case Json.Str(s) => s }.getOrElse("")

  /**
   * Serves connections one after another: what a real sbt does for initialize, attach,
   * exec, cancel and reboot. Returns the socket and the requests seen.
   */
  private def fakeSbt(dir: Path, dropFirstAttach: Boolean = false): (Path, java.util.concurrent.ConcurrentLinkedQueue[String]) =
    val socket = dir.resolve("sock")
    val seen   = java.util.concurrent.ConcurrentLinkedQueue[String]()
    val server = ServerSocketChannel.open(StandardProtocolFamily.UNIX)
    server.bind(UnixDomainSocketAddress.of(socket))
    var dropAttach = dropFirstAttach
    lazy val thread = Thread { () =>
      try
        while true do
          val channel = server.accept()
          try serve(channel)
          catch case _: Exception => ()
          finally channel.close()
      catch case _: Exception => ()
      finally server.close()
    }
    def serve(channel: java.nio.channels.SocketChannel): Unit =
      val in      = BufferedInputStream(Channels.newInputStream(channel))
      val out     = Channels.newOutputStream(channel)
      var running: Option[String] = None
      var open                    = true
      while open do
          val m      = readMessage(in)
          val method = str(m, "method")
          val id     = field(m, "id").map(_.toJson).getOrElse("null")
          if method.nonEmpty then seen.add(method)
          method match
            case "initialize" => write(out, s"""{"jsonrpc":"2.0","id":$id,"result":{"capabilities":{}}}""")
            case "sbt/attach" if dropAttach =>
              // As sbt 1 when the attach is read before the new channel is registered: no answer.
              dropAttach = false
            case "sbt/attach" =>
              // sbt asks the attached client about its terminal before answering.
              write(out, """{"jsonrpc":"2.0","id":"q1","method":"sbt/terminalPropertiesQuery","params":""}""")
              val answer = readMessage(in)
              seen.add("answered:" + field(answer, "result").flatMap(r => field(r, "isAnsiSupported")).map(_.toJson).getOrElse("?"))
              write(out, s"""{"jsonrpc":"2.0","id":$id,"result":""}""")
            case "sbt/exec" =>
              val command = str(field(m, "params").get, "commandLine")
              val bytes   = s"[info] running $command\n\u001b[31mred\u001b[0m\n".getBytes(StandardCharsets.UTF_8).map(_.toInt).mkString(",")
              write(out, s"""{"jsonrpc":"2.0","method":"sbt/systemOut","params":[$bytes]}""")
              write(out,
                s"""{"jsonrpc":"2.0","method":"build/publishDiagnostics","params":{"textDocument":{"uri":"${dir.resolve("A.scala").toUri}"},
                   |"buildTarget":{"uri":"x"},"diagnostics":[{"range":{"start":{"line":2,"character":4},"end":{"line":2,"character":6}},
                   |"severity":1,"message":"Found: \\u001b[32mString\\u001b[0m"}],"reset":true}}""".stripMargin.replace("\n", ""))
              command match
                case "fail" => write(out, s"""{"jsonrpc":"2.0","id":$id,"error":{"code":-32603,"message":"(Compile / compile) Compilation failed"}}""")
                // What sbt answers for a command that failed (a parse error, a failed task).
                case "fail-quietly" => write(out, s"""{"jsonrpc":"2.0","id":$id,"error":{"code":-33000,"message":""}}""")
                // scalac under -Werror: an error with no position, which BSP doesn't report.
                case "fail-werror" =>
                  val lines = "[error] No warnings can be incurred under -Werror (or -Xfatal-warnings)\n[error] one error found\n"
                    .getBytes(StandardCharsets.UTF_8).map(_.toInt).mkString(",")
                  write(out, s"""{"jsonrpc":"2.0","method":"sbt/systemOut","params":[$lines]}""")
                  write(out, s"""{"jsonrpc":"2.0","id":$id,"error":{"code":-33000,"message":""}}""")
                case "fail-tests" =>
                  val summary = "[error] (Test / testFull) sbt.TestsFailedException: Tests unsuccessful\n"
                    .getBytes(StandardCharsets.UTF_8).map(_.toInt).mkString(",")
                  write(out, s"""{"jsonrpc":"2.0","method":"sbt/systemOut","params":[$summary]}""")
                  write(out, s"""{"jsonrpc":"2.0","id":$id,"error":{"code":-33000,"message":""}}""")
                case reboot if reboot.startsWith("reboot") =>
                  // As sbt's CommandExchange.reboot: tell the channel what's left of the line, close it,
                  // and write active.json anew when the (same JVM's) new server is up.
                  val rest = reboot.split(';').drop(1).map(_.trim).mkString(";")
                  write(out, s"""{"jsonrpc":"2.0","method":"shutdown","params":[true,[${id},"$rest"]]}""")
                  open = false
                  Thread.sleep(50)
                  writeActive(dir, socket)
                // More output than a session keeps in memory, in many writes, as a long test run.
                case "flood" =>
                  (1 to 3000).foreach { i =>
                    val line = s"+ test-$i ${"x" * 100}\n".getBytes(StandardCharsets.UTF_8).map(_.toInt).mkString(",")
                    write(out, s"""{"jsonrpc":"2.0","method":"sbt/systemOut","params":[$line]}""")
                  }
                  write(out, s"""{"jsonrpc":"2.0","id":$id,"result":{"status":"Done","exitCode":0}}""")
                case "slow" => running = Some(id) // answered when cancelled
                case "queued" =>
                  // As sbt 2 for a command waiting behind another channel's.
                  write(out, """{"jsonrpc":"2.0","method":"sbt/exec","params":{"status":"Queued","message":"Queued: waiting for: compile"}}""")
                  write(out, s"""{"jsonrpc":"2.0","id":$id,"result":{"status":"Done","exitCode":0}}""")
                case "reload-broken" =>
                  // As sbt's doLoadFailed: the error and the prompt, then a read of the channel's stdin.
                  val prompt = s"[error] build.sbt:3: error: not found: noSuchSetting\n[warn] ${Session.LoadFailedPrompt}\n"
                    .getBytes(StandardCharsets.UTF_8).map(_.toInt).mkString(",")
                  write(out, s"""{"jsonrpc":"2.0","method":"sbt/systemOut","params":[$prompt]}""")
                  write(out, """{"jsonrpc":"2.0","method":"sbt/readSystemIn","params":""}""")
                  running = Some(id)
                case _      => write(out, s"""{"jsonrpc":"2.0","id":$id,"result":{"status":"Done","exitCode":0}}""")
            case "sbt/systemIn" =>
              val byte = field(m, "params").collect { case Json.Num(n) => n.intValue.toChar }.getOrElse('?')
              seen.add(s"systemIn:$byte")
              // (i)gnore: sbt keeps the previous build and the command completes.
              if byte == 'i' then running.foreach(r => write(out, s"""{"jsonrpc":"2.0","id":$r,"result":{"status":"Done","exitCode":0}}"""))
            case "sbt/cancelRequest" =>
              write(out, s"""{"jsonrpc":"2.0","id":$id,"result":{"status":"Task cancelled"}}""")
              running.foreach(r => write(out, s"""{"jsonrpc":"2.0","id":$r,"error":{"code":-33000,"message":"slow"}}"""))
            case _ => ()
    thread.setDaemon(true)
    thread.start()
    (socket, seen)

  /** `project/target/active.json`, as sbt writes it when its server starts. */
  private def writeActive(dir: Path, socket: Path): Unit =
    Files.createDirectories(dir.resolve("project/target"))
    val file = dir.resolve("project/target/active.json")
    Files.deleteIfExists(file)
    Files.writeString(file, s"""{"uri":"local://$socket"}""")

  private def withBuild[A](f: Path => A): A =
    val dir = Files.createTempDirectory("sbta-spec")
    try f(dir)
    finally
      Files.walk(dir).sorted(java.util.Comparator.reverseOrder()).forEach(p => Files.deleteIfExists(p))

  private def session(dir: Path, socket: Path): Session =
    Session.open(SbtServer(dir, StartMode.Never, _ => ()), socket, _ => ())

  def spec = suite("sbta")(
    test("a session attaches as a plain terminal and collects a command's output and diagnostics") {
      withBuild { dir =>
        val (socket, seen) = fakeSbt(dir)
        val s = session(dir, socket)
        try
          val r = s.exec("compile")
          assertTrue(
            r.success,
            r.output == "[info] running compile\nred\n",
            r.diagnostics == List(Diagnostic("error", Some("A.scala"), Some(3), Some(4), "Found: String")),
            seen.contains("answered:false"),
            seen.contains("sbt/attach"),
          )
        finally s.close()
      }
    },
    test("a long command's output is kept in memory only at its end, and its log file has all of it, until the session closes") {
      withBuild { dir =>
        val (socket, _) = fakeSbt(dir)
        val s = session(dir, socket)
        val (r, view, spool, logged) =
          try
            val r    = s.exec("flood")
            val view = LogView.of(dir.resolve("project/target/sbta"), dir, "flood", r.output, None, r.outputFile, "program output\n")
            (r, view, r.outputFile, view.file.map(f => Files.readString(dir.resolve(f))).getOrElse(""))
          finally s.close()
        val lines = logged.linesIterator.toList
        assertTrue(
          r.success,
          r.outputTruncated,
          r.output.length <= Session.MaxOutput,
          !r.output.contains("+ test-1 "),
          r.output.contains("+ test-3000 "),
          spool.isDefined,
          !spool.exists(Files.exists(_)), // deleted when the session closed
          lines.head == "[info] running flood",
          lines.count(_.startsWith("+ test-")) == 3000,
          lines.last == "program output",
          view.lines == lines.size,
          !logged.contains("\u001b"),
        )
      }
    },
    test("an sbt/attach that sbt drops (read before it registered the channel) is sent again") {
      withBuild { dir =>
        val (socket, seen) = fakeSbt(dir, dropFirstAttach = true)
        val s = session(dir, socket)
        try
          val r = s.exec("compile")
          assertTrue(r.success, seen.toArray(Array.empty[String]).count(_ == "sbt/attach") == 2, seen.contains("answered:false"))
        finally s.close()
      }
    },
    test("`reboot`: sbt closes the channel, and the session reconnects to the new server and runs the rest of the line there") {
      withBuild { dir =>
        val (socket, seen) = fakeSbt(dir)
        writeActive(dir, socket)
        val s = session(dir, socket)
        try
          val alone = s.exec("reboot")
          val rest  = s.exec("reboot; compile")
          val next  = s.exec("compile")
          assertTrue(
            alone.success,
            alone.output.contains("sbt rebooted"),
            rest.success,
            rest.commandLine == "reboot; compile",
            rest.output.contains("sbt rebooted"),
            rest.output.contains("[info] running compile"), // on the new connection
            next.success, // the session stays connected to the new server
            seen.toArray(Array.empty[String]).count(_ == "initialize") == 3,
          )
        finally s.close()
      }
    },
    test("a command that fails with sbt's generic error is reported as failed (not as a parse error)") {
      withBuild { dir =>
        val (socket, _) = fakeSbt(dir)
        val s = session(dir, socket)
        try
          val r = s.exec("fail-quietly")
          assertTrue(!r.success, r.error.contains("the command failed (see the log for sbt's error)"))
        finally s.close()
      }
    },
    test("a failed command's status says which tasks failed, or why sbt couldn't parse it, from its output") {
      // As sbt 2 and sbt 1 print them.
      val tests = """[info] Passed: Total 67, Failed 1, Errors 0, Passed 66
                    |[error] Failed tests:
                    |[error] \tdemo.RealCliSpec
                    |[error] (Test / testFull) sbt.TestsFailedException: Tests unsuccessful
                    |[error] elapsed time: 12 s (0:00:12.0)""".stripMargin
      val aggregate = """[error] (leaf / Test / test) sbt.TestsFailedException: Tests unsuccessful
                        |[error] (app / Compile / compileIncremental) Compilation failed
                        |[error] Total time: 3 s, completed Oct 30, 2026""".stripMargin
      val parse = """[error] Not a valid command: nosuchcommand
                    |[error] Not a valid project ID: nosuchcommand
                    |[error] nosuchcommand
                    |[error]              ^""".stripMargin
      assertTrue(
        Session.failureSummary(tests).contains("(Test / testFull) sbt.TestsFailedException: Tests unsuccessful"),
        Session.failureSummary(aggregate).contains(
          "(leaf / Test / test) sbt.TestsFailedException: Tests unsuccessful; (app / Compile / compileIncremental) Compilation failed"
        ),
        Session.failureSummary(parse).contains("Not a valid command: nosuchcommand"),
        Session.failureSummary("[info] done\n[error] elapsed time: 1 s").isEmpty,
      )
    },
    test("a chain whose tests fail reports the failed task, not a parse error") {
      withBuild { dir =>
        val (socket, _) = fakeSbt(dir)
        val s = session(dir, socket)
        try
          val r = s.exec("fail-tests")
          assertTrue(!r.success, r.error.contains("(Test / testFull) sbt.TestsFailedException: Tests unsuccessful"))
        finally s.close()
      }
    },
    test("a failed command reports sbt's message") {
      withBuild { dir =>
        val (socket, _) = fakeSbt(dir)
        val s = session(dir, socket)
        try
          val r = s.exec("fail")
          assertTrue(!r.success, r.error.contains("(Compile / compile) Compilation failed"))
        finally s.close()
      }
    },
    test("a compile that fails under -Werror counts the failure as an error with no position") {
      withBuild { dir =>
        val (socket, _) = fakeSbt(dir)
        val s = session(dir, socket)
        try
          val failed = s.exec("fail-werror")
          val ok     = s.exec("compile")
          val fatal  = Diagnostic("error", None, None, None, "No warnings can be incurred under -Werror (or -Xfatal-warnings)")
          assertTrue(!failed.success, failed.diagnostics.contains(fatal), !ok.diagnostics.contains(fatal))
        finally s.close()
      }
    },
    test("with --start=never, an environment change that needs a restart is refused before sbt is shut down") {
      withBuild { dir =>
        val (socket, seen) = fakeSbt(dir)
        writeActive(dir, socket)
        val server = SbtServer(dir, StartMode.Never, _ => ())
        val refused = scala.util.Try(server.withEnvironment(Map("SBTA_SPEC_UNSET_VAR" -> Some("1"))))
        // Read before the directory is deleted (assertTrue evaluates lazily).
        val running   = server.socket().isDefined
        val unchanged = server.withEnvironment(Map("PATH" -> Option(java.lang.System.getenv("PATH"))))
        val execs     = seen.contains("sbt/exec")
        assertTrue(
          refused.failed.toOption.exists(_.getMessage.contains("--start=never")),
          !execs, // no `shutdown`
          running,
          unchanged.isEmpty, // nothing to change
        )
      }
    },
    test("a failed build load: sbt's retry/quit prompt is answered with (i)gnore, and the command fails with the load error") {
      withBuild { dir =>
        val (socket, seen) = fakeSbt(dir)
        val server = SbtServer(dir, StartMode.Never, _ => ())
        val s = Session.open(server, socket, _ => ())
        try
          val r      = s.exec("reload-broken")
          val noted  = server.brokenBuildNote
          val next   = s.exec("compile")
          val still  = server.brokenBuildNote
          val reload = s.exec("reload")
          assertTrue(
            seen.contains("systemIn:i"),
            !r.success,
            r.error.exists(e => e.contains("the build failed to load") && e.contains("not found: noSuchSetting")),
            r.output.contains("not found: noSuchSetting"),
            !r.output.contains("(r)etry"),
            next.success, // the flag is per command
            noted.exists(_.contains("not found: noSuchSetting")),
            still == noted, // noted on every result until the build loads
            reload.success,
            server.brokenBuildNote.isEmpty,
          )
        finally s.close()
      }
    },
    test("interrupting a running command asks sbt to cancel it") {
      ZIO.succeed(Files.createTempDirectory("sbta-spec")).flatMap { dir =>
        val (socket, seen) = fakeSbt(dir)
        val s = session(dir, socket)
        for
          fiber <- ZIO.attemptBlockingInterrupt(s.exec("slow")).fork
          // Polled, not timed: on a loaded machine (CI) the fake server can lag behind.
          _     <- ZIO.succeed(seen.contains("sbt/exec")).repeatUntil(identity).delay(50.millis).timeout(10.seconds)
          _     <- fiber.interrupt
          _     <- ZIO.succeed(seen.contains("sbt/cancelRequest")).delay(50.millis).repeatUntil(identity).timeout(10.seconds)
          _     <- ZIO.succeed(s.close())
        yield assertTrue(seen.contains("sbt/cancelRequest"))
      }
    } @@ TestAspect.withLiveClock,
    test("the symbol tools' misses say how to name a symbol, what glob-search covers, and where dependency sources are") {
      val notFound = CodeTools.notFound("com.example.Nope", docsTools = true)
      val noDocs   = CodeTools.notFound("com.example.Nope")
      val none     = CodeTools.noMatches("*Codec*", Some("com.example"), docsTools = true)
      assertTrue(
        notFound.startsWith("symbol not found: com.example.Nope. "),
        notFound.contains("`Service$` for just its companion"),
        notFound.contains("a package (with its top-level definitions) as `com.example`"),
        notFound.contains("`symbol_to_artifact`"),
        notFound.contains("`get_source_file`"),
        !noDocs.contains("get_source_file"),
        none.startsWith("no symbols matching '*Codec*' in `com.example`. "),
        none.contains("a dependency's package only when given as `inPackage`"),
        none.contains("`list_source_files`"),
      )
    },
    test("a definition's source starts at the doc comment and annotations right above it") {
      val lines = Vector("package a", "", "/** Says hi.", "  * Twice.", "  */", "@deprecated(\"no\")", "def hi = 1", "val x = 2", "// note", "def y = 3")
      assertTrue(
        CodeTools.withPreamble(lines, 7) == 3,
        CodeTools.withPreamble(lines, 8) == 8,
        CodeTools.withPreamble(lines, 10) == 10,
        CodeTools.withPreamble(lines, 1) == 1,
      )
    },
    test("glob-search takes `pattern` for `query`, which agents use from other search tools, and advertises `query`") {
      import com.jamesward.ziohttp.mcp.*
      val input   = summon[McpInput[McpMain.GlobSearchArgs]]
      val aliased = input.decode(Some(Json.Obj("pattern" -> Json.Str("*Version*"), "inPackage" -> Json.Str("com.example"))))
      val named   = input.decode(Some(Json.Obj("query" -> Json.Str("*Version*"))))
      val properties = input.jsonSchema.get("properties").flatMap(_.asObject).map(_.fields.map(_._1).toList)
      assertTrue(
        aliased.toOption.map(a => (a.query, a.inPackage)).contains(("*Version*", Some("com.example"))),
        named.toOption.map(a => (a.query, a.inPackage)).contains(("*Version*", None)),
        properties.contains(List("query", "inPackage", "kinds")),
        input.decode(Some(Json.Obj("query" -> Json.Str("*"), "kinds" -> Json.Arr(Json.Str("class"), Json.Str("trait")))))
          .toOption.flatMap(_.kinds).contains(List(SymbolKind.Class, SymbolKind.Trait)),
        input.decode(Some(Json.Obj("query" -> Json.Str("*"), "kinds" -> Json.Arr(Json.Str("function"))))).isLeft,
      )
    },
    test("the log says what each command did: run and finished, queued, still running with its last output, and cancelled with its output") {
      withBuild { dir =>
        val (socket, seen) = fakeSbt(dir)
        val lines = java.util.concurrent.ConcurrentLinkedQueue[String]()
        val s = Session.open(SbtServer(dir, StartMode.Never, _ => ()), socket, line => { lines.add(line); () },
          statusEvery = java.time.Duration.ofMillis(100))
        try
          s.exec("compile")
          s.exec("fail")
          s.exec("queued")
          val caller = Thread(() => { try s.exec("slow") catch case _: Exception => (); () })
          caller.start()
          val deadline = java.lang.System.nanoTime() + 10_000_000_000L
          def logged(p: String => Boolean) = lines.toArray(Array.empty[String]).exists(p)
          while !logged(_.contains("still running")) && java.lang.System.nanoTime() < deadline do Thread.sleep(10)
          caller.interrupt()
          caller.join(10_000)
          val log = lines.toArray(Array.empty[String]).toList
          def has(p: String => Boolean) = assertTrue(log.exists(p))
          has(l => l.startsWith("running `compile` (sbta-")) &&
            has(l => l.matches("`compile` succeeded in \\d+ ms")) &&
            has(l => l.startsWith("`fail` failed ((Compile / compile) Compilation failed) in ")) &&
            has(_ == "sbt queued the request: Queued: waiting for: compile") &&
            has(l => l.matches("`slow` \\(sbta-\\d+\\) still running after 0 s; last output: red")) &&
            has(l => l.matches("(?s)`slow` \\(sbta-\\d+\\) cancelled after \\d+ s; its last output:\n\\[info\\] running slow\nred")) &&
            has(_.startsWith("cancelling sbt request sbta-"))
        finally s.close()
      }
    },
    test("repeated interrupts (as ZIO's attemptBlockingInterrupt sends) don't close the connection before the cancel is sent") {
      withBuild { dir =>
        val (socket, seen) = fakeSbt(dir)
        val s = session(dir, socket)
        try
          val caller = Thread(() => { try s.exec("slow") catch case _: Exception => (); () })
          caller.start()
          val deadline = java.lang.System.nanoTime() + 10_000_000_000L
          while !seen.contains("sbt/exec") && java.lang.System.nanoTime() < deadline do Thread.sleep(5)
          // Keep interrupting until the call returns, like ZIO's interruptThread.
          while caller.isAlive && java.lang.System.nanoTime() < deadline do
            caller.interrupt()
            Thread.sleep(0, 100_000)
          caller.join(1000)
          while !seen.contains("sbt/cancelRequest") && java.lang.System.nanoTime() < deadline do Thread.sleep(5)
          assertTrue(seen.contains("sbt/cancelRequest"))
        finally s.close()
      }
    },
    test("JUnit XML: failures keep their line breaks, without sbt's fork wrappers or colour codes") {
      withBuild { dir =>
        val file = dir.resolve("TEST-demo.FailSpec.xml")
        Files.writeString(
          file,
          """<?xml version='1.0' encoding='UTF-8'?>
            |<testsuite name="demo.FailSpec" tests="3" errors="0" failures="1" skipped="1">
            |  <testcase classname="demo.FailSpec" name="good" time="0.015"></testcase>
            |  <testcase classname="demo.FailSpec" name="bad" time="0.037">
            |    <failure message="flattened" type="x">sbt.internal.worker1.ForkTestMain$ForkError: sbt.internal.worker1.PersistedException: munit.ComparisonFailException: FailSpec.scala:4
            |[7m4:  test("bad")[0m
            |the answer is wrong
            |	at munit.FunSuite.assertEquals(FunSuite.scala:11)</failure>
            |  </testcase>
            |  <testcase classname="demo.FailSpec" name="later" time="0"><skipped/></testcase>
            |</testsuite>""".stripMargin,
        )
        val cases = TestReports.parse(file)
        assertTrue(
          cases.map(_.status) == List("passed", "failed", "skipped"),
          cases(1).message.contains("munit.ComparisonFailException: FailSpec.scala:4\n4:  test(\"bad\")\nthe answer is wrong"),
          cases(1).durationMs.contains(37L),
        )
      }
    },
    test("reports are found under target directories, newer than the run's start") {
      withBuild { dir =>
        val reports = dir.resolve("target/out/jvm/scala-3.3.7/app/test-reports")
        Files.createDirectories(reports)
        val xml = """<testsuite name="S"><testcase classname="S" name="t" time="0.001"/></testsuite>"""
        Files.writeString(reports.resolve("TEST-S.xml"), xml)
        val old = reports.resolve("TEST-Old.xml")
        Files.writeString(old, xml)
        Files.setLastModifiedTime(old, java.nio.file.attribute.FileTime.fromMillis(1000))
        val found = TestReports.since(dir, java.lang.System.currentTimeMillis() - 60_000)
        assertTrue(found.suites == 1, found.cases.map(_.suite) == List("S"))
      }
    },
    test("the committed ./sbta and ./sbta.bat are what `sbtaInstall` writes (run it after changing the scripts)") {
      val expected = Path.of(sys.props("sbta.installExpected"))
      val base     = Path.of(sys.props("sbta.base"))
      def same(name: String) = Files.mismatch(expected.resolve(name), base.resolve(name)) == -1L
      assertTrue(same("sbta"), same("sbta.bat"))
    },
    test("--setup print: a config that starts this build's server from any directory, changing no file") {
      withBuild { dir =>
        val text   = Setup.printed(dir, Some("/opt/sbta/sbta"))
        val server = text.fromJson[Json].toOption.flatMap(j => field(j, "mcpServers")).flatMap(s => field(s, "sbta"))
        val bare   = Setup.printed(dir, None)
        val files  = Files.list(dir).count()
        assertTrue(
          server.flatMap(s => field(s, "command")).contains(Json.Str("/opt/sbta/sbta")),
          server.flatMap(s => field(s, "args")).contains(
            Json.Arr(Json.Str("--mcp"), Json.Str(s"--project-dir=${dir.toAbsolutePath.normalize}"))
          ),
          server.flatMap(s => field(s, "timeout")).contains(Json.Num(1800000)),
          bare.contains("\"./sbta\""),
          files == 0L,
        )
      }
    },
    test("--setup adds the sbta server to each client's config, keeping what's there, and is idempotent") {
      withBuild { dir =>
        Files.writeString(dir.resolve(".mcp.json"), """{"mcpServers":{"other":{"command":"x"}},"extra":1}""")
        val first  = Setup.run(dir, List(Setup.Client.Claude, Setup.Client.Kiro, Setup.Client.Cursor))
        val second = Setup.run(dir, List(Setup.Client.Claude, Setup.Client.Kiro, Setup.Client.Cursor))
        def json(p: String) = Files.readString(dir.resolve(p)).fromJson[Json].toOption.get
        def server(p: String, name: String) = field(field(json(p), "mcpServers").get, name)
        // Read before the directory is deleted (assertTrue evaluates lazily).
        val other    = server(".mcp.json", "other")
        val extra    = field(json(".mcp.json"), "extra")
        val claude   = server(".mcp.json", "sbta")
        val kiro     = server(".kiro/settings/mcp.json", "sbta")
        val cursor   = server(".cursor/mcp.json", "sbta")
        val approved = field(json(".claude/settings.json"), "enabledMcpjsonServers")
        assertTrue(
          other.isDefined,
          extra.contains(Json.Num(1)),
          claude.contains(Setup.entry),
          kiro.contains(Setup.entry),
          cursor.contains(Setup.entry),
          approved.contains(Json.Arr(Json.Str("sbta"))),
          first.forall(_.endsWith("updated")),
          second.forall(_.endsWith("already up to date")),
          Setup.Client.parse("kiro, claude").contains(List(Setup.Client.Kiro, Setup.Client.Claude)),
          Setup.Client.parse("vim").isLeft,
        )
      }
    },
    test("keys in sbt 1's syntax for `sbt/setting`") {
      assertTrue(
        Session.legacyKey("app/Test/fork").contains("app/test:fork"),
        Session.legacyKey("Compile/sourceDirectories").contains("compile:sourceDirectories"),
        Session.legacyKey("app/name").isEmpty,
        Session.legacyKey("name").isEmpty,
      )
    },
    test("sbt's socket URI and ANSI stripping") {
      assertTrue(
        SbtServer.socketOf("local:///home/u/.sbt/1.0/server/abc/sock").contains(Path.of("/home/u/.sbt/1.0/server/abc/sock")),
        SbtServer.socketOf("tcp://127.0.0.1:5000").isEmpty,
        Text.stripAnsi("\u001b[31m-- Error\u001b[0m [1m=> Obtained[0m\r\n") == "-- Error => Obtained\n",
      )
    },
    updatesSuite,
    skillsSuite,
    tasksSuite,
    launcherOptionsSuite,
    test("a project of another build (RootProject/ProjectRef) is referred to with its build") {
      val ps = List(
        (true, "file:/b/root/", "root"),
        (true, "file:/b/root/", "core"),
        (false, "file:/b/zio-bedrock/", "zio-bedrock"),
        (false, "file:/b/x/", "dup"),
        (false, "file:/b/y/", "dup"),
        (false, "file:/b/other/", "core"),
      )
      assertTrue(
        SbtTools.projectRef("core", ps) == "core", // the root build's wins
        SbtTools.projectRef("zio-bedrock", ps) == "{file:/b/zio-bedrock/}zio-bedrock",
        SbtTools.projectRef("dup", ps) == "dup", // ambiguous: left for sbt to report
        SbtTools.projectRef("nope", ps) == "nope",
      )
    },
    test("dependencies reads the update report of sbt 1 / 2.0 (reports in place) and of sbt 2.1 (indexes into top-level modules)") {
      def mod(name: String, rev: String, evicted: Boolean = false) =
        s"""{"module":{"organization":"o","name":"$name","revision":"$rev"},"evicted":$evicted}"""
      val old = s"""{"configurations":[{"configuration":{"name":"compile"},"modules":[${mod("a", "2")}],
                   |"details":[{"organization":"o","name":"a","modules":[${mod("a", "2")},${mod("a", "1", true)}]}]}]}""".stripMargin
      val sbt21 = s"""{"version":1,"modules":[${mod("a", "2")},${mod("a", "1", true)},${mod("t", "1")}],
                     |"configurations":[{"configuration":"test","details":[{"name":"t","modules":[2]}]},
                     |{"configuration":"compile","details":[{"organization":"o","name":"a","modules":[0,1]}]}]}""".stripMargin
      def revisions(ms: List[Json]) = ms.map { m =>
        val c = m.toJson
        (if c.contains("\"revision\":\"1\"") then "1" else "2") + (if c.contains("\"evicted\":true") then " evicted" else "")
      }
      def parse(s: String) = s.fromJson[Json].toOption.get
      val fromOld = SbtTools.moduleReports(parse(old), "compile")
      val from21  = SbtTools.moduleReports(parse(sbt21), "compile")
      assertTrue(
        fromOld.map((ms, ds) => (revisions(ms), revisions(ds))) == Right((List("2"), List("2", "1 evicted"))),
        from21.map((ms, ds) => (revisions(ms), revisions(ds))) == Right((List("2", "1 evicted"), List("2", "1 evicted"))),
        SbtTools.moduleReports(parse(sbt21), "runtime").left.exists(_.contains("no `runtime` configuration")),
        SbtTools.moduleReports(parse("""{"configurations":[{"configuration":"compile"}]}"""), "compile")
          .left.exists(_.contains("neither `modules` nor `details`")),
        SbtTools.moduleReports(parse("""{"modules":[],"configurations":[{"configuration":"compile","details":[{"modules":[3]}]}]}"""), "compile")
          .left.exists(_.contains("module index 3")),
      )
    },
  )

  // ---- sbt-task's launcher options ----

  private def launcherOptionsSuite = suite("sbt-task's launcher options")(
    test("leading -D options are system properties, and the rest the command, unquoted when it's one quoted word") {
      import LauncherOptions.{ Parsed, parse }
      assertTrue(
        parse("""-Dnative=false "Test / compile; testFull"""") == Right(Parsed(List("native" -> "false"), "Test / compile; testFull")),
        parse("-Dlocal -Da=b=c clean; compile") == Right(Parsed(List("local" -> "", "a" -> "b=c"), "clean; compile")),
        parse("""-Dk="a b" '-Dq=x y' show name""") == Right(Parsed(List("k" -> "a b", "q" -> "x y"), "show name")),
        // Quotes inside the command are sbt's: only a command that is one quoted word is unquoted.
        parse("""-Dk=v set name := "x"""") == Right(Parsed(List("k" -> "v"), """set name := "x"""")),
        parse("""-Dk=v "a" "b"""") == Right(Parsed(List("k" -> "v"), """"a" "b"""")),
        // sbt's own `-` commands end the options.
        parse("-Dk=v -warn") == Right(Parsed(List("k" -> "v"), "-warn")),
        parse("--error") == Right(Parsed(Nil, "--error")),
        // A line without options is the command as given.
        parse(""" "clean; compile" """) == Right(Parsed(Nil, """ "clean; compile" """)),
      )
    },
    test("other launcher options, an empty -D, a missing command or an unclosed quote are errors that say what to do") {
      val jvm = LauncherOptions.parse("-J-Xmx2g compile")
      assertTrue(
        jvm.left.exists(e => e.contains("`-J-Xmx2g` is an sbt launcher option") && e.contains("environment.systemProperties")),
        LauncherOptions.parse("-Dk=v --mem 2048 compile").left.exists(_.contains("`--mem`")),
        LauncherOptions.parse("-D=v compile").left.exists(_.contains("names no system property")),
        LauncherOptions.parse("-Dk=v  ").left.exists(_.contains("no sbt command")),
        LauncherOptions.parse("""-Dk="v compile""").left.exists(_.contains("unclosed")),
      )
    },
    test("the command's properties join `environment`, whose systemProperties win, and the note says what was taken") {
      val parsed = LauncherOptions.Parsed(List("native" -> "false", "local" -> ""), "testFull")
      val environment = Map("systemProperties" -> List("native=true"), "env" -> List("A=b"))
      val (merged, note) = LauncherOptions.withProperties(environment, parsed)
      val (properties, env) = SbtTools.environment(merged)
      assertTrue(
        properties == Map("native" -> "true", "local" -> ""),
        env == Map("A" -> Some("b")),
        note.exists(_.contains("took -Dnative=false -Dlocal from the command as `environment.systemProperties`")),
        note.exists(_.contains("`environment.systemProperties` set native instead")),
        note.exists(_.contains("ran `testFull`")),
        LauncherOptions.withProperties(environment, LauncherOptions.Parsed(Nil, "testFull")) == (environment, None),
      )
    },
  )

  // ---- skills ----

  private def tasksSuite = suite("tasks")(
    test("a session reports the command it runs and its latest output line to the call's activity") {
      withBuild { dir =>
        val (socket, _) = fakeSbt(dir)
        val activity    = Activity()
        val before      = activity.status
        Activity.during(activity) {
          val s = session(dir, socket)
          try s.exec("compile")
          finally s.close()
        }
        assertTrue(
          before == "sbt (0s)",
          activity.status == "`compile` (0s): red",
          Activity.current.isEmpty,
          Activity.format(125.seconds) == "2m 5s",
        )
      }
    },
    test("MCP: an sbt command still running after the grace period is answered as a task whose status is its command and output; a quick one directly") {
      import com.jamesward.ziohttp.mcp.*
      import com.jamesward.ziohttp.mcp.client.*
      import zio.http.{ Client, Server }
      val result =
        """{"command":"compile","success":true,"elapsedMs":1,"errorCount":0,"warningCount":0,"problems":[],"log":"","logTruncated":false,"logLines":0}"""
      // As SbtTools.run: what the call's sessions would report, and the slow project takes a while.
      val run: BuildTools.Run = (_, args) =>
        val slow = args.contains("project")
        Activity.current.foreach(_.running(if slow then "slow / compile" else "compile"))
        Activity.current.foreach(_.output("[info] compiling 3 Scala sources\n"))
        if slow then Thread.sleep(2000)
        result
      ZIO.scoped {
        for
          tasks   <- McpTasks.inMemory
          tools    = BuildTools.all(run, reportEvery = 100.millis).map(BuildTools.asTask(_, after = 600.millis))
          server   = tools.foldLeft(McpServer("sbta-test", "0").withExtensions(tasks))(_.tool(_))
          port    <- Server.install(server.routes)
          client  <- McpClient.connect(McpClientConfig(s"http://localhost:$port/mcp"))
          quick   <- client.startTool("compile", Json.Obj())
          slow    <- client.startTool("compile", Json.Obj("project" -> Json.Str("slow")))
          task     = slow match
                       case ToolCallOutcome.Started(t) => Some(t)
                       case ToolCallOutcome.Completed(_) => None
          awaited <- ZIO.foreach(task)(t => client.awaitTask(t.taskId))
        yield
          val quickResult = quick match
            case ToolCallOutcome.Completed(r) => r.structuredContent
            case ToolCallOutcome.Started(_)   => None
          assertTrue(
            quickResult.flatMap(_.asObject).flatMap(_.get("success")).contains(Json.Bool(true)),
            task.flatMap(_.statusMessage).exists(m => m.startsWith("`slow / compile` (") && m.endsWith("): [info] compiling 3 Scala sources")),
            awaited.flatMap(_.structuredContent).flatMap(_.asObject).flatMap(_.get("success")).contains(Json.Bool(true)),
            tools.forall(_.taskPolicy.execution == TaskExecution.WhenSlow(600.millis)),
            // Polled every second at first (BuildTools.PollSchedule), backing off from there.
            task.flatMap(_.pollIntervalMs).contains(1000L),
            tools.forall(_.taskPolicy.pollSchedule.isDefined),
          )
      }.provide(Server.defaultWith(_.onAnyOpenPort), Client.default, McpServer.State.default)
    } @@ TestAspect.withLiveClock,
  )

  private def skillsSuite = suite("skills")(
    test("the bridge's answers: a value, a missing key, a failure") {
      assertTrue(
        SbtBridge.reply("""{"value":["/c/skills-0.0.22.jar"]}""").map(_.toJson) == Right("""["/c/skills-0.0.22.jar"]"""),
        SbtBridge.reply("""{"value":null}""").map(_.toJson) == Right("null"),
        SbtBridge.reply("""{"noSuchKey":"Not a valid key: skillsJarsFiles"}""") == Left(BridgeError.NoSuchKey("Not a valid key: skillsJarsFiles")),
        SbtBridge.reply("""{"error":"boom"}""") == Left(BridgeError.Failed("boom")),
        SbtBridge.reply("not json").isLeft,
      )
    },
    test("the instructions point a client that declared the Skills extension at MCP, and any other at extractSkillsJars") {
      import com.jamesward.ziohttp.mcp.*
      val declared = McpRequestContext(ProtocolVersion.default, capabilities = Map(McpSkills.Id -> Json.Obj()))
      val plain    = McpRequestContext(ProtocolVersion.default)
      assertTrue(
        BuildSkills.instructions(declared).contains("MCP Skills extension"),
        !BuildSkills.instructions(declared).contains("extractSkillsJars"),
        BuildSkills.instructions(plain).contains("extractSkillsJars"),
      )
    },
  )

  // ---- updates ----

  private def v(s: String) = Updates.Version.parse(s).get

  private def releasesJson(tags: (String, Boolean, Boolean)*): String =
    tags.map((tag, draft, pre) => s"""{"tag_name":"$tag","draft":$draft,"prerelease":$pre}""").mkString("[", ",", "]")

  /** A release script pinning `version`, as `declare sbta_version=` in the real one. */
  private def releaseScript(version: String) = s"#!/usr/bin/env bash\ndeclare sbta_version=\"$version\"\n"

  /** `<dir>/v<version>/{sbta,sbta.bat,SHA256SUMS}`, as a release has them; returns its `file:` URL. */
  private def releases(dir: Path, version: String, corruptBat: Boolean = false): String =
    val at = dir.resolve(s"v$version")
    Files.createDirectories(at)
    val sbta = releaseScript(version).getBytes(StandardCharsets.UTF_8)
    val bat  = s"@echo off\r\nset sbta_version=$version\r\n".getBytes(StandardCharsets.UTF_8)
    Files.write(at.resolve("sbta"), sbta)
    Files.write(at.resolve("sbta.bat"), if corruptBat then "tampered".getBytes(StandardCharsets.UTF_8) else bat)
    Files.writeString(at.resolve("SHA256SUMS"), s"${Updates.sha256(sbta)}  sbta\n${Updates.sha256(bat)}  sbta.bat\n")
    dir.toUri.toString

  private val noCheck: String => Option[String] = Map("SBTA_NO_UPDATE_CHECK" -> "1").get

  private def updatesSuite = suite("updates")(
    test("semver: only releases, newest by precedence (0.10.0 after 0.9.9, a release after its pre-releases)") {
      // The precedence example of the semver spec, shuffled.
      val spec   = List("1.0.0-alpha", "1.0.0-alpha.1", "1.0.0-alpha.beta", "1.0.0-beta", "1.0.0-beta.2", "1.0.0-beta.11", "1.0.0-rc.1", "1.0.0")
      val sorted = (List("0.10.0", "0.9.9") ++ scala.util.Random(1).shuffle(spec)).map(v).sorted.map(_.toString)
      assertTrue(
        sorted == "0.9.9" :: "0.10.0" :: spec,
        Updates.Version.parse("v1.2.3").contains(Updates.Version(1, 2, 3, None)),
        Updates.Version.parse("1.2").isEmpty,
        Updates.Version.parse("0.0.2-3-c76eefc9-20261018").exists(!_.isRelease), // a dynver development build
        Updates.latestRelease(
          releasesJson(("v0.9.0", false, false), ("v0.10.0", false, false), ("v0.11.0", true, false), ("v0.12.0", false, true),
            ("v0.13.0-RC1", false, false), ("nightly", false, false))
        ).contains(v("0.10.0")),
        Updates.latestRelease("not json").isEmpty,
      )
    },
    test("the newest release comes from the releases API, or else from the latest release's script (where the API is blocked)") {
      val api    = releasesJson(("v0.9.0", false, false), ("v0.10.0", false, false))
      val script = releaseScript("0.11.0")
      def get(answers: Map[String, String])(url: String) = answers.getOrElse(url, throw java.io.IOException("Server returned HTTP response code: 403"))
      val both     = Updates.latest(get(Map(Updates.ReleasesApi -> api, Updates.LatestScript -> script)))
      val blocked  = Updates.latest(get(Map(Updates.LatestScript -> script)))
      val neither  = Updates.latest(get(Map.empty))
      val notAPin  = Updates.latest(get(Map(Updates.LatestScript -> releaseScript("0.12.0-RC1"))))
      assertTrue(
        both == Right(v("0.10.0")), // the API, by semver, when it answers
        blocked == Right(v("0.11.0")),
        neither.left.exists(e => e.contains("api.github.com") && e.contains("releases/latest/download/sbta") && e.contains("403")),
        notAPin.isLeft,
      )
    },
    test("the check runs at most once a day, and a failed one keeps what the last found") {
      withBuild { dir =>
        val file  = dir.resolve("latest.json")
        var calls = 0
        def fetch(json: String) = () => { calls += 1; Updates.latestRelease(json).toRight("none") }
        val day   = Updates.CheckInterval
        val first = Updates.refresh(file, 1000, fetch(releasesJson(("v0.1.0", false, false))))
        val same  = Updates.refresh(file, 1000 + day - 1, fetch(releasesJson(("v0.2.0", false, false))))
        val failed = Updates.refresh(file, 1000 + day, () => { calls += 1; throw java.io.IOException("offline") })
        val later  = Updates.refresh(file, 1000 + 2 * day, fetch(releasesJson(("v0.2.0", false, false))))
        val stored = Updates.read(file)
        assertTrue(
          first.flatMap(_.latest).contains("0.1.0"),
          same.flatMap(_.latest).contains("0.1.0"),
          failed.contains(Updates.Checked(1000 + day, Some("0.1.0"))),
          later.flatMap(_.latest).contains("0.2.0"),
          calls == 3,
          stored == later,
        )
      }
    },
    test("a notice only for a newer release than a release build, and switches to turn it off") {
      val checked = Some(Updates.Checked(0, Some("0.3.0")))
      assertTrue(
        Updates.newer("0.2.9", checked).contains(v("0.3.0")),
        Updates.newer("0.3.0", checked).isEmpty,
        Updates.newer("0.4.0", checked).isEmpty,
        Updates.newer("0.2.9-4-abcd1234", checked).isEmpty, // development builds
        Updates.newer("0.2.9", None).isEmpty,
        Updates.notice("0.2.9", v("0.3.0")).contains("./sbta --update"),
        Updates.checkDisabled(Map("CI" -> "true").get),
        Updates.checkDisabled(Map("SBTA_NO_UPDATE_CHECK" -> "1").get),
        !Updates.checkDisabled(Map.empty[String, String].get),
        Updates.noticesDisabled(Map("SBTA_NO_UPDATE_NOTICE" -> "1").get),
      )
    },
    test("--update replaces sbta and sbta.bat with a release's, checked against its SHA256SUMS") {
      withBuild { dir =>
        val repo = releases(dir.resolve("repo"), "0.3.0")
        Files.writeString(dir.resolve("sbta"), releaseScript("0.2.0"))
        Files.writeString(dir.resolve("sbta.bat"), "old")
        val result = Updates.update(dir, None, repo, () => Right(v("0.3.0")), deferBat = false)
        val again  = Updates.update(dir, Some("0.3.0"), repo, () => Left("offline"), deferBat = false)
        val pinned = Updates.pinnedVersion(dir)
        val bat    = Files.readString(dir.resolve("sbta.bat"))
        val executable = SbtServer.windows || Files.isExecutable(dir.resolve("sbta"))
        assertTrue(
          result.exists(_.head == "updated sbta and sbta.bat from 0.2.0 to 0.3.0"),
          pinned.contains("0.3.0"),
          executable,
          bat.contains("set sbta_version=0.3.0"),
          again == Right(List("sbta and sbta.bat are already 0.3.0")),
        )
      }
    },
    test("--update changes nothing when a file doesn't match SHA256SUMS, and refuses a non-release script") {
      withBuild { dir =>
        val repo = releases(dir.resolve("repo"), "0.3.0", corruptBat = true)
        Files.writeString(dir.resolve("sbta"), releaseScript("0.2.0"))
        val tampered = Updates.update(dir, Some("0.3.0"), repo, () => Left("offline"), deferBat = false)
        val pinned   = Updates.pinnedVersion(dir)
        val missing  = Updates.update(dir, Some("9.9.9"), repo, () => Left("offline"), deferBat = false)
        Files.writeString(dir.resolve("sbta"), "#!/usr/bin/env bash\ndeclare sbta_local_jar=\"x.jar\"\n")
        val local = Updates.update(dir, Some("0.3.0"), repo, () => Left("offline"), deferBat = false)
        assertTrue(
          tampered.left.exists(_.contains("sbta.bat of 0.3.0 doesn't match its SHA256SUMS")),
          pinned.contains("0.2.0"),
          missing.isLeft,
          local.left.exists(_.contains("no release sbta script")),
        )
      }
    },
    test("--update from a running sbta.bat leaves the new one as sbta.bat.new, for the script to move into place") {
      withBuild { dir =>
        val repo = releases(dir.resolve("repo"), "0.3.0")
        Files.writeString(dir.resolve("sbta"), releaseScript("0.2.0"))
        Files.writeString(dir.resolve("sbta.bat"), "old")
        val result = Updates.update(dir, Some("0.3.0"), repo, () => Left("offline"), deferBat = true)
        val bat    = Files.readString(dir.resolve("sbta.bat"))
        val next   = Files.readString(dir.resolve("sbta.bat.new"))
        assertTrue(result.isRight, bat == "old", next.contains("0.3.0"))
      }
    },
    test("MCP: the note is added to every tool result (not structuredContent), unless turned off, until the build is updated") {
      import com.jamesward.ziohttp.mcp.*
      withBuild { dir =>
        Files.writeString(dir.resolve("sbta"), releaseScript("0.2.0"))
        val cache = dir.resolve("latest.json")
        Files.writeString(cache, """{"checkedAt":0,"latest":"0.3.0"}""")
        val on     = McpMain.UpdateNotes(dir, resultNotes = true, _ => (), cache, noCheck)
        val off    = McpMain.UpdateNotes(dir, resultNotes = false, _ => (), cache, noCheck)
        val muted  = McpMain.UpdateNotes(dir, resultNotes = true, _ => (), cache, Map("SBTA_NO_UPDATE_CHECK" -> "1", "SBTA_NO_UPDATE_NOTICE" -> "1").get)
        val result = CallToolResult(content = zio.Chunk(ToolContent.text("ok")), structuredContent = Some(Json.Obj("a" -> Json.Num(1))))
        val noted  = on.addNote(result)
        val instructions = on.instructionsNote
        val (offResult, offInstructions, mutedResult) = (off.addNote(result), off.instructionsNote, muted.addNote(result))
        Files.writeString(dir.resolve("sbta"), releaseScript("0.3.0"))
        val afterUpdate = on.addNote(result)
        assertTrue(
          noted.content.size == 2,
          noted.content.last == ToolContent.text(Updates.mcpNote("0.2.0", v("0.3.0"))),
          noted.structuredContent.map(_.toJson) == result.structuredContent.map(_.toJson),
          instructions.exists(_.contains("update-sbta")),
          offResult == result,
          offInstructions.isDefined,
          mutedResult == result,
          afterUpdate == result,
        )
      }
    },
    test("MCP: a broken build is noted on every tool result, also with the update note off, unless the result says so") {
      import com.jamesward.ziohttp.mcp.*
      withBuild { dir =>
        var broken: Option[String] = Some("The build files don't load: x")
        val notes  = McpMain.UpdateNotes(dir, resultNotes = false, _ => (), dir.resolve("latest.json"), noCheck, () => broken)
        val result = CallToolResult(content = zio.Chunk(ToolContent.text("ok")))
        val failed = CallToolResult(content = zio.Chunk(ToolContent.text("[error] reload: the build failed to load; …")))
        val noted       = notes.addNote(result)
        val notRepeated = notes.addNote(failed)
        broken = None
        val fixed = notes.addNote(result)
        assertTrue(
          noted.content.last == ToolContent.text("The build files don't load: x"),
          notRepeated == failed,
          fixed == result,
        )
      }
    },
  )
