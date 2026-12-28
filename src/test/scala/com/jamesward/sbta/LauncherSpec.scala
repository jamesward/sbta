package com.jamesward.sbta

import zio.*
import zio.json.*
import zio.json.ast.Json
import zio.test.*

import java.io.File
import java.nio.charset.StandardCharsets
import java.nio.file.{ Files, Path }
import java.util.concurrent.TimeUnit

/**
 * sbta as a launcher, end to end, on an sbt 1 and an sbt 2 build: the assembled jar
 * (`-Dsbta.jar`) and the generated `sbta` script (`-Dsbta.scripts`), as a user runs
 * them. Without `--mcp`, everything must behave like sbt itself. Needs sbt and Scala
 * from Maven Central (or the local caches) and takes a few minutes.
 */
object LauncherSpec extends ZIOSpecDefault:

  final case class EchoArgs(text: String)
  object EchoArgs { given zio.schema.Schema[EchoArgs] = zio.schema.DeriveSchema.gen[EchoArgs] }

  private val jar     = Path.of(sys.props("sbta.jar"))
  private val scripts = Path.of(sys.props("sbta.scripts"))
  private val version = sys.props("sbta.version")

  final case class Ran(exitCode: Int, output: String)

  private def run(dir: Path, command: List[String], input: String = "", env: Map[String, String] = Map.empty, timeoutSeconds: Long = 300): Ran =
    val out     = Files.createTempFile("sbta-launcher", ".out")
    val builder = ProcessBuilder(command*).directory(dir.toFile).redirectErrorStream(true).redirectOutput(out.toFile)
    // Set by sbt for the processes it forks (this test JVM): sbt in a child would take its
    // terminal from it instead of reading stdin.
    builder.environment().remove("SBT_TERMINAL_PROPS")
    // No daily update check against GitHub from the specs' sbta (and sbt servers it starts).
    builder.environment().put("SBTA_NO_UPDATE_CHECK", "1")
    env.foreach((k, v) => builder.environment().put(k, v))
    val process = builder.start()
    val stdin   = process.getOutputStream
    stdin.write(input.getBytes(StandardCharsets.UTF_8))
    stdin.close()
    val finished = process.waitFor(timeoutSeconds, TimeUnit.SECONDS)
    if !finished then
      process.descendants().forEach(_.destroyForcibly())
      process.destroyForcibly()
    val text = Files.readString(out)
    Files.deleteIfExists(out)
    // sbt colours its output on CI (e.g. `\e[0m[\e[0minfo\e[0m]`): compare plain text.
    Ran(if finished then process.exitValue() else -1, Text.stripAnsi(text))

  private def runJar(dir: Path, args: List[String], input: String = ""): Ran =
    run(dir, List(Path.of(java.lang.System.getProperty("java.home"), "bin", "java").toString, "-jar", jar.toString) ++ args, input)

  /** root aggregates mid, which aggregates leaf; app depends on leaf. */
  private def build(sbtVersion: String): Path =
    val dir = Files.createTempDirectory(s"sbta-launcher-$sbtVersion-")
    Files.createDirectories(dir.resolve("project"))
    Files.writeString(dir.resolve("project/build.properties"), s"sbt.version=$sbtVersion\n")
    Files.writeString(
      dir.resolve("build.sbt"),
      """ThisBuild / scalaVersion := "3.3.7"
        |lazy val leaf = project
        |lazy val app  = project.dependsOn(leaf)
        |lazy val mid  = project.aggregate(leaf)
        |// sbt-skillsjars' task, without the plugin: the build's SkillsJars, as files.
        |lazy val skillsJarsFiles = taskKey[Seq[String]]("SkillsJars")
        |lazy val root = (project in file(".")).aggregate(mid, app)
        |  .settings(skillsJarsFiles := Seq((baseDirectory.value / "skills.jar").getAbsolutePath))
        |// What sbt was given, read as a build definition reads `-Dlocal` or a credential.
        |lazy val probeProperty = settingKey[String]("sbta.probe, as the build loaded")
        |ThisBuild / probeProperty := sys.props.getOrElse("sbta.probe", "unset")
        |lazy val probeEnv = taskKey[String]("SBTA_PROBE in sbt's environment")
        |ThisBuild / probeEnv := sys.env.getOrElse("SBTA_PROBE", "unset")
        |""".stripMargin,
    )
    writeSkillsJar(dir.resolve("skills.jar"))
    Files.createDirectories(dir.resolve("leaf/src/main/scala"))
    Files.writeString(dir.resolve("leaf/src/main/scala/Leaf.scala"), "package leaf\nobject Leaf { def x = 1 }\n")
    Files.createDirectories(dir.resolve("app/src/main/scala"))
    Files.writeString(dir.resolve("app/src/main/scala/App.scala"), "object App { def greeting = \"hi\"; def main(args: Array[String]): Unit = println(s\"hello ${leaf.Leaf.x} ${args.mkString}\") }\n")
    // A test source that calls main code: `check` of the test configuration checks them together.
    Files.createDirectories(dir.resolve("app/src/test/scala"))
    Files.writeString(dir.resolve("app/src/test/scala/UsesApp.scala"), "object UsesApp { def g: String = App.greeting }\n")
    Files.copy(scripts.resolve("sbta"), dir.resolve("sbta"))
    Files.copy(scripts.resolve("sbta.bat"), dir.resolve("sbta.bat"))
    dir.resolve("sbta").toFile.setExecutable(true)
    dir

  /** A SkillsJar with one skill, `skill://spec/fixture/SKILL.md`. */
  private def writeSkillsJar(jar: Path): Unit =
    scala.util.Using.resource(java.util.jar.JarOutputStream(Files.newOutputStream(jar))) { out =>
      out.putNextEntry(java.util.jar.JarEntry("META-INF/skills/spec/fixture/SKILL.md"))
      out.write("---\nname: fixture\ndescription: A skill for the launcher specs.\n---\n# Fixture\n".getBytes(StandardCharsets.UTF_8))
      out.closeEntry()
    }

  /** A directory laid out like the GitHub releases (`v<version>/sbta-<version>.jar`), for the script to download from. */
  private lazy val repo: Path =
    val dir = Files.createTempDirectory("sbta-repo")
    val at  = dir.resolve(s"v$version")
    Files.createDirectories(at)
    Files.copy(jar, at.resolve(s"sbta-$version.jar"))
    val sha1 = java.security.MessageDigest.getInstance("SHA-1").digest(Files.readAllBytes(jar)).map(b => f"$b%02x").mkString
    Files.writeString(at.resolve(s"sbta-$version.jar.sha1"), sha1)
    dir

  private val windows = java.lang.System.getProperty("os.name").toLowerCase.contains("win")

  private val localScriptsSource = Path.of(sys.props("sbta.localScripts"))

  /** The local-mode scripts in `dir/local/`, with no jar next to them. */
  private def localScripts(dir: Path): Path =
    val local = dir.resolve("local")
    Files.createDirectories(local)
    List("sbta", "sbta.bat").foreach(f => Files.copy(localScriptsSource.resolve(f), local.resolve(f), java.nio.file.StandardCopyOption.REPLACE_EXISTING))
    Files.deleteIfExists(local.resolve("sbta-local.jar"))
    local

  private def localCommand(local: Path): List[String] =
    if windows then List("cmd", "/c", local.resolve("sbta.bat").toString) else List("bash", local.resolve("sbta").toString)

  /** The launcher script as a user runs it: `sbta.bat` on Windows, `sbta` elsewhere. */
  private def scriptCommand(dir: Path): List[String] =
    if windows then List("cmd", "/c", dir.resolve("sbta.bat").toString) else List("bash", dir.resolve("sbta").toString)

  private def script(dir: Path, args: List[String], input: String = "", timeoutSeconds: Long = 300): Ran =
    run(dir, scriptCommand(dir) ++ args, input, Map("SBTA_RELEASES_URL" -> repo.toUri.toString), timeoutSeconds)

  private def suiteFor(sbtVersion: String) =
    val dir = build(sbtVersion)
    suite(s"sbt $sbtVersion")(
      test("a command runs as with sbt, and its exit code is sbt's") {
        val ok  = runJar(dir, List("show leaf/name"))
        val bad = runJar(dir, List("nosuchcommand"))
        assertTrue(ok.exitCode == 0, ok.output.contains("[info] leaf"), bad.exitCode == 1, bad.output.contains("Not a valid command"))
      },
      test("no arguments starts sbt's shell") {
        val shell = runJar(dir, Nil, input = "leaf/name\nexit\n")
        assertTrue(shell.exitCode == 0, shell.output.contains("[info] leaf"))
      },
      test("the script downloads sbta and runs sbt with it") {
        val cached = Path.of(java.lang.System.getProperty("user.home"), ".cache/sbt/boot/sbta", version)
        deleteRecursively(cached)
        val ran = script(dir, List("show leaf/name"))
        assertTrue(ran.exitCode == 0, ran.output.contains("leaf"), Files.isRegularFile(cached.resolve(s"sbta-$version.jar")))
      },
      // (sbt 2's sbtn joins its arguments with spaces, so several commands go in one, with `;`.)
      test("the script passes a command line with spaces and `;` through to sbt") {
        val ran = script(dir, List("show leaf / name; show app / name"))
        assertTrue(ran.exitCode == 0, ran.output.contains("leaf"), ran.output.contains("app"))
      },
      test("the script's --mcp --setup writes the MCP client config (on every OS) and prints the AGENTS.md guidance") {
        val ran    = script(dir, List("--mcp", "--setup", "kiro,claude"), timeoutSeconds = 120)
        val config = Files.readString(dir.resolve(".kiro/settings/mcp.json"))
        assertTrue(
          ran.exitCode == 0,
          config.contains("\"./sbta\""),
          Files.isRegularFile(dir.resolve(".mcp.json")),
          ran.output.contains("## Build, Test & Dev Workflow"),
        )
      },
      test("the script's --mcp --project-dir runs in that build, not in the caller's directory, and --setup print says how to start it from anywhere") {
        val elsewhere = Files.createTempDirectory("sbta-elsewhere")
        // Not a build, and a .jvmopts no JVM starts with: neither may apply.
        Files.writeString(elsewhere.resolve(".jvmopts"), "-XX:+SbtaNoSuchOption\n")
        val relative = elsewhere.relativize(dir).toString
        val env      = Map("SBTA_RELEASES_URL" -> repo.toUri.toString)
        val printed  = run(elsewhere, scriptCommand(dir) ++ List("--mcp", s"--project-dir=$relative", "--setup", "print"), env = env, timeoutSeconds = 120)
        val missing  = run(elsewhere, scriptCommand(dir) ++ List("--mcp", "--project-dir=no-such-dir", "--setup", "print"), env = env, timeoutSeconds = 60)
        deleteRecursively(elsewhere)
        assertTrue(
          printed.exitCode == 0,
          printed.output.contains(s"\"--project-dir=${dir.toAbsolutePath.normalize}\""),
          printed.output.contains(s"\"command\" : \"${dir.resolve("sbta").toRealPath()}\""),
          missing.exitCode != 0,
          missing.output.contains("--project-dir=no-such-dir isn't a directory"),
        )
      } @@ TestAspect.ifProp("os.name")(!_.toLowerCase.contains("win")),
      test("the script's --mcp says it isn't supported on Windows (sbt's server is a named pipe there)") {
        val ran = script(dir, List("--mcp"), timeoutSeconds = 60)
        assertTrue(ran.exitCode != 0, ran.output.contains("not supported on Windows"))
      } @@ TestAspect.ifProp("os.name")(_.toLowerCase.contains("win")),
      test("the script's --mcp is an MCP server on stdout, starting sbt with the script, and reports aggregation") {
        val requests = List(
          """{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":{"name":"spec","version":"1"}}}""",
          """{"jsonrpc":"2.0","method":"notifications/initialized"}""",
          """{"jsonrpc":"2.0","id":2,"method":"tools/call","params":{"name":"projects","arguments":{}}}""",
        )
        val mcp = McpProcess.start(dir, scriptCommand(dir) ++ List("--mcp", "--docs-url=none"), Map("SBTA_RELEASES_URL" -> repo.toUri.toString))
        try
          requests.foreach(mcp.send)
          val init     = mcp.response(1, 60)
          val projects = mcp.response(2, 300)
          val aggregates = projects.flatMap(path(_, "result", "structuredContent", "projects")).collect { case Json.Arr(ps) => ps.toList }
            .getOrElse(Nil).flatMap { p =>
              for
                case Json.Str(id) <- path(p, "id")
                case Json.Arr(as) <- path(p, "aggregates")
              yield id -> as.toList.collect { case Json.Str(a) => a }
            }.toMap
          assertTrue(
            init.flatMap(path(_, "result", "serverInfo", "name")).contains(Json.Str("sbta")),
            aggregates == Map("root" -> List("mid", "app"), "mid" -> List("leaf"), "leaf" -> Nil, "app" -> Nil),
            mcp.nonJson.isEmpty,
          )
        finally mcp.close()
      } @@ TestAspect.ifProp("os.name")(!_.toLowerCase.contains("win")),
      test("this build's own (local-mode) script is plain sbt until its jar is built") {
        val local = localScripts(dir)
        val ran   = run(dir, localCommand(local) ++ List("show leaf/name"))
        val mcp   = run(dir, localCommand(local) ++ List("--mcp"), timeoutSeconds = 60)
        assertTrue(ran.exitCode == 0, ran.output.contains("leaf"), mcp.exitCode != 0, mcp.output.contains("isn't built yet"))
      },
      test("this build's own (local-mode) script runs its built jar") {
        val local = localScripts(dir)
        Files.copy(jar, local.resolve("sbta-local.jar"), java.nio.file.StandardCopyOption.REPLACE_EXISTING)
        val init = """{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":{"name":"spec","version":"1"}}}"""
        val args = localCommand(local) ++ List("--mcp", "--start=never", "--docs-url=none")
        val sbtaAnswered =
          // On Windows sbta answers --mcp itself, saying it isn't supported there: still the built jar.
          if windows then run(dir, args, timeoutSeconds = 60).output.contains("not supported on Windows")
          else
            val mcp = McpProcess.start(dir, args, Map.empty)
            try
              mcp.send(init)
              mcp.response(1, 60).flatMap(path(_, "result", "serverInfo", "name")).contains(Json.Str("sbta"))
            finally mcp.close()
        assertTrue(sbtaAnswered)
      },
      everyTool(dir),
      skillsThroughTheBridge(dir),
      reloadThroughSbtTask(dir),
      environmentThroughTools(dir),
      failedReloadThroughSbtTask(sbtVersion),
      rebootThroughSbtTask(sbtVersion),
      failedChainThroughSbtTask(sbtVersion),
      revertedSbtVersion(sbtVersion),
      updateThroughScript(sbtVersion),
    ) @@ TestAspect.sequential @@ TestAspect.afterAll(ZIO.succeed {
      script(dir, List("--client", "shutdown"), timeoutSeconds = 60)
      deleteRecursively(dir)
    })

  /** Every tool, through the shrunk jar's MCP server, with a local upstream for the docs proxy. */
  private def everyTool(dir: Path) =
    test("every MCP tool works from the shrunk jar, including the HTTP client of the docs proxy") {
      import com.jamesward.ziohttp.mcp.*
      import com.jamesward.ziohttp.mcp.McpInput.given
      import com.jamesward.ziohttp.mcp.McpOutput.given
      import zio.http.Server
      val upstream = McpServer("upstream", "1").tool(
        McpTool("echo").description("Echo").handle[Any, Nothing, EchoArgs, String]((a: EchoArgs) => ZIO.succeed(s"echo: ${a.text}"))
      ).mountedAt("/")
      val calls = List(
        "projects"        -> "{}",
        "compile"         -> """{"project":"app"}""",
        "test-names"      -> "{}",
        "main-classes"    -> """{"project":"app"}""",
        "check"           -> """{"files":["app/src/main/scala/App.scala"]}""",
        "check"           -> """{"project":"app","configuration":"test"}""",
        "glob-search"     -> """{"query":"*","inPackage":"leaf"}""",
        "inspect"         -> """{"symbol":"leaf.Leaf"}""",
        "symbol-location" -> """{"symbol":"leaf.Leaf"}""",
        "get-usages"      -> """{"symbol":"leaf.Leaf.x"}""",
        "dependencies"    -> """{"project":"app"}""",
        "show"            -> """{"key":"app / name"}""",
        "show"            -> """{"key":"app / Compile / mainClass"}""",
        "test"            -> """{"project":"app"}""",
        "test"            -> """{"project":"app","full":true}""",
        "run"             -> """{"project":"app","args":["x"]}""",
        "run-background"  -> """{"project":"app","args":["bg"],"ready":"hello"}""",
        "jobs"            -> "{}",
        "stop-job"        -> """{"id":"job-1"}""",
        "publish-local"   -> """{"project":"leaf"}""",
        "sbt-task"        -> """{"command":"leaf/name"}""",
        "list-tasks"      -> "{}",
        "echo"            -> """{"text":"hi"}""",
        "clean"           -> """{"project":"leaf"}""",
      )
      ZIO.scoped {
        for
          server <- Server.defaultWithPort(0).build
          port   <- Server.install(upstream.statelessRoutes).provideEnvironment(server)
          result <- ZIO.attemptBlocking {
                      val mcp = McpProcess.start(
                        dir,
                        List(Path.of(java.lang.System.getProperty("java.home"), "bin", "java").toString, "-jar", jar.toString, "--mcp", s"--docs-url=http://127.0.0.1:$port/"),
                        // sbta starts sbt with the build's ./sbta, which downloads this version of sbta.
                        Map("SBTA_RELEASES_URL" -> repo.toUri.toString),
                      )
                      try
                        mcp.send("""{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":{"name":"spec","version":"1"}}}""")
                        mcp.send("""{"jsonrpc":"2.0","method":"notifications/initialized"}""")
                        mcp.response(1, 60)
                        mcp.send("""{"jsonrpc":"2.0","id":2,"method":"tools/list"}""")
                        val tools = mcp.response(2, 60).flatMap(path(_, "result", "tools")).collect { case Json.Arr(ts) => ts.toList }
                          .getOrElse(Nil).flatMap(path(_, "name")).collect { case Json.Str(n) => n }
                        val results = calls.zipWithIndex.map { case ((tool, args), i) =>
                          val id = 10 + i
                          mcp.send(s"""{"jsonrpc":"2.0","id":$id,"method":"tools/call","params":{"name":"$tool","arguments":$args}}""")
                          tool -> mcp.response(id, 300)
                        }
                        // Rename a main member the tests call: checking the test configuration finds the caller.
                        val app     = dir.resolve("app/src/main/scala/App.scala")
                        val source  = Files.readString(app)
                        Files.writeString(app, source.replace("def greeting", "def salutation"))
                        val renamed =
                          try
                            mcp.send("""{"jsonrpc":"2.0","id":9,"method":"tools/call","params":{"name":"check","arguments":{"project":"app","configuration":"test"}}}""")
                            mcp.response(9, 300).map(_.toJson).getOrElse("")
                          finally Files.writeString(app, source)
                        (tools, results, renamed)
                      finally mcp.close()
                    }
        yield
          val (tools, results, renamed) = result
          val broken = """NoClassDefFoundError|ClassNotFoundException|NoSuchMethod|NoSuchField|ExceptionInInitializerError""".r
          val failures = results.collect {
            case (tool, None)                                                     => s"$tool: no response"
            case (tool, Some(r)) if path(r, "error").isDefined                    => s"$tool: ${r.toJson}"
            case (tool, Some(r)) if path(r, "result", "isError").contains(Json.Bool(true)) => s"$tool: ${r.toJson.take(500)}"
            case (tool, Some(r)) if broken.findFirstIn(r.toJson).isDefined        => s"$tool: ${r.toJson.take(500)}"
          }
          val text = results.toMap.view.mapValues(_.map(_.toJson).getOrElse("")).toMap
          // `full` runs sbt 2's `testFull`; sbt 1's `test` already runs every test.
          val fullTest = results.collect { case ("test", r) => r.map(_.toJson).getOrElse("") }.last
          val sbt2     = Files.readString(dir.resolve("project/build.properties")).contains("sbt.version=2.")
          failures.foreach(f => println(s"tool failed: $f"))
          assertTrue(
            failures.isEmpty,
            tools.contains("echo"), // the upstream's tools, listed through the HTTP client
            text("echo").contains("echo: hi"),
            text("run").contains("hello 1 x"),
            text("run-background").contains("hello 1 bg"),
            text("jobs").contains("job-1"),
            text("glob-search").contains("leaf.Leaf"),
            text("check").contains("[ok] check app/test + app/compile"),
            renamed.contains("[error] check app/test + app/compile"),
            renamed.contains("app/src/test/scala/UsesApp.scala:1:"),
            // From another project of the build.
            text("get-usages").contains("app/src/main/scala/App.scala:1:"),
            fullTest.contains("app / testFull") == sbt2,
            // app resolves at least the Scala library (sbt 2.1 writes the report in another shape).
            text("dependencies").contains("scala3-library_3"),
          )
      }
    } @@ TestAspect.ifProp("os.name")(!_.toLowerCase.contains("win"))

  /**
   * The build's skills over MCP's Skills extension, read through the bridge sbta loads
   * into the server (`apply`), for a client that declared the extension.
   */
  private def skillsThroughTheBridge(dir: Path) =
    test("skills: the bridge reads the build's skillsJarsFiles, and the skills are served over the Skills extension") {
      ZIO.attemptBlocking {
        val mcp = McpProcess.start(
          dir,
          List(Path.of(java.lang.System.getProperty("java.home"), "bin", "java").toString, "-jar", jar.toString, "--mcp", "--docs-url=none"),
          Map("SBTA_RELEASES_URL" -> repo.toUri.toString),
        )
        try
          mcp.send("""{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-11-25","capabilities":{"extensions":{"io.modelcontextprotocol/skills":{}}},"clientInfo":{"name":"spec","version":"1"}}}""")
          mcp.send("""{"jsonrpc":"2.0","method":"notifications/initialized"}""")
          val init = mcp.response(1, 60)
          mcp.send("""{"jsonrpc":"2.0","id":2,"method":"skills/list","params":{}}""")
          val listed = mcp.response(2, 300)
          mcp.send("""{"jsonrpc":"2.0","id":3,"method":"resources/read","params":{"uri":"skill://spec/fixture/SKILL.md"}}""")
          val read = mcp.response(3, 60)
          val uris = listed.flatMap(path(_, "result", "skills")).collect { case Json.Arr(ss) => ss.toList }.getOrElse(Nil)
            .flatMap(path(_, "uri")).collect { case Json.Str(u) => u }
          assertTrue(
            init.flatMap(path(_, "result", "instructions")).exists(_.toJson.contains("MCP Skills extension")),
            uris == List("skill://spec/fixture/SKILL.md"),
            read.exists(_.toJson.contains("# Fixture")),
          )
        finally mcp.close()
      }
    } @@ TestAspect.ifProp("os.name")(!_.toLowerCase.contains("win"))

  /**
   * `reload` through `sbt-task` answers (it reloads the build sbt's server runs, so the
   * command's result must still reach sbta), and the server keeps answering afterwards.
   */
  private def reloadThroughSbtTask(dir: Path) =
    test("sbt-task runs `reload`, returns, and the next call still works") {
      ZIO.attemptBlocking {
        val mcp = McpProcess.start(
          dir,
          List(Path.of(java.lang.System.getProperty("java.home"), "bin", "java").toString, "-jar", jar.toString, "--mcp", "--docs-url=none"),
          Map("SBTA_RELEASES_URL" -> repo.toUri.toString),
        )
        try
          mcp.send("""{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":{"name":"spec","version":"1"}}}""")
          mcp.send("""{"jsonrpc":"2.0","method":"notifications/initialized"}""")
          mcp.response(1, 60)
          // Warm up first, so the timeout below measures `reload`, not starting sbt.
          mcp.send("""{"jsonrpc":"2.0","id":2,"method":"tools/call","params":{"name":"sbt-task","arguments":{"command":"leaf/name"}}}""")
          val before = mcp.response(2, 300)
          mcp.send("""{"jsonrpc":"2.0","id":3,"method":"tools/call","params":{"name":"sbt-task","arguments":{"command":"reload"}}}""")
          val reload = mcp.response(3, 120)
          mcp.send("""{"jsonrpc":"2.0","id":4,"method":"tools/call","params":{"name":"sbt-task","arguments":{"command":"app/name"}}}""")
          val after = mcp.response(4, 120)
          (before, reload, after)
        finally mcp.close()
      }.map { case (before, reload, after) =>
        def text(r: Option[Json]) = r.map(_.toJson).getOrElse("")
        def ok(r: Option[Json])   = r.isDefined && !r.flatMap(path(_, "result", "isError")).contains(Json.Bool(true)) && r.flatMap(path(_, "error")).isEmpty
        assertTrue(
          ok(before),
          reload.isDefined, // no response within the timeout: the hang
          ok(reload),
          text(reload).contains("[ok] reload"),
          ok(after),
          text(after).contains("app"),
        )
      }
    } @@ TestAspect.ifProp("os.name")(!_.toLowerCase.contains("win"))

  /**
   * A call's `environment`: a system property reaches the build definition through a
   * reload (the server keeps running), and an environment variable through a restart,
   * after which both are in effect for later calls; the result says what was done.
   * `sbt-task`'s leading `-D` options are system properties too (`environment` wins),
   * and another launcher option is an error that says where it goes.
   */
  private def environmentThroughTools(dir: Path) =
    test("`environment`: system properties by a reload (also as sbt-task's -D options), environment variables by a restart, kept for later calls") {
      ZIO.attemptBlocking {
        val mcp = McpProcess.start(
          dir,
          List(Path.of(java.lang.System.getProperty("java.home"), "bin", "java").toString, "-jar", jar.toString, "--mcp", "--docs-url=none"),
          Map("SBTA_RELEASES_URL" -> repo.toUri.toString),
        )
        def call(id: Int, args: String) =
          mcp.send(s"""{"jsonrpc":"2.0","id":$id,"method":"tools/call","params":{"name":"sbt-task","arguments":$args}}""")
          mcp.response(id, 300).flatMap(path(_, "result", "content")).map(_.toJson).getOrElse("")
        try
          mcp.send("""{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":{"name":"spec","version":"1"}}}""")
          mcp.send("""{"jsonrpc":"2.0","method":"notifications/initialized"}""")
          mcp.response(1, 60)
          val before   = call(2, """{"command":"show probeProperty"}""")
          val property = call(3, """{"command":"show probeProperty","environment":{"systemProperties":{"sbta.probe":"on"}}}""")
          val same     = call(4, """{"command":"show probeProperty","environment":{"systemProperties":{"sbta.probe":"on"}}}""")
          val env      = call(5, """{"command":"show probeEnv","environment":{"env":{"SBTA_PROBE":"set"}}}""")
          val after    = call(6, """{"command":"show probeEnv"}""")
          // A command copied from `./sbta`: its -D options are taken as `environment.systemProperties`.
          val dashD = call(7, """{"command":"-Dsbta.probe=cmd \"show probeProperty\""}""")
          val wins  = call(8, """{"command":"-Dsbta.probe=cmd show probeProperty","environment":{"systemProperties":{"sbta.probe":"env"}}}""")
          val jvm   = call(9, """{"command":"-J-Xmx2g show probeProperty"}""")
          (before, property, same, env, after, dashD, wins, jvm)
        finally mcp.close()
      }.map { case (before, property, same, env, after, dashD, wins, jvm) =>
        assertTrue(
          before.contains("unset"),
          property.contains("reloaded the build"),
          property.contains("on"),
          !same.contains("reloaded"), // unchanged: nothing to do
          same.contains("on"),
          env.contains("restarted sbt with SBTA_PROBE set"),
          // `show` prints the value after a tab, which the JSON text escapes.
          env.contains("\\tset"),
          after.contains("\\tset"),
          !after.contains("unset"),
          !after.contains("restarted"),
          dashD.contains("[ok] show probeProperty"),
          dashD.contains("took -Dsbta.probe=cmd from the command as `environment.systemProperties`"),
          dashD.contains("reloaded the build"),
          dashD.contains("\\tcmd"),
          wins.contains("`environment.systemProperties` set sbta.probe instead"),
          wins.contains("\\tenv"),
          jvm.contains("`-J-Xmx2g` is an sbt launcher option"),
          !jvm.contains("Not a valid command"),
        )
      }
    } @@ TestAspect.ifProp("os.name")(!_.toLowerCase.contains("win"))

  /**
   * A `reload` whose build fails to load comes back as an error, rather than sbt
   * waiting for an answer to "Project loading failed: (r)etry, (q)uit, (l)ast, or
   * (i)gnore?" on sbta's attached terminal, which never gives it input. Its own build,
   * so an sbt stuck at the prompt can't break the other tests.
   */
  private def failedReloadThroughSbtTask(sbtVersion: String) =
    test("sbt-task `reload` of a build that fails to load, or a command after a broken edit, returns an error, not sbt's retry/quit prompt") {
      val dir      = build(sbtVersion)
      val buildSbt = dir.resolve("build.sbt")
      // sbt 1 reloads changed build files before a command only with this (sbt 2 by default).
      val good     = Files.readString(buildSbt) + "Global / onChangedBuildSource := ReloadOnSourceChanges\n"
      Files.writeString(buildSbt, good)
      def call(mcp: McpProcess, id: Int, command: String, timeoutSeconds: Long) =
        mcp.send(s"""{"jsonrpc":"2.0","id":$id,"method":"tools/call","params":{"name":"sbt-task","arguments":{"command":"$command"}}}""")
        val response = mcp.response(id, timeoutSeconds)
        // Still waiting: cancel the call (and its command) so the rest of the test can run.
        if response.isEmpty then mcp.send(s"""{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":$id}}""")
        response
      ZIO.attemptBlocking {
        val mcp = McpProcess.start(
          dir,
          List(Path.of(java.lang.System.getProperty("java.home"), "bin", "java").toString, "-jar", jar.toString, "--mcp", "--docs-url=none"),
          Map("SBTA_RELEASES_URL" -> repo.toUri.toString),
        )
        try
          mcp.send("""{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":{"name":"spec","version":"1"}}}""")
          mcp.send("""{"jsonrpc":"2.0","method":"notifications/initialized"}""")
          mcp.response(1, 60)
          val before = call(mcp, 2, "leaf/name", 300) // starts sbt with the good build
          Files.writeString(buildSbt, good + "lazy val broken = project.settings(noSuchSetting := 1)\n")
          val failed = call(mcp, 3, "reload", 120)
          // Another broken edit, then a command: sbt reloads the changed build before it.
          Files.writeString(buildSbt, good + "lazy val broken = project.settings(noSuchSetting2 := 1)\n")
          val command = call(mcp, 4, "leaf/name", 120)
          // sbt is still up, on the build it had: other tools answer, with a note that the build files don't load.
          mcp.send("""{"jsonrpc":"2.0","id":6,"method":"tools/call","params":{"name":"show","arguments":{"key":"leaf / name"}}}""")
          val show = mcp.response(6, 120)
          Files.writeString(buildSbt, good)
          val recovered = call(mcp, 5, "reload", 120)
          mcp.send("""{"jsonrpc":"2.0","id":7,"method":"tools/call","params":{"name":"show","arguments":{"key":"leaf / name"}}}""")
          val after = mcp.response(7, 120)
          (before, failed, command, show, recovered, after)
        finally
          mcp.close()
          Files.writeString(buildSbt, good)
          stopSbt(dir)
          deleteRecursively(dir)
      }.map { case (before, failed, command, show, recovered, after) =>
        def text(r: Option[Json]) = r.map(_.toJson).getOrElse("")
        assertTrue(
          text(before).contains("[ok] leaf/name"),
          failed.isDefined, // no response within the timeout: sbt is waiting at its prompt
          text(failed).contains("[error] reload"),
          text(failed).contains("noSuchSetting"), // the load error, for the agent to fix
          !text(failed).contains("(r)etry"),
          command.isDefined,
          text(command).contains("[error] leaf/name"),
          text(command).contains("noSuchSetting2"),
          text(show).contains("leaf"),
          text(show).contains("The build files don't load"),
          text(show).contains("noSuchSetting2"),
          text(recovered).contains("[ok] reload"),
          text(after).contains("leaf"),
          !text(after).contains("The build files don't load"),
        )
      }
    } @@ TestAspect.ifProp("os.name")(!_.toLowerCase.contains("win"))

  /**
   * sbt can't start with an `sbt.version` that can't be downloaded; once
   * `project/build.properties` is reverted, the next call starts sbt with the version
   * it names now, at once (not the failure remembered from before the revert).
   */
  private def revertedSbtVersion(sbtVersion: String) =
    test("a start that failed on a bad sbt.version is retried with the reverted one on the next call, and says where the version came from") {
      val dir   = build(sbtVersion)
      val props = dir.resolve("project/build.properties")
      Files.writeString(props, "sbt.version=1.99.99\n")
      def call(mcp: McpProcess, id: Int, timeoutSeconds: Long) =
        mcp.send(s"""{"jsonrpc":"2.0","id":$id,"method":"tools/call","params":{"name":"sbt-task","arguments":{"command":"leaf/sbtVersion"}}}""")
        mcp.response(id, timeoutSeconds)
      ZIO.attemptBlocking {
        val mcp = McpProcess.start(
          dir,
          // Lazy: sbt starts on the first call, with the bad version.
          List(Path.of(java.lang.System.getProperty("java.home"), "bin", "java").toString, "-jar", jar.toString, "--mcp", "--docs-url=none", "--start=lazy"),
          Map("SBTA_RELEASES_URL" -> repo.toUri.toString),
        )
        try
          mcp.send("""{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":{"name":"spec","version":"1"}}}""")
          mcp.send("""{"jsonrpc":"2.0","method":"notifications/initialized"}""")
          mcp.response(1, 60)
          val failed = call(mcp, 2, 180)
          Files.writeString(props, s"sbt.version=$sbtVersion\n")
          val started = java.lang.System.nanoTime()
          val after   = call(mcp, 3, 300)
          (failed, after, (java.lang.System.nanoTime() - started) / 1_000_000_000L)
        finally
          mcp.close()
          stopSbt(dir)
          deleteRecursively(dir)
      }.map { case (failed, after, seconds) =>
        def text(r: Option[Json]) = r.map(_.toJson).getOrElse("")
        assertTrue(
          text(failed).contains("sbt did not start"),
          text(failed).contains("sbt.version=1.99.99 from project/build.properties"),
          text(failed).contains("1.99.99"),
          text(after).contains("[ok] leaf/sbtVersion"),
          text(after).contains(sbtVersion),
          !text(after).contains("1.99.99"),
          seconds < 120,
        )
      }
    } @@ TestAspect.ifProp("os.name")(!_.toLowerCase.contains("win"))

  /**
   * A command line whose last part fails gets sbt's generic error (`-33000`, no message):
   * the status says which task failed, from the output, and a command sbt can't parse
   * says why. Neither is "could not parse" for a chain that ran.
   */
  private def failedChainThroughSbtTask(sbtVersion: String) =
    test("sbt-task: a chain that ran and failed reports the failed task; an unparsable command reports sbt's parse error") {
      val dir = build(sbtVersion)
      Files.createDirectories(dir.resolve("leaf/src/test/scala"))
      Files.writeString(dir.resolve("leaf/src/test/scala/Broken.scala"), "object Broken { val x: Int = \"no\" }\n")
      def status(r: Option[Json]) =
        r.flatMap(path(_, "result", "content")).collect { case Json.Arr(items) => items.toList }.getOrElse(Nil)
          .flatMap(path(_, "text")).collect { case Json.Str(t) => t }.headOption.getOrElse("").linesIterator.nextOption().getOrElse("")
      ZIO.attemptBlocking {
        val mcp = McpProcess.start(
          dir,
          List(Path.of(java.lang.System.getProperty("java.home"), "bin", "java").toString, "-jar", jar.toString, "--mcp", "--docs-url=none"),
          Map("SBTA_RELEASES_URL" -> repo.toUri.toString),
        )
        try
          mcp.send("""{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":{"name":"spec","version":"1"}}}""")
          mcp.send("""{"jsonrpc":"2.0","method":"notifications/initialized"}""")
          mcp.response(1, 60)
          mcp.send("""{"jsonrpc":"2.0","id":2,"method":"tools/call","params":{"name":"sbt-task","arguments":{"command":"reload; leaf / Compile / compile; leaf / Test / compile"}}}""")
          val chain = mcp.response(2, 300)
          mcp.send("""{"jsonrpc":"2.0","id":3,"method":"tools/call","params":{"name":"sbt-task","arguments":{"command":"nosuchcommand"}}}""")
          val parse = mcp.response(3, 120)
          (status(chain), status(parse))
        finally
          mcp.close()
          stopSbt(dir)
          deleteRecursively(dir)
      }.map { case (chain, parse) =>
        assertTrue(
          chain.startsWith("[error] reload; leaf / Compile / compile; leaf / Test / compile: "),
          chain.contains("Test"),
          chain.contains("Compilation failed"),
          !chain.contains("parse"),
          parse.startsWith("[error] nosuchcommand: "),
          parse.contains("Not a valid command: nosuchcommand"),
        )
      }
    } @@ TestAspect.ifProp("os.name")(!_.toLowerCase.contains("win"))

  /**
   * After a change of `sbt.version`, `reboot` through `sbt-task` (sbt closes the channel
   * and loads the new version in the same JVM) returns, with the commands after it run on
   * the new server, and a reboot to a version that doesn't exist reports why, quickly.
   */
  private def rebootThroughSbtTask(sbtVersion: String) =
    test("sbt-task `reboot` after an sbt.version change switches versions and runs the rest of the line; a failed reboot reports why") {
      val dir   = build(sbtVersion)
      val props = dir.resolve("project/build.properties")
      // A neighbouring release: 1.12.15 → 1.12.14, 2.1.1 → 2.1.0.
      val other = sbtVersion.split('.') match
        case Array(a, b, c)       => s"$a.$b.${c.toInt - 1}"
        case _              => sbtVersion
      def call(mcp: McpProcess, id: Int, command: String, timeoutSeconds: Long) =
        mcp.send(s"""{"jsonrpc":"2.0","id":$id,"method":"tools/call","params":{"name":"sbt-task","arguments":{"command":"$command"}}}""")
        mcp.response(id, timeoutSeconds)
      ZIO.attemptBlocking {
        val mcp = McpProcess.start(
          dir,
          List(Path.of(java.lang.System.getProperty("java.home"), "bin", "java").toString, "-jar", jar.toString, "--mcp", "--docs-url=none"),
          Map("SBTA_RELEASES_URL" -> repo.toUri.toString),
        )
        try
          mcp.send("""{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":{"name":"spec","version":"1"}}}""")
          mcp.send("""{"jsonrpc":"2.0","method":"notifications/initialized"}""")
          mcp.response(1, 60)
          val before = call(mcp, 2, "leaf/sbtVersion", 300)
          Files.writeString(props, s"sbt.version=$other\n")
          // Before the fix, no answer: sbt closes the channel to reboot, without a response.
          val reboot = call(mcp, 3, "reboot; leaf/sbtVersion", 300)
          val after  = call(mcp, 4, "leaf/sbtVersion", 120)
          Files.writeString(props, "sbt.version=1.99.99\n")
          val failed = call(mcp, 5, "reboot", 180)
          Files.writeString(props, s"sbt.version=$sbtVersion\n")
          val back = call(mcp, 6, "leaf/sbtVersion", 300)
          (before, reboot, after, failed, back)
        finally
          mcp.close()
          Files.writeString(props, s"sbt.version=$sbtVersion\n")
          stopSbt(dir)
          deleteRecursively(dir)
      }.map { case (before, reboot, after, failed, back) =>
        def text(r: Option[Json]) = r.map(_.toJson).getOrElse("")
        assertTrue(
          text(before).contains(sbtVersion),
          reboot.isDefined,
          text(reboot).contains("[ok] reboot; leaf/sbtVersion"),
          text(reboot).contains("sbt rebooted"),
          text(reboot).contains(other),
          text(after).contains("[ok] leaf/sbtVersion"),
          text(after).contains(other),
          failed.isDefined,
          text(failed).contains("exited while rebooting"),
          text(failed).contains("1.99.99"), // the launcher's error, from the boot log
          text(back).contains("[ok] leaf/sbtVersion"),
          text(back).contains(sbtVersion),
        )
      }
    } @@ TestAspect.ifProp("os.name")(!_.toLowerCase.contains("win"))

  /**
   * Shut down `dir`'s sbt server; if it doesn't answer (stuck at a prompt), kill the
   * JVMs running in `dir` (found through `/proc`, so only on Linux).
   */
  private def stopSbt(dir: Path): Unit =
    val ran = run(dir, scriptCommand(dir) ++ List("--client", "shutdown"), env = Map("SBTA_RELEASES_URL" -> repo.toUri.toString), timeoutSeconds = 30)
    if ran.exitCode != 0 then
      val real = dir.toRealPath()
      ProcessHandle.allProcesses().filter { p =>
        try Path.of(s"/proc/${p.pid}/cwd").toRealPath() == real catch case scala.util.control.NonFatal(_) => false
      }.forEach(_.destroyForcibly())

  /**
   * `./sbta --update <version>` (and `sbta.bat`, on Windows, which moves its own
   * replacement into place last) replaces both scripts with the release's, from
   * `$SBTA_RELEASES_URL`. The "new release" is this one's scripts pinning 99.0.0.
   */
  private def updateThroughScript(sbtVersion: String) =
    test("the script's --update replaces sbta and sbta.bat with a release's, checked against SHA256SUMS") {
      val dir  = build(sbtVersion)
      val next = repo.resolve("v99.0.0")
      Files.createDirectories(next)
      val sbta = Files.readString(scripts.resolve("sbta")).replace(s"""declare sbta_version="$version"""", """declare sbta_version="99.0.0"""")
      val bat  = Files.readString(scripts.resolve("sbta.bat")).replace(s"set sbta_version=$version", "set sbta_version=99.0.0")
      Files.writeString(next.resolve("sbta"), sbta)
      Files.writeString(next.resolve("sbta.bat"), bat)
      def sha256(text: String) = java.security.MessageDigest.getInstance("SHA-256").digest(text.getBytes(StandardCharsets.UTF_8)).map(b => f"$b%02x").mkString
      Files.writeString(next.resolve("SHA256SUMS"), s"${sha256(sbta)}  sbta\n${sha256(bat)}  sbta.bat\n")
      try
        val ran = script(dir, List("--update", "99.0.0"), timeoutSeconds = 120)
        val (newSbta, newBat) = (Files.readString(dir.resolve("sbta")), Files.readString(dir.resolve("sbta.bat")))
        assertTrue(
          ran.exitCode == 0,
          ran.output.contains(s"updated sbta and sbta.bat from $version to 99.0.0"),
          newSbta == sbta,
          newBat == bat,
          !Files.exists(dir.resolve("sbta.bat.new")),
        )
      finally
        deleteRecursively(next)
        deleteRecursively(dir)
    }

  private def path(json: Json, fields: String*): Option[Json] =
    fields.foldLeft(Option(json))((j, f) => j.flatMap(_.asObject).flatMap(_.get(f)))

  /**
   * Delete `dir`, tolerating files that an exiting sbt removes or writes meanwhile
   * (`--client shutdown` returns before sbt's JVM has finished, e.g. with
   * `project/target/active.json`): a vanished file is skipped, and a directory that
   * gained a file is retried.
   */
  private def deleteRecursively(dir: Path): Unit =
    import java.nio.file.{ DirectoryNotEmptyException, FileVisitResult, NoSuchFileException, SimpleFileVisitor }
    import java.nio.file.attribute.BasicFileAttributes
    def once(): Unit =
      Files.walkFileTree(
        dir,
        new SimpleFileVisitor[Path]:
          override def visitFile(file: Path, attrs: BasicFileAttributes): FileVisitResult =
            Files.deleteIfExists(file); FileVisitResult.CONTINUE
          override def visitFileFailed(file: Path, e: java.io.IOException): FileVisitResult =
            if e.isInstanceOf[NoSuchFileException] then FileVisitResult.CONTINUE else throw e
          override def postVisitDirectory(d: Path, e: java.io.IOException): FileVisitResult =
            if e != null && !e.isInstanceOf[NoSuchFileException] then throw e
            Files.deleteIfExists(d); FileVisitResult.CONTINUE,
      )
    var attempt = 1
    while Files.exists(dir) do
      try once()
      catch
        case _: NoSuchFileException => ()
        case e: DirectoryNotEmptyException =>
          if attempt >= 20 then throw e
          attempt += 1
          Thread.sleep(250)

  /** The jar's MCP server, without sbt, answering `initialize` (so it's up), then stopped by `stop`; returns its exit code and log. */
  private def stoppedMcp(stop: Process => Unit): (Int, String) =
    val dir = Files.createTempDirectory("sbta-exit-")
    try
      val builder = ProcessBuilder(
        Path.of(java.lang.System.getProperty("java.home"), "bin", "java").toString, "-jar", jar.toString, "--mcp", "--start=never", "--docs-url=none",
      ).directory(dir.toFile).redirectError(ProcessBuilder.Redirect.DISCARD)
      builder.environment().put("SBTA_NO_UPDATE_CHECK", "1")
      val process = builder.start()
      val in      = java.io.BufferedReader(java.io.InputStreamReader(process.getInputStream, StandardCharsets.UTF_8))
      process.getOutputStream.write(
        """{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":{"name":"spec","version":"1"}}}
          |""".stripMargin.getBytes(StandardCharsets.UTF_8)
      )
      process.getOutputStream.flush()
      in.readLine()
      stop(process)
      val code = if process.waitFor(60, TimeUnit.SECONDS) then process.exitValue() else { process.destroyForcibly(); -1 }
      (code, Files.readString(dir.resolve("project/target/sbta/mcp.log")))
    finally deleteRecursively(dir)

  private val exitLogging = suite("the MCP server logs how it ends, with its pid")(
    test("stdin closing") {
      val (code, log) = stoppedMcp(_.getOutputStream.close())
      assertTrue(code == 0, """sbta\[\d+\]: exiting: stdin closed""".r.findFirstIn(log).isDefined)
    },
    test("SIGTERM, by name, exiting as the JVM would without a handler") {
      val (code, log) = stoppedMcp(_.destroy()) // SIGTERM
      assertTrue(code == 143, """sbta\[\d+\]: exiting: SIGTERM \(15\)""".r.findFirstIn(log).isDefined)
    },
  ) @@ TestAspect.ifProp("os.name")(!_.toLowerCase.contains("win"))

  def spec = suite("sbta as a launcher")(exitLogging, suiteFor("1.12.15"), suiteFor("2.1.1")) @@ TestAspect.sequential @@
    TestAspect.withLiveClock @@ TestAspect.afterAll(ZIO.succeed(deleteRecursively(repo)))

  /** A newline-delimited JSON-RPC subprocess (an MCP stdio server). */
  final class McpProcess private (process: Process):
    private val responses = java.util.concurrent.ConcurrentHashMap[String, Json]()
    @volatile var nonJson: List[String] = Nil
    private val reader = Thread { () =>
      val in = java.io.BufferedReader(java.io.InputStreamReader(process.getInputStream, StandardCharsets.UTF_8))
      Iterator.continually(in.readLine()).takeWhile(_ != null).filter(_.trim.nonEmpty).foreach { line =>
        line.fromJson[Json] match
          case Right(json) => path(json, "id").foreach(id => responses.put(id.toJson, json))
          case Left(_)     => nonJson = line :: nonJson
      }
    }
    reader.setDaemon(true)
    reader.start()

    def send(line: String): Unit =
      process.getOutputStream.write((line + "\n").getBytes(StandardCharsets.UTF_8))
      process.getOutputStream.flush()

    def response(id: Int, timeoutSeconds: Long): Option[Json] =
      val deadline = java.lang.System.nanoTime() + TimeUnit.SECONDS.toNanos(timeoutSeconds)
      while !responses.containsKey(id.toString) && java.lang.System.nanoTime() < deadline do Thread.sleep(100)
      Option(responses.get(id.toString))

    def close(): Unit =
      process.getOutputStream.close()
      if !process.waitFor(20, TimeUnit.SECONDS) then process.destroyForcibly()

  object McpProcess:
    def start(dir: Path, command: List[String], env: Map[String, String]): McpProcess =
      val builder = ProcessBuilder(command*).directory(dir.toFile).redirectError(ProcessBuilder.Redirect.DISCARD)
      builder.environment().remove("SBT_TERMINAL_PROPS")
      builder.environment().put("SBTA_NO_UPDATE_CHECK", "1")
      env.foreach((k, v) => builder.environment().put(k, v))
      McpProcess(builder.start())
