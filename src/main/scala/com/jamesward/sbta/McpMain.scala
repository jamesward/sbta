package com.jamesward.sbta

import com.jamesward.sbta.BuildTools
import com.jamesward.ziohttp.mcp.*
import com.jamesward.ziohttp.mcp.McpInput.given
import com.jamesward.ziohttp.mcp.McpOutput.given
import com.jamesward.ziohttp.mcp.McpError.given
import com.jamesward.ziohttp.mcp.client.{ McpClient, McpClientConfig }
import zio.*
import zio.http.Client
import zio.json.ast.Json
import zio.schema.{ DeriveSchema, Schema }
import zio.schema.annotation.{ description, fieldNameAliases }

import java.io.{ FileOutputStream, PrintStream }
import java.nio.file.{ Files, Path }
import java.time.LocalTime
import java.time.format.DateTimeFormatter
import scala.util.control.NonFatal

/**
 * `sbta --mcp`: an MCP server on stdio for the build in the current directory. It
 * answers `initialize` and `tools/list` itself, so clients connect right away, and
 * reaches the build through sbt's own server (see [[SbtServer]]), starting it when
 * needed. Cancelling a tool call cancels the sbt command it is running.
 */
object McpMain:

  /** `--setup <clients>`, `--setup=<clients>` or `--setup print` (as `Right(Nil)`), if given. */
  private def setupClients(args: List[String]): Option[Either[String, List[Setup.Client]]] =
    args.indexWhere(a => a == "--setup" || a.startsWith("--setup=")) match
      case -1 => None
      case i =>
        // `--setup kiro,claude` or `--setup kiro claude` (cmd.exe splits arguments at commas, too).
        val following = args.drop(i + 1).takeWhile(!_.startsWith("--"))
        val attached  = if args(i).startsWith("--setup=") then List(args(i).stripPrefix("--setup=")) else Nil
        val value     = Option((attached ++ following).mkString(",")).filter(_.nonEmpty)
        Some(value.toRight(s"--setup needs the MCP client(s): ${Setup.Client.values.map(_.id).mkString(", ")}, or print")
          .flatMap(v => if v.trim.equalsIgnoreCase("print") then Right(Nil) else Setup.Client.parse(v)))

  final case class SbtTaskArgs(
      @description(
        "An sbt command line, as typed at the sbt shell: `reload`, `scalafmtAll`, `clean; compile`, `core / Test / console`. " +
          "It may start with system properties as `./sbta` takes them (`-Dnative=false \"Test / compile; testFull\"`; `-Dkey` " +
          "is the empty string): they're set as `environment.systemProperties` would set them (it wins for a key in both). " +
          "Other launcher options (`-J…`, `--mem`) are refused."
      )
      command: String,
      @description(BuildTools.LogFilterDoc) logFilter: Option[String] = None,
      @description(BuildTools.EnvironmentDoc) environment: Option[BuildTools.Environment] = None,
      @description(BuildTools.BuildDoc) build: Option[String] = None,
  )
  object SbtTaskArgs { given Schema[SbtTaskArgs] = DeriveSchema.gen[SbtTaskArgs] }

  final case class RunBackgroundArgs(
      @description("Project id (see the `projects` tool). Default: the session's current project.") project: Option[String] = None,
      @description("`compile` (the default) or `test`: run a main class of the test sources (e.g. a dev server on the test classpath).")
      configuration: Option[BuildTools.CompileConfiguration] = None,
      @description("Fully-qualified main class. Default: the project's main class; see `main-classes`.") mainClass: Option[String] = None,
      @description("Program arguments, passed verbatim (each element is one argument).") args: Option[List[String]] = None,
      @description(
        "A regular expression the program's output matches once it's ready (e.g. `Started|listening on`): the call " +
          "returns then. Without it the call returns after `waitSeconds` (default 5)."
      )
      ready: Option[String] = None,
      @description("How long to wait for `ready` (default 120 s), or without it before returning (default 5 s).") waitSeconds: Option[Int] = None,
      @description(BuildTools.BuildDoc) build: Option[String] = None,
  )
  object RunBackgroundArgs { given Schema[RunBackgroundArgs] = DeriveSchema.gen[RunBackgroundArgs] }

  final case class JobArgs(@description("The job's id, as `run-background` and `jobs` give it (e.g. `job-1`).") id: String)
  object JobArgs { given Schema[JobArgs] = DeriveSchema.gen[JobArgs] }

  final case class ListTasksArgs(
      @description("Include tasks without a description.") all: Option[Boolean] = None,
      @description("Return detailed help (`help <task>`) for one task instead of the list.") task: Option[String] = None,
      @description(BuildTools.BuildDoc) build: Option[String] = None,
  )
  object ListTasksArgs { given Schema[ListTasksArgs] = DeriveSchema.gen[ListTasksArgs] }

  def run(args: List[String]): Unit =
    setupClients(args).foreach { clients =>
      val base = args.collectFirst { case a if a.startsWith("--project-dir=") => Path.of(a.stripPrefix("--project-dir=")) }
        .getOrElse(Path.of("")).toAbsolutePath.normalize
      clients match
        case Left(error) =>
          java.lang.System.err.println(s"sbta: $error")
          sys.exit(2)
        case Right(Nil) =>
          // `--setup print`: the script says where it is (SBTA_SCRIPT).
          println(Setup.printed(base, sys.env.get("SBTA_SCRIPT").filter(_.nonEmpty)))
          sys.exit(0)
        case Right(cs) =>
          try
            Setup.run(base, cs).foreach(line => println(s"sbta: $line"))
            if cs.contains(Setup.Client.Claude) then
              println(
                s"sbta: .claude/settings.json's `enabledMcpjsonServers` entry has Claude Code start `${Setup.ServerName}` " +
                  "without asking; remove it to be asked"
              )
            println(
              s"""sbta: the MCP server `${Setup.ServerName}` runs `./sbta --mcp`; restart or reconnect the MCP client to load it.
                 |sbta: add this to the project's AGENTS.md (create it if missing; merge with an existing section of the same name):
                 |
                 |${Setup.agentsGuidance}""".stripMargin
            )
            sys.exit(0)
          catch
            case e: IllegalArgumentException =>
              java.lang.System.err.println(s"sbta: ${e.getMessage}")
              sys.exit(1)
    }
    if SbtServer.windows then
      // sbt's server is a named pipe on Windows; sbta speaks to its Unix domain socket only.
      java.lang.System.err.println("sbta: --mcp is not supported on Windows yet (sbt's server there is a named pipe)")
      sys.exit(2)
    var base    = Path.of("").toAbsolutePath
    var start   = StartMode.Eager
    var docsUrl = Option("https://www.javadocs.dev/mcp")
    var resultNotes = true
    args.foreach {
      case a if a.startsWith("--setup") => ()
      case "--no-update-notice"                => resultNotes = false
      case a if a.startsWith("--project-dir=") => base = Path.of(a.stripPrefix("--project-dir=")).toAbsolutePath.normalize
      case "--start=eager"                     => start = StartMode.Eager
      case "--start=lazy"                      => start = StartMode.Lazy
      case "--start=never"                     => start = StartMode.Never
      case a if a.startsWith("--docs-url=")    =>
        val url = a.stripPrefix("--docs-url=").trim
        docsUrl = if url.isEmpty || url == "none" then None else Some(url)
      case other =>
        java.lang.System.err.println(s"sbta: unknown --mcp option $other")
        sys.exit(2)
    }

    // stdout carries MCP messages only: diagnostics go to stderr and to project/target/sbta/mcp.log.
    val logFile = openLog(base)
    // The pid tells apart the lines of servers sharing mcp.log (a client may start two).
    val pid = ProcessHandle.current.pid
    def log(message: String): Unit =
      val line = s"${LocalTime.now.format(DateTimeFormatter.ofPattern("HH:mm:ss"))} sbta[$pid]: $message"
      java.lang.System.err.println(line)
      logFile.foreach { out => out.synchronized { out.println(line); out.flush() } }

    log(s"MCP server ${SbtaBuildInfo.version} for $base (start=${start.toString.toLowerCase}, java ${java.lang.System.getProperty("java.version")})")
    val exit = McpExit(log)
    exit.install()
    val server = SbtServer(base, start, log)
    val jobs   = Jobs(log)
    val tools  = SbtTools(server, log, jobs)
    val code   = CodeTools(server, log, docsTools = docsUrl.isDefined)
    val skills = BuildSkills(server, log)

    if start == StartMode.Eager then
      val booting = Thread(() => { try server.ensureRunning() catch case NonFatal(e) => log(s"starting sbt failed: ${e.getMessage}"); () })
      booting.setDaemon(true)
      booting.start()

    val runtime = Unsafe.unsafe(implicit u => Runtime.unsafe.fromLayer(Runtime.removeDefaultLoggers))
    // MCP tasks (io.modelcontextprotocol/tasks), in this process: a client that handles them
    // follows a slow sbt command in the background. They end with this process.
    val tasks = Unsafe.unsafe(implicit u => runtime.unsafe.run(McpTasks.inMemory).getOrThrowFiberFailure())
    val extensions = (skills.extensions ++ tasks).fold(
      error => { log(s"MCP tasks are off: $error"); skills.extensions },
      identity,
    )

    val mcp: McpServer[Client] =
      val updates = UpdateNotes(base, resultNotes, log, buildNote = () => server.brokenBuildNote)
      val core = McpServer("sbta", SbtaBuildInfo.version)
        .instructions(InstructionsSource(ctx =>
          ZIO.succeed(Some(Instructions + " " + BuildSkills.instructions(ctx) + updates.instructionsNote.fold("")(" " + _)))
        ))
        .withExtensions(extensions)
        .resourceSource(skills.resources)
      // The tools that run sbt commands, which can take minutes: a slow call becomes an MCP task.
      val builds      = Builds(base, tools, jobs, log)
      val sbtCommands =
        (List(sbtTaskTool(builds), listTasksTool(builds), runBackgroundTool(builds)) ++ BuildTools.all(builds.run)).map(BuildTools.asTask(_))
      val handlers =
        sbtCommands ++ List(jobsTool(jobs, base), stopJobTool(jobs, base), globSearchTool(code), inspectTool(code), locationTool(code), usagesTool(code), sourceTool(code), checkTool(code), updateTool(updates))
      val withBuildTools = handlers.map(updates.withNote).foldLeft(core)(_.tool(_))
      docsUrl match
        case Some(url) => withBuildTools.toolSource(updates.withNote(ProxyToolSource(url, log)))
        case None      => withBuildTools

    val served = Unsafe.unsafe(implicit u => runtime.unsafe.run(mcp.serveStdio.provide(Client.default)))
    served match
      case Exit.Success(_)     => exit.exit(ExitReason.StdinClosed, 0)
      case Exit.Failure(cause) =>
        log(cause.prettyPrint)
        exit.exit(ExitReason.Failed(cause.squash.toString), 1)

  private def openLog(base: Path): Option[PrintStream] =
    try
      val dir = base.resolve("project").resolve("target").resolve("sbta")
      Files.createDirectories(dir)
      Some(PrintStream(FileOutputStream(dir.resolve("mcp.log").toFile, true), true, "UTF-8"))
    catch case NonFatal(_) => None

  private val Instructions =
    "Tools for driving this Scala/sbt build through its sbt server. Structured build tools return data: " +
      "`compile`, `test`, `run` (`run-background` for servers, with `jobs` and `stop-job`), `clean`, `publish-local`, " +
      "`projects`, `test-names`, `main-classes`, " +
      "`dependencies` and `show`. `sbt-task` runs any other sbt command, and `list-tasks` lists the tasks. " +
      "Search/inspect Scala 3 symbols read from TASTy (`glob-search`, `inspect`, `symbol-location`, `get-usages`, `get-symbol-source`), and `check` " +
      "Scala 3 sources quickly without compiling. Commands run on sbt's command loop " +
      "one at a time (shared with any other sbt client); cancelling a call cancels its command. " +
      "For a client that supports MCP tasks, an sbt command still running after 10 s continues as a task, " +
      "whose status shows the command and its latest output. " +
      "Documentation tools are proxied from javadocs.dev. `update-sbta` updates the build's sbta scripts."

  /**
   * The notes appended (as more text items, never in `structuredContent`) to every tool
   * result: that the build files don't load (`buildNote`, always), and that a newer sbta
   * release is out (unless `resultNotes` is off; also in the instructions). The update
   * note compares the version the build's `./sbta` pins (so it stops once `update-sbta`
   * has run) with the newest release from the daily check, which is refreshed in the
   * background when the server starts.
   */
  private[sbta] final class UpdateNotes(
      base: Path,
      resultNotes: Boolean,
      log: String => Unit,
      cache: Path = Updates.cacheFile,
      env: String => Option[String] = sys.env.get,
      buildNote: () => Option[String] = () => None,
  ):
    @volatile private var checked = Updates.read(cache)
    if !Updates.checkDisabled(env) then
      Updates.refreshInBackground(cache) { c =>
        checked = c
        c.flatMap(_.latest).foreach(v => log(s"newest sbta release: $v"))
      }

    def current: String = Updates.pinnedVersion(base).getOrElse(SbtaBuildInfo.version)

    def note: Option[String] =
      if Updates.noticesDisabled(env) then None
      else Updates.newer(current, checked).map(Updates.mcpNote(current, _))

    def instructionsNote: Option[String] = note

    def addNote(result: CallToolResult): CallToolResult =
      // A broken build is always noted (unless the result says so already); the update note can be turned off.
      val build = buildNote().filterNot(_ => result.content.exists {
        case ToolContent.Text(t, _) => t.contains("the build failed to load")
        case _                      => false
      })
      val notes = build.toList ++ (if resultNotes then note.toList else Nil)
      if notes.isEmpty then result else result.copy(content = result.content ++ notes.map(ToolContent.text))

    def withNote[R](tool: McpToolHandlerR[R]): McpToolHandlerR[R] =
      new McpToolHandlerR[R]:
        def name: ToolName                = tool.name
        def definition: ToolDefinition    = tool.definition
        override def requiredScopes       = tool.requiredScopes
        override def taskPolicy           = tool.taskPolicy
        def call(args: Option[Json.Obj])  = tool.call(args).map(addNote)
        override def callWithContext(args: Option[Json.Obj], ctx: McpToolContext) =
          tool.callWithContext(args, ctx).map(addNote)

    def withNote[R](source: McpToolSource[R]): McpToolSource[R] =
      new McpToolSource[R]:
        def listTools(ctx: McpToolContext) = source.listTools(ctx)
        def callTool(name: ToolName, args: Option[Json.Obj], ctx: McpToolContext) =
          source.callTool(name, args, ctx).map(addNote)

    def update(version: Option[String]): Either[String, List[String]] =
      Updates.update(
        base,
        version,
        Updates.releasesBase(env),
        () => Updates.latest(),
        deferBat = false,
      )

  final case class UpdateArgs(
      @description("The release to update to, e.g. `1.2.3`. Default: the newest release.") version: Option[String] = None
  )
  object UpdateArgs { given Schema[UpdateArgs] = DeriveSchema.gen[UpdateArgs] }

  private def updateTool(updates: UpdateNotes): McpToolHandler =
    McpTool("update-sbta")
      .description(
        "Update this build's sbta launcher scripts (`sbta` and `sbta.bat`, in the build root) to the newest sbta " +
          "release (or `version`), checked against the release's SHA256SUMS. Only when the user agrees: it changes " +
          "files to commit. The running MCP server keeps its version until the MCP client restarts it."
      )
      .annotations(destructive = OptBool.True, openWorld = OptBool.True)
      .handle[Any, Throwable, UpdateArgs, String] { (args: UpdateArgs) =>
        ZIO.attemptBlockingInterrupt(updates.update(args.version)).flatMap {
          case Right(lines) => ZIO.succeed(lines.mkString("\n"))
          case Left(error)  => ZIO.fail(RuntimeException(error))
        }
      }

  final case class GlobSearchArgs(
      // Other search tools call this `pattern`, and agents do too: accept that as well.
      @description(
        "What to search for: a name or glob (`*Service`, `Foo*`), optionally qualified by its package, class or object " +
          "(`com.example.Api.Version*`); `*` (or empty) with `inPackage` lists the package."
      )
      @fieldNameAliases("pattern")
      query: String,
      @description("Restrict to a package, e.g. `com.example` (recommended), or to a class's or object's members.") inPackage: Option[String] = None,
      @description("Only symbols of these kinds. Default: every kind but `package` (packages are found only when asked for).")
      kinds: Option[List[SymbolKind]] = None,
  )
  object GlobSearchArgs { given Schema[GlobSearchArgs] = DeriveSchema.gen[GlobSearchArgs] }

  final case class SymbolArgs(@description("A fully-qualified name, e.g. `com.example.Service`.") symbol: String)
  object SymbolArgs { given Schema[SymbolArgs] = DeriveSchema.gen[SymbolArgs] }

  final case class CheckArgs(
      @description(
        "Source paths, absolute or relative to the build root, all of one module (project + Compile/Test): checked with " +
          "the module's sources changed since its last compile. Or leave it out and give `project`."
      )
      files: Option[List[String]] = None,
      @description("Unsaved content to check instead of the file on disk (exactly one file in `files`).") content: Option[String] = None,
      @description(
        "Instead of `files`: check every source of this project (an id, see the `projects` tool), e.g. after changing an API."
      )
      project: Option[String] = None,
      @description(
        "With `project`: `compile` (main sources, the default) or `test` (test sources, checked with the main sources " +
          "from source, so a main change that breaks a test shows)."
      )
      configuration: Option[BuildTools.CompileConfiguration] = None,
  )
  object CheckArgs { given Schema[CheckArgs] = DeriveSchema.gen[CheckArgs] }

  private def globSearchTool(code: CodeTools): McpToolHandler =
    McpTool("glob-search")
      .description(
        "Search Scala 3 symbols by unqualified name in this build's projects (read from their TASTy). Dependency " +
          "jars are used to resolve types, and are searched only as an `inPackage` the build has nothing in, e.g. " +
          "{\"query\":\"*\",\"inPackage\":\"com.dependency\"}; `inspect` reads any of their classes, objects or " +
          "packages by name. Set `inPackage` to restrict to a package; `query`=\"*\" (or empty) with `inPackage` LISTS " +
          "ALL symbols in it, e.g. {\"query\":\"*\",\"inPackage\":\"com.example\"}. Returns each match's kind and " +
          "fully-qualified name. `kinds` restricts the kinds, e.g. {\"query\":\"*Client*\",\"kinds\":[\"class\",\"trait\"]}. " +
          "The project is compiled first (unless sbt is busy) so new symbols appear."
      )
      .annotations(readOnly = OptBool.True)
      .handle[Any, Throwable, GlobSearchArgs, String] { (args: GlobSearchArgs) =>
        ZIO.attemptBlockingInterrupt(code.globSearch(args.query, args.inPackage, args.kinds.toList.flatten.toSet))
      }

  private def inspectTool(code: CodeTools): McpToolHandler =
    McpTool("inspect")
      .description(
        "Inspect a Scala 3 symbol by fully-qualified name: its public members as Scala signatures. Works for " +
          "this build and its dependencies: a class, trait or object (also nested in an object), with its " +
          "companion's members (`Foo$` for just the companion, e.g. its givens); a type (an opaque type, with its " +
          "companion's members), object or member inside an object, e.g. `com.example.Api.Version`; and a package, " +
          "`com.example` (or `com.example.package`), with its types and its top-level definitions."
      )
      .annotations(readOnly = OptBool.True)
      .handle[Any, Throwable, SymbolArgs, String] { (args: SymbolArgs) =>
        ZIO.attemptBlockingInterrupt(code.inspect(args.symbol))
      }

  private def usagesTool(code: CodeTools): McpToolHandler =
    McpTool("get-usages")
      .description(
        "Find every reference to a Scala 3 symbol in this build's main and test code, read from the compiled TASTy: " +
          "calls and values, objects (`Foo(…)` and its patterns too), types written in the source, imports inside a " +
          "class or object, and calls through an override. Name it as for `inspect`: a class, trait or object with its companion " +
          "(`Foo$` for the companion alone), a type, or a member with all its overloads " +
          "(`com.example.Service.run`, or a top-level `com.example.helper`). Use it before renaming or changing a " +
          "signature, instead of text search. Returns `path:line:column: <source line>` per usage. Not found: calls " +
          "to `inline` methods (TASTy records only their expansion) and a file's top-level imports. The main and " +
          "test sources are compiled first (unless sbt is busy)."
      )
      .annotations(readOnly = OptBool.True)
      .handle[Any, Throwable, SymbolArgs, String] { (args: SymbolArgs) =>
        ZIO.attemptBlockingInterrupt(code.usages(args.symbol))
      }

  private def sourceTool(code: CodeTools): McpToolHandler =
    McpTool("get-symbol-source")
      .description(
        "Return the source of a Scala 3 symbol's definition in this build, with its doc comment and annotations, " +
          "read from the positions in its TASTy: `path:startLine-endLine`, then the lines. Name it as for `inspect`: " +
          "a class, trait or object with its companion (`Foo$` for the companion alone), a type, or a member with all " +
          "its overloads (`com.example.Service.run`). Use it instead of searching files for `def run` and reading " +
          "around it. For a dependency's symbol it gives the file and lines as compiled, for the javadocs.dev tools."
      )
      .annotations(readOnly = OptBool.True)
      .handle[Any, Throwable, SymbolArgs, String] { (args: SymbolArgs) =>
        ZIO.attemptBlockingInterrupt(code.symbolSource(args.symbol))
      }

  private def locationTool(code: CodeTools): McpToolHandler =
    McpTool("symbol-location")
      .description(
        "Return the source location (`path:line`) of a Scala 3 symbol (a class, object, trait, a type or object " +
          "inside an object, or a top-level/static term), read from its defining tree in TASTy."
      )
      .annotations(readOnly = OptBool.True)
      .handle[Any, Throwable, SymbolArgs, String] { (args: SymbolArgs) =>
        ZIO.attemptBlockingInterrupt(code.location(args.symbol))
      }

  private def checkTool(code: CodeTools): McpToolHandler =
    McpTool("check")
      .description(
        "Fast syntax + type check of Scala 3 source files WITHOUT compiling: no class files, and it doesn't wait " +
          "behind a running build or `~` watch. It runs the module's own Scala compiler, kept warm in sbta, through " +
          "every checking phase (parser, typer, macro/inline expansion, override and abstract-member checks, " +
          "pattern-match exhaustivity, unused/deprecation warnings) with the module's classpath and scalacOptions, " +
          "stopping before bytecode generation. Use it after each edit; run `compile`/`test` before finishing. " +
          "Give `files` (the edited files: sources of their module changed since its last compile are checked along), " +
          "or `project` and `configuration` to check a whole module, like `compile` (after changing an API, " +
          "`configuration`: \"test\" checks the tests with the main sources they call). Other modules are seen as of " +
          "their last compile. Returns `[ok]`/`[error]`, counts, and diagnostics as `path:line:column: severity: message`."
      )
      .annotations(readOnly = OptBool.True)
      .handle[Any, Throwable, CheckArgs, String] { (args: CheckArgs) =>
        ZIO.attemptBlockingInterrupt(
          code.check(args.files.getOrElse(Nil), args.content, args.project, args.configuration.map(_.toString))
        )
      }

  /** `f` on the tools of the build `build` names; a build that can't be driven fails the call (inside [[Activity.reporting]]). */
  private def inBuild(builds: Builds, build: Option[String])(f: SbtTools => String): String =
    builds.tools(build).fold(error => throw IllegalArgumentException(error), f)

  private def sbtTaskTool(builds: Builds): McpToolHandler =
    McpTool("sbt-task")
      .description(
        "Run any sbt command line in this build and return its status (`[ok] <cmd>` or `[error] <cmd>: …`), the " +
          "elapsed time, the output (a long one's warnings, errors and last 30 lines; `logFilter` picks lines, e.g. " +
          "`tests passed|✗`), and the file holding the whole output. " +
          "It runs on sbt's command loop like a command typed at the sbt shell, after any command already running. " +
          "Prefer the structured tools (`compile`, `test`, `run`, …) where one fits. Use this for anything else, " +
          "e.g. `reload`, `set …`, `scalafmtAll`, or chains like `clean; compile`. A command copied from `./sbta` with " +
          "leading `-D` system properties works: they're set as `environment.systemProperties`, and the note says so."
      )
      .annotations(destructive = OptBool.True, openWorld = OptBool.True)
      .handleWithContext[Any, Throwable, SbtTaskArgs, String] { (args: SbtTaskArgs, ctx: McpToolContext) =>
        Activity.reporting(ctx, BuildTools.ReportEvery)(inBuild(builds, args.build)(_.sbtTask(args.command, args.logFilter, BuildTools.environmentArgs(args.environment))))
      }

  private def runBackgroundTool(builds: Builds): McpToolHandler =
    McpTool("run-background")
      .description(
        "Start a project's main class in the background (a server, say) and return once its output matches `ready`, " +
          "with its job id, pid and last output lines; it keeps running while you work, without blocking sbt. Compiles " +
          "first. Runs as sbt would (the configuration's classpath, `run / javaOptions`, `run / envVars`, working " +
          "directory). `jobs` lists the jobs with their output, `stop-job` stops one, and all stop when the MCP server " +
          "exits. Use it instead of starting sbt in the background from a shell."
      )
      .annotations(readOnly = OptBool.False, destructive = OptBool.True, idempotent = OptBool.False, openWorld = OptBool.True)
      .handleWithContext[Any, Throwable, RunBackgroundArgs, String] { (args: RunBackgroundArgs, ctx: McpToolContext) =>
        Activity.reporting(ctx, BuildTools.ReportEvery)(inBuild(builds, args.build)(_.runBackground(
          args.project,
          args.configuration.contains(BuildTools.CompileConfiguration.test),
          args.mainClass,
          args.args.getOrElse(Nil),
          args.ready,
          args.waitSeconds,
        )))
      }

  private def jobsTool(jobs: Jobs, base: Path): McpToolHandler =
    McpTool("jobs")
      .description("List the programs `run-background` started: id, main class, pid, running or exit code, and each one's last output lines.")
      .annotations(readOnly = OptBool.True)
      .handle[Any, Throwable, String] {
        ZIO.succeed(jobs.all match
          case Nil => "no background jobs (`run-background` starts one)"
          case all =>
            all.map { job =>
              val state = job.exitCode.fold(s"running ${Activity.format(Duration.fromMillis(java.lang.System.currentTimeMillis() - job.startedAt))}")(c => s"exited with $c")
              s"${job.id}: ${job.launch.mainClass} (pid ${job.process.pid}), $state\n" + Jobs.describe(job, base.toAbsolutePath.normalize, lines = 10)
            }.mkString("\n\n")
        )
      }

  private def stopJobTool(jobs: Jobs, base: Path): McpToolHandler =
    McpTool("stop-job")
      .description("Stop a program `run-background` started (and the processes it started), and return its last output lines.")
      .annotations(readOnly = OptBool.False, destructive = OptBool.True, idempotent = OptBool.True)
      .handle[Any, Throwable, JobArgs, String] { (args: JobArgs) =>
        jobs.get(args.id) match
          case None => ZIO.fail(IllegalArgumentException(s"no job ${args.id} (see `jobs`)"))
          case Some(job) =>
            ZIO.attemptBlockingInterrupt {
              jobs.stop(job)
              s"stopped ${job.id} (${job.launch.mainClass})\n" + Jobs.describe(job, base.toAbsolutePath.normalize)
            }
      }

  private def listTasksTool(builds: Builds): McpToolHandler =
    McpTool("list-tasks")
      .description(
        "List the build's tasks with their descriptions (sbt's `tasks`; `all` for every task, `tasks -V`), or with " +
          "`task`, the detailed help for one task (`help <task>`)."
      )
      .annotations(readOnly = OptBool.True)
      .handleWithContext[Any, Throwable, ListTasksArgs, String] { (args: ListTasksArgs, ctx: McpToolContext) =>
        Activity.reporting(ctx, BuildTools.ReportEvery)(inBuild(builds, args.build)(_.listTasks(args.all.contains(true), args.task)))
      }

  /**
   * Proxies an upstream MCP server (javadocs.dev by default): its tools are merged into
   * `tools/list`, and a call to any other tool name is forwarded. An unreachable upstream
   * gives an empty list or an `isError` result, never a failure of this server.
   */
  private final class ProxyToolSource(url: String, log: String => Unit) extends McpToolSource[Client]:
    private val clientInfo = Implementation("sbta-docs-proxy", SbtaBuildInfo.version)

    def listTools(ctx: McpToolContext): ZIO[Client, Nothing, Chunk[ToolDefinition]] =
      ZIO.scoped(McpClient.connect(McpClientConfig(url, clientInfo = clientInfo)).flatMap(_.listTools))
        .catchAll(e => ZIO.succeed(log(s"docs proxy ($url) listTools failed: $e")).as(Chunk.empty))

    def callTool(name: ToolName, args: Option[Json.Obj], ctx: McpToolContext): ZIO[Client, Nothing, CallToolResult] =
      ZIO.scoped(McpClient.connect(McpClientConfig(url, clientInfo = clientInfo)).flatMap(_.callTool(name.value, args.getOrElse(Json.Obj()))))
        .retry(Schedule.exponential(500.millis) && Schedule.recurs(2))
        .catchAll(e =>
          ZIO.succeed(log(s"docs proxy ($url) callTool '${name.value}' failed: $e")).as(
            CallToolResult(content = Chunk(ToolContent.text(s"proxy to $url failed for '${name.value}': $e")), isError = Some(true))
          )
        )
