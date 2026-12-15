package com.jamesward.sbta

import com.jamesward.sbta.{ ModuleCheck, SbtaCheck, SymbolIndexState }
import zio.json.ast.Json

import java.net.URI
import java.nio.charset.StandardCharsets
import java.nio.file.{ Files, Path }
import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

/**
 * `check` and the symbol tools (`glob-search`, `inspect`, `symbol-location`): the
 * plugin's engines (a warm, isolated copy of the module's own Scala compiler; TASTy
 * Query readers), run in sbta's JVM and fed from BSP: each module's compiler jars,
 * classpath, options, class and source directories.
 *
 * That module data comes from requests sbt queues on its command loop, so it is
 * cached (until a build definition file changes, or sbt restarts) and, while sbt is
 * busy, the cached copy is used: a check never waits behind a running build.
 */
/** @param docsTools the javadocs.dev tools are proxied, so "not found" answers can point to them */
final class CodeTools(server: SbtServer, log: String => Unit, docsTools: Boolean = false):

  /** One BSP build target (a project's Compile or Test configuration) and what `check` needs from it. */
  final case class Module(
      uri: String,
      build: Path,
      project: String,
      configuration: String,
      scalaVersion: String,
      compilerJars: List[Path],
      classpath: List[Path],
      classDirectory: Option[Path],
      options: List[String],
      sourceDirectories: List[Path],
      sourceFiles: List[Path],
  ):
    def label = s"$project/$configuration"

  private final case class Model(fingerprint: Vector[String], modules: List[Module])

  /** Kept on disk too (`project/target/sbta/modules.json`), so a new sbta process doesn't wait behind a busy sbt. */
  private val cacheFile = server.runtimeDir.resolve("modules.json")

  @volatile private var cached: Option[Model] = readCache()

  private def writeCache(model: Model): Unit =
    try
      def strs(xs: List[Path]) = Json.Arr(xs.map(p => Json.Str(p.toString))*)
      val json = Json.Obj(
        "fingerprint" -> Json.Arr(model.fingerprint.map(Json.Str(_))*),
        "modules" -> Json.Arr(model.modules.map { m =>
          Json.Obj(
            "uri" -> Json.Str(m.uri), "build" -> Json.Str(m.build.toString), "project" -> Json.Str(m.project),
            "configuration" -> Json.Str(m.configuration), "scalaVersion" -> Json.Str(m.scalaVersion),
            "compilerJars" -> strs(m.compilerJars), "classpath" -> strs(m.classpath),
            "classDirectory" -> m.classDirectory.fold(Json.Null)(p => Json.Str(p.toString)),
            "options" -> Json.Arr(m.options.map(Json.Str(_))*),
            "sourceDirectories" -> strs(m.sourceDirectories), "sourceFiles" -> strs(m.sourceFiles),
          )
        }*),
      )
      Files.createDirectories(cacheFile.getParent)
      val temp = Files.createTempFile(cacheFile.getParent, "modules", ".tmp")
      Files.writeString(temp, json.toString, StandardCharsets.UTF_8)
      Files.move(temp, cacheFile, java.nio.file.StandardCopyOption.REPLACE_EXISTING, java.nio.file.StandardCopyOption.ATOMIC_MOVE)
    catch case NonFatal(e) => log(s"could not write $cacheFile: $e")

  private def readCache(): Option[Model] =
    try
      if !Files.isRegularFile(cacheFile) then None
      else
        Json.decoder.decodeJson(Files.readString(cacheFile, StandardCharsets.UTF_8)).toOption.flatMap(_.asObject).map(_.fields.toMap).map { root =>
          def strList(j: Option[Json]) = j.collect { case Json.Arr(xs) => xs.toList.collect { case Json.Str(v) => v } }.getOrElse(Nil)
          val modules = root.get("modules").collect { case Json.Arr(xs) => xs.toList }.getOrElse(Nil).flatMap(_.asObject).map(_.fields.toMap).map { m =>
            def str(k: String) = m.get(k).collect { case Json.Str(v) => v }.getOrElse("")
            Module(
              str("uri"), Path.of(str("build")), str("project"), str("configuration"), str("scalaVersion"),
              strList(m.get("compilerJars")).map(Path.of(_)), strList(m.get("classpath")).map(Path.of(_)),
              m.get("classDirectory").collect { case Json.Str(v) => Path.of(v) }, strList(m.get("options")),
              strList(m.get("sourceDirectories")).map(Path.of(_)), strList(m.get("sourceFiles")).map(Path.of(_)),
            )
          }
          Model(strList(root.get("fingerprint")).toVector, modules)
        }
    catch case NonFatal(_) => None

  private def root: Path = server.base.toAbsolutePath.normalize

  // ---- the module model (BSP) ----

  /**
   * The modules, with a note when they may be out of date. Uses the cache when the
   * build definition is unchanged; otherwise asks sbt, unless it is busy and a cached
   * copy exists.
   */
  private def model(): (List[Module], Option[String]) =
    val current = server.buildFingerprint()
    cached match
      case Some(m) if m.fingerprint == current => (m.modules, None)
      case previous =>
        server.session { s =>
          val loaded =
            if previous.isDefined then loadModules(s, unlessBusy = true)
            else loadModules(s, unlessBusy = false)
          loaded match
            case Some(modules) =>
              val model = Model(current, modules)
              cached = Some(model)
              writeCache(model)
              (modules, None)
            case None =>
              (previous.get.modules, Some("sbt is busy: using the module settings read before the build definition changed"))
        }

  private def loadModules(s: Session, unlessBusy: Boolean): Option[List[Module]] =
    def ask(method: String, params: Json): Option[Json] =
      if unlessBusy then s.bspUnlessBusy(method, params) else Some(s.bsp(method, params))
    for
      targetsResult <- ask("workspace/buildTargets", Json.Obj())
      targets = arr(targetsResult, "targets").flatMap(_.asObject).flatMap { t =>
                  val fields = t.fields.toMap
                  for
                    uri  <- fields.get("id").flatMap(obj(_, "uri")).collect { case Json.Str(u) => u }
                    data <- fields.get("data").flatMap(_.asObject).map(_.fields.toMap)
                    (build, project, config) <- parseTarget(uri)
                  yield (uri, build, project, config, data)
                }
      ids = Json.Obj("targets" -> Json.Arr(targets.map(t => Json.Obj("uri" -> Json.Str(t._1)))*))
      options <- ask("buildTarget/scalacOptions", ids)
      sources <- ask("buildTarget/sources", ids)
    yield
      val optionsByUri = items(options)
      val sourcesByUri = items(sources)
      targets.map { case (uri, build, project, config, data) =>
        val opt = optionsByUri.getOrElse(uri, Map.empty)
        val src = sourcesByUri.get(uri).flatMap(_.get("sources")).collect { case Json.Arr(xs) => xs.toList }.getOrElse(Nil)
          .flatMap(_.asObject).map(_.fields.toMap)
        def srcPaths(kind: Int) = src.filter(_.get("kind").collect { case Json.Num(n) => n.intValue }.contains(kind))
          .flatMap(_.get("uri")).collect { case Json.Str(u) => path(u) }.flatten
        Module(
          uri = uri,
          build = build,
          project = project,
          configuration = config,
          scalaVersion = data.get("scalaVersion").collect { case Json.Str(v) => v }.getOrElse(""),
          compilerJars = data.get("jars").collect { case Json.Arr(js) => js.toList.collect { case Json.Str(u) => u } }.getOrElse(Nil).flatMap(path),
          classpath = opt.get("classpath").collect { case Json.Arr(cs) => cs.toList.collect { case Json.Str(u) => u } }.getOrElse(Nil).flatMap(path),
          classDirectory = opt.get("classDirectory").collect { case Json.Str(u) => u }.flatMap(path),
          options = opt.get("options").collect { case Json.Arr(os) => os.toList.collect { case Json.Str(o) => o } }.getOrElse(Nil),
          sourceDirectories = srcPaths(2),
          sourceFiles = srcPaths(1),
        )
      }

  private def parseTarget(uri: String): Option[(Path, String, String)] =
    try
      val parsed = URI.create(uri)
      val build  = Path.of(URI(parsed.getScheme, parsed.getSchemeSpecificPart, null)).toAbsolutePath.normalize
      Option(parsed.getFragment).map(_.split('/')).collect { case Array(project, config) => (build, project, config) }
    catch case NonFatal(_) => None

  private def path(uri: String): Option[Path] =
    try Some(Path.of(URI.create(uri)).toAbsolutePath.normalize) catch case NonFatal(_) => None

  private def obj(json: Json, field: String): Option[Json] = json.asObject.flatMap(_.get(field))
  private def arr(json: Json, field: String): List[Json] =
    obj(json, field).collect { case Json.Arr(xs) => xs.toList }.getOrElse(Nil)
  private def items(result: Json): Map[String, Map[String, Json]] =
    arr(result, "items").flatMap(_.asObject).map(_.fields.toMap).flatMap { item =>
      item.get("target").flatMap(obj(_, "uri")).collect { case Json.Str(u) => u -> item }
    }.toMap

  // ---- check ----

  /**
   * `check`: the `files` (with their module's sources changed since its last compile), or
   * every source of `project`'s `configuration`. A test configuration is checked with the
   * project's main sources, from source, so a main change that breaks the tests shows.
   */
  def check(files: List[String], content: Option[String], project: Option[String], configuration: Option[String]): String =
    def fail(message: String) = s"check: $message"
    val paths = files.map(_.trim).filter(_.nonEmpty).map(f => root.resolve(f).toAbsolutePath.normalize).distinct
    project.map(_.trim).filter(_.nonEmpty) match
      case Some(_) if paths.nonEmpty => fail("give `files`, or `project` (and `configuration`) for a whole module, not both")
      case Some(_) if content.isDefined => fail("`content` goes with one file in `files`")
      case Some(id) => checkModule(id, configuration.map(_.trim.toLowerCase).filter(_.nonEmpty).getOrElse("compile"))
      case None if configuration.exists(_.trim.nonEmpty) => fail("`configuration` goes with `project`")
      case None => checkFiles(paths, content)

  private def checkFiles(paths: List[Path], content: Option[String]): String =
    def fail(message: String) = s"check: $message"
    if paths.isEmpty then fail("provide the files to check in `files`, or a `project` to check a whole module")
    else if content.isDefined && paths.size != 1 then fail("`content` can only be used with exactly one file")
    else
      paths.find(p => !p.toString.endsWith(".scala")).map(p => fail(s"only .scala files can be checked: $p"))
        .orElse(if content.isEmpty then paths.find(p => !Files.isRegularFile(p)).map(p => fail(s"file not found: $p")) else None)
        .getOrElse {
          val (modules, note) = model()
          val owners = paths.map(p => p -> ownerOf(modules, p))
          owners.collectFirst { case (p, None) => fail(s"$p is not in a source directory of any project") }.getOrElse {
            val distinct = owners.flatMap(_._2).distinct
            if distinct.size != 1 then
              fail(s"files belong to different modules (${distinct.map(_.label).mkString(", ")}); check each module separately")
            else
              val module = distinct.head
              supported(module).getOrElse {
                val overlays = content.map(text => Map(paths.head -> text)).getOrElse(Map.empty)
                SbtaCheck.run(moduleConfig(module, note), paths, overlays, ModuleCheck.Scope.Files, root)
              }
          }
        }

  private def checkModule(id: String, configuration: String): String =
    def fail(message: String) = s"check: $message"
    if configuration != "compile" && configuration != "test" then fail(s"`configuration` is `compile` or `test`, not `$configuration`")
    else
      val (modules, note) = model()
      // A project of the root build by its id, or of another build as `{<build uri>}id` or by a unique id.
      def named(m: Module) =
        if !id.startsWith("{") then m.project == id
        else
          val (build, project) = id.stripPrefix("{").span(_ != '}')
          project.drop(1) == m.project && path(build).contains(m.build)
      val candidates = modules.filter(named)
      val inRoot     = candidates.filter(_.build == root)
      val ofProject  = if inRoot.nonEmpty then inRoot else candidates
      ofProject.map(m => (m.build, m.project)).distinct match
        case Nil => fail(s"no project `$id` (see the `projects` tool)")
        case List(_) =>
          def config(name: String) = ofProject.find(_.configuration.equalsIgnoreCase(name))
          (config(configuration), config("compile")) match
            case (None, _) => fail(s"`$id` has no $configuration configuration")
            case (Some(module), main) =>
              supported(module).getOrElse {
                val base = moduleConfig(module, note)
                val withMain = main.filter(_ => configuration == "test").fold(base) { m =>
                  // The main sources from source: their compiled classes would hide what changed.
                  base.copy(
                    sources = (base.sources ++ moduleConfig(m, None).sources).distinct,
                    classpath = base.classpath.filterNot(m.classDirectory.contains),
                    includes = List(s"${m.project}/${m.configuration.toLowerCase}"),
                  )
                }
                SbtaCheck.run(withMain, Nil, Map.empty, ModuleCheck.Scope.Module, root)
              }
        case _ => fail(s"`$id` names projects of several builds; use `{<build uri>}$id`")

  private def supported(module: Module): Option[String] =
    Option.unless(SbtaCheck.isSupportedScala(module.scalaVersion))(
      s"check: ${module.project} uses Scala ${module.scalaVersion}; check supports Scala 3.3 and later"
    )

  /** The module whose source directories contain `path`, by the most specific directory. */
  private def ownerOf(modules: List[Module], path: Path): Option[Module] =
    modules.flatMap { m =>
      (m.sourceDirectories.filter(path.startsWith).map(_.getNameCount) ++
        m.sourceFiles.filter(_ == path).map(_.getNameCount + 1)).maxOption.map(_ -> m)
    }.sortBy(-_._1).headOption.map(_._2)

  private def moduleConfig(m: Module, note: Option[String]): ModuleCheck.ModuleConfig =
    val sources = (m.sourceDirectories.flatMap(sourcesUnder) ++ m.sourceFiles).distinct
    // The module's last compile: its newest class file. Sources changed since then are
    // re-checked from source too (their compiled classes are stale).
    val lastCompile = m.classDirectory.flatMap(newestFile)
    ModuleCheck.ModuleConfig(
      projectId = m.project,
      configuration = m.configuration.toLowerCase,
      scalaVersion = m.scalaVersion,
      compilerJars = m.compilerJars,
      classpath = (m.classDirectory.toList ++ m.classpath).distinct,
      scalacOptions = m.options,
      sources = sources,
      recordedStamps = lastCompile.map(_ => sources.map(_ -> "compiled").toMap),
      currentStamp = (source, previous) =>
        lastCompile.map(compiled => if modified(source) > compiled then "changed" else previous),
      notes = note.toList,
    )

  private def sourcesUnder(dir: Path): List[Path] =
    if !Files.isDirectory(dir) then Nil
    else
      try Using.resource(Files.walk(dir))(_.iterator.asScala.filter { p =>
        val name = p.getFileName.toString
        (name.endsWith(".scala") || name.endsWith(".java")) && Files.isRegularFile(p)
      }.map(_.toAbsolutePath.normalize).toList)
      catch case NonFatal(_) => Nil

  private def newestFile(dir: Path): Option[Long] =
    if !Files.isDirectory(dir) then None
    else
      try Using.resource(Files.walk(dir))(_.iterator.asScala.filter(Files.isRegularFile(_)).map(modified).maxOption)
      catch case NonFatal(_) => None

  private def modified(p: Path): Long =
    try Files.getLastModifiedTime(p).toMillis catch case NonFatal(_) => Long.MaxValue

  // ---- symbols ----

  /**
   * Bring the symbol index up to date: compile the root build's main sources (and,
   * with `withTests`, its test sources) unless sbt is busy, in which case the last
   * compile is used, and point the index at their class directories and classpaths.
   * Searches cover the main sources; usages, the test sources too. Returns a note for
   * the result, if any.
   */
  private def refreshSymbols(withTests: Boolean = false): Option[String] =
    val (modules, modelNote) = model()
    val main  = modules.filter(m => m.build == root && m.configuration == "Compile")
    val tests = modules.filter(m => m.build == root && m.configuration == "Test")
    val compiled = if withTests then main ++ tests else main
    val compileNote =
      if compiled.isEmpty then None
      else
        try
          server.session { s =>
            val ids = Json.Obj("targets" -> Json.Arr(compiled.map(m => Json.Obj("uri" -> Json.Str(m.uri)))*))
            // sbt 1 doesn't report a queued request: bound the wait instead.
            s.bspUnlessBusy("buildTarget/compile", ids, maxWaitMillis = 10_000) match
              case None => Some("sbt is busy (or the compile takes longer than 10 s): symbols are as of the last compile")
              case Some(result) =>
                val status = obj(result, "statusCode").collect { case Json.Num(n) => n.intValue }
                Option.when(status.exists(_ != 1))(Failed)
          }
        catch
          case e: InterruptedException => throw e
          case e: RpcError             => Some(Failed)
    val classDirs = main.flatMap(_.classDirectory)
    val allDirs   = (classDirs ++ tests.flatMap(_.classDirectory)).distinct
    val entries   = (allDirs ++ main.flatMap(_.classpath) ++ tests.flatMap(_.classpath)).distinct.filter(Files.exists(_))
    val version   = main.map(_.scalaVersion).filter(_.nonEmpty).maxByOption(versionKey).getOrElse("")
    val stamp     = allDirs.map(d => s"$d\u0000${tastyDigest(d)}")
    val fingerprint = (entries.map(_.toString) ++ stamp).toVector
    SymbolIndexState.update("sbta", entries, fingerprint, version, classDirs.filter(Files.exists(_)), allDirs.filter(Files.exists(_)))
    if !indexed.contains(fingerprint) then
      prime()
      indexed = Some(fingerprint)
    (modelNote.toList ++ compileNote.toList).reduceOption(_ + "; " + _)

  @volatile private var indexed: Option[Vector[String]] = None

  /**
   * A digest of a class directory's TASTy files. Content, not timestamps: sbt 2 can
   * rewrite unchanged class files (restoring them from its cache), and rebuilding the
   * index takes seconds.
   */
  private def tastyDigest(dir: Path): String =
    if !Files.isDirectory(dir) then "missing"
    else
      try
        Using.resource(Files.walk(dir)) { paths =>
          val crc = java.util.zip.CRC32()
          paths.iterator.asScala.filter(_.getFileName.toString.endsWith(".tasty")).toList.sorted.foreach { p =>
            crc.update(dir.relativize(p).toString.getBytes(StandardCharsets.UTF_8))
            crc.update(Files.readAllBytes(p))
          }
          java.lang.Long.toHexString(crc.getValue)
        }
      catch case NonFatal(_) => "unreadable"

  /**
   * A new index reads the build's classes on its first search, which can take longer
   * than a search's 10 s budget (then it finds nothing). Read them now, until a search
   * fits in the budget (at most three rounds).
   */
  private def prime(): Unit =
    val started = System.nanoTime()
    var rounds  = 0
    var done    = false
    while !done && rounds < 3 do
      val t = System.nanoTime()
      SymbolIndexState.globSearchResult("\u0000", None, 1)
      rounds += 1
      done = System.nanoTime() - t < 8_000_000_000L
    log(s"symbol index ready in ${(System.nanoTime() - started) / 1_000_000} ms ($rounds rounds)")

  private val Failed = "the project does not currently compile — symbols reflect the last successful compile"

  private def versionKey(version: String): (Int, Int, Int) =
    val n = version.split("[.-]").iterator.take(3).map(_.toIntOption.getOrElse(0)).toVector.padTo(3, 0)
    (n(0), n(1), n(2))

  def globSearch(query: String, inPackage: Option[String], kinds: Set[SymbolKind] = Set.empty): String =
    val wildcard = { val q = query.trim; q.isEmpty || q == "*" }
    if wildcard && inPackage.forall(_.trim.isEmpty) then
      "to list all symbols, provide `inPackage` (e.g. {\"query\":\"*\",\"inPackage\":\"com.example\"})"
    else
      val note = refreshSymbols()
      val body = SymbolIndexState.globSearchResult(query, inPackage.map(_.trim).filter(_.nonEmpty), kinds = kinds) match
        case SymbolIndexState.QueryResult.Unavailable(message) => message
        case SymbolIndexState.QueryResult.Available(hits) =>
          if hits.isEmpty then CodeTools.noMatches(query, inPackage.map(_.trim).filter(_.nonEmpty), docsTools)
          else hits.map(h => s"${h.kind} ${h.fqn}").mkString("\n")
      withNote(body, note)

  def inspect(symbol: String): String =
    val note = refreshSymbols()
    val body = SymbolIndexState.inspectResult(symbol.trim) match
      case SymbolIndexState.QueryResult.Unavailable(message) => message
      case SymbolIndexState.QueryResult.Available(result)    => result.getOrElse(CodeTools.notFound(symbol, docsTools))
    withNote(body, note)

  /**
   * The references to a symbol in the root build's main and test code, as
   * `path:line:column: <source line>`, grouped by file.
   */
  def usages(symbol: String): String =
    val note = refreshSymbols(withTests = true)
    val body = SymbolIndexState.usagesResult(symbol.trim) match
      case SymbolIndexState.QueryResult.Unavailable(message) => message
      case SymbolIndexState.QueryResult.Available(None)      => CodeTools.notFound(symbol, docsTools)
      case SymbolIndexState.QueryResult.Available(Some(Nil)) =>
        s"no usages of ${symbol.trim} in this build's main or test code. ${CodeTools.UsagesCover}"
      case SymbolIndexState.QueryResult.Available(Some(usages)) =>
        val files = usages.map(_.path).distinct.size
        val shown = usages.take(CodeTools.MaxUsages)
        val lines = shown.groupBy(_.path).toList.sortBy(_._1).flatMap { (path, inFile) =>
          val (shownPath, text) = sourceLines(path)
          inFile.map { u =>
            val at = s"$shownPath:${u.line}:${u.column}"
            text.lift(u.line - 1).fold(at)(line => s"$at: ${line.trim}")
          }
        }
        val more = Option.when(usages.size > shown.size)(s"(${usages.size - shown.size} more not shown)")
        (s"${usages.size} usage${if usages.size == 1 then "" else "s"} of ${symbol.trim} in $files file${if files == 1 then "" else "s"}:" ::
          lines ++ more.toList).mkString("\n")
    withNote(body, note)

  /**
   * The source of a symbol's definitions (a class with its companion, a type, or a
   * member with all its overloads), each with its doc comment and annotations, from the
   * positions in the build's TASTy. A dependency's (whose sources aren't here) is named
   * with its lines, for the javadocs.dev tools.
   */
  def symbolSource(symbol: String): String =
    val note = refreshSymbols()
    val body = SymbolIndexState.definitionsResult(symbol.trim) match
      case SymbolIndexState.QueryResult.Unavailable(message) => message
      case SymbolIndexState.QueryResult.Available(None)      => CodeTools.notFound(symbol, docsTools)
      case SymbolIndexState.QueryResult.Available(Some(Nil)) =>
        s"no source positions for ${symbol.trim} (a Java symbol, or TASTy without positions). ${CodeTools.docsHint(docsTools)}".trim
      case SymbolIndexState.QueryResult.Available(Some(definitions)) =>
        definitions.map { d =>
          val (shown, lines) = sourceLines(d.path)
          if lines.isEmpty then
            s"${shown}:${d.startLine}-${d.endLine}: not in this build (a dependency, as it was compiled).${CodeTools.docsHint(docsTools)}" +
              (if docsTools then " Pass these lines as `startLine`/`endLine`." else "")
          else
            val start = CodeTools.withPreamble(lines, d.startLine)
            val end   = math.min(d.endLine, lines.size)
            val shownEnd = math.min(end, start + CodeTools.MaxSourceLines - 1)
            val more =
              if shownEnd < end then s"\n… (${end - shownEnd} more lines, to line $end: read them from the file)" else ""
            s"$shown:$start-$end\n" + lines.slice(start - 1, shownEnd).mkString("\n") + more
        }.mkString("\n\n")
    withNote(body, note)

  /** A source path as compiled (relative to the build root, or absolute): as shown, and its lines (none if unreadable). */
  private def sourceLines(path: String): (String, Vector[String]) =
    try
      val p = root.resolve(path).toAbsolutePath.normalize
      val shown = if p.startsWith(root) then root.relativize(p).toString else path
      (shown, if Files.isRegularFile(p) then Files.readAllLines(p, StandardCharsets.UTF_8).asScala.toVector else Vector.empty)
    catch case NonFatal(_) => (path, Vector.empty)

  def location(symbol: String): String =
    val note = refreshSymbols()
    val body = SymbolIndexState.locationResult(symbol.trim) match
      case SymbolIndexState.QueryResult.Unavailable(message) => message
      case SymbolIndexState.QueryResult.Available(result)    =>
        result.map(relativeLocation).getOrElse(
          s"no source location for $symbol (not found, or its TASTy has no positions). ${CodeTools.Naming}${CodeTools.docsHint(docsTools)}"
        )
    withNote(body, note)

  /** `path:line` with the path relative to the build root when it is inside it. */
  private def relativeLocation(location: String): String =
    val separator = location.lastIndexOf(':')
    if separator <= 0 then location
    else
      val (file, line) = location.splitAt(separator)
      try
        val p = Path.of(file).toAbsolutePath.normalize
        if p.startsWith(root) then root.relativize(p).toString + line else location
      catch case NonFatal(_) => location

  private def withNote(body: String, note: Option[String]): String = note.fold(body)(n => s"$body\n(note: $n)")

object CodeTools:

  /** How the symbol tools want a name, for the answer to one they couldn't find. */
  val Naming: String =
    "Name a class, trait or object by its fully-qualified name (`com.example.Service`; `Service$` for just its " +
      "companion), a type, object or member inside an object through it (`com.example.Api.Version`), and a " +
      "package (with its top-level definitions) as `com.example`."

  /** Where a dependency's sources are, when the javadocs.dev tools are proxied. */
  def docsHint(docsTools: Boolean): String =
    if docsTools then
      " For a dependency's sources: `symbol_to_artifact` finds the artifact of a class, then `list_source_files` " +
        "and `get_source_file` read them."
    else ""

  /** At most this many lines of one definition are returned. */
  val MaxSourceLines = 400

  /**
   * The first line of a definition starting at `start` (1-based), moved up over the
   * doc comment and annotations right above it.
   */
  def withPreamble(lines: Vector[String], start: Int): Int =
    @scala.annotation.tailrec
    def up(line: Int): Int =
      val above = line - 1
      if above < 1 then line
      else
        val text = lines(above - 1).trim
        if text.startsWith("@") then up(above)
        else if text.endsWith("*/") then
          (above to 1 by -1).find(i => lines(i - 1).contains("/*")) match
            case Some(opening) => up(opening)
            case None          => line
        else line
    up(start)

  /** At most this many usages are listed (all are counted). */
  val MaxUsages = 500

  /** What `get-usages` can't see, for an answer with none. */
  val UsagesCover: String =
    "Usages are read from the compiled TASTy of the root build's main and test sources, which doesn't " +
      "record calls to `inline` methods; a file's top-level imports aren't read."

  def notFound(symbol: String, docsTools: Boolean = false): String =
    s"symbol not found: $symbol. $Naming `glob-search` finds names.${docsHint(docsTools)}"

  /** No `glob-search` hits: say what it searches, and what reaches the rest. */
  def noMatches(query: String, inPackage: Option[String], docsTools: Boolean = false): String =
    s"no symbols matching '$query'${inPackage.fold("")(p => s" in `$p`")}. `glob-search` searches this build's own " +
      "symbols, and a dependency's package only when given as `inPackage` and the build has none in it. `inspect` " +
      s"reads any class, object or package on the classpath by name.${docsHint(docsTools)}"
