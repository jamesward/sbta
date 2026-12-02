package com.jamesward.sbta

import java.nio.file.{ Files, Path }
import java.util.concurrent.ConcurrentHashMap
import scala.util.control.NonFatal

/**
 * The sbt builds the tools can drive: this one (the MCP server's), and any other an
 * agent names by directory (`build`), such as a library it changes alongside this
 * build. Each other build gets its own [[SbtServer]] (sbt's server for that build,
 * started on first use and left running, as this build's is) and [[SbtTools]].
 */
final class Builds(base: Path, val main: SbtTools, jobs: Jobs, log: String => Unit):

  private val root   = canonical(base)
  private val others = ConcurrentHashMap[Path, SbtTools]()

  /** The tools for `build` (a directory, absolute or relative to this build's root), or why there are none. */
  def tools(build: Option[String]): Either[String, SbtTools] =
    build.map(_.trim).filter(_.nonEmpty) match
      case None => Right(main)
      case Some(dir) =>
        val path = canonical(root.resolve(dir))
        if path == root then Right(main)
        else if !Files.isDirectory(path) then Left(s"`build`: no directory $path")
        else if !Builds.isSbtBuild(path) then Left(s"`build`: $path is not an sbt build (no build.sbt or project/build.properties)")
        else
          Right(others.computeIfAbsent(path, p => {
            log(s"driving another build: $p")
            SbtTools(SbtServer(p, StartMode.Lazy, line => log(s"[${p.getFileName}] $line")), log, jobs)
          }))

  /** `run` (see [[BuildTools.Run]]) in the build its `build` argument names. */
  def run(tool: String, args: Map[String, List[String]]): String =
    tools(args.get("build").flatMap(_.headOption)).fold(error => s"$tool: $error", _.run(tool, args - "build"))

  private def canonical(p: Path): Path =
    try p.toRealPath() catch case NonFatal(_) => p.toAbsolutePath.normalize

object Builds:
  def isSbtBuild(dir: Path): Boolean =
    Files.isRegularFile(dir.resolve("build.sbt")) || Files.isRegularFile(dir.resolve("project").resolve("build.properties"))
