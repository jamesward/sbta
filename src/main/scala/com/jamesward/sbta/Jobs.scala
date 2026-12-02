package com.jamesward.sbta

import java.io.File
import java.nio.charset.StandardCharsets
import java.nio.file.{ Files, Path }
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.AtomicInteger
import java.util.regex.Pattern
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

/**
 * Programs `run` started in the background (servers, mostly), in this MCP server's
 * process: each a JVM sbta starts with what sbt would run it with, its output in a file.
 * They're stopped with `stop-job`, and all of them when the MCP server exits, so none is
 * left holding a port.
 */
final class Jobs(log: String => Unit):
  import Jobs.Launch

  final case class Job(id: String, launch: Launch, process: Process, logFile: Path, startedAt: Long):
    def output: String =
      try String(Files.readAllBytes(logFile), StandardCharsets.UTF_8) catch case NonFatal(_) => ""
    def exitCode: Option[Int] = if process.isAlive then None else Some(process.exitValue())

  private val jobs = ConcurrentHashMap[String, Job]()
  private val ids  = AtomicInteger()

  Runtime.getRuntime.addShutdownHook(Thread(() => jobs.values.asScala.foreach(kill)))

  /**
   * Start `launch`, and wait until its output matches `ready`, it exits, or `waitMillis`
   * pass, whichever is first. Returns the job and whether `ready` matched.
   */
  def start(launch: Launch, ready: Option[Pattern], waitMillis: Long): (Job, Boolean) =
    val id = s"job-${ids.incrementAndGet()}"
    Files.createDirectories(launch.logDir)
    val logFile = launch.logDir.resolve(s"$id-${launch.mainClass.split('.').last}.log")
    val argsFile = launch.logDir.resolve(s"$id.classpath")
    // A long classpath can pass the command line's limit: java reads it from a file (`@file`).
    Files.writeString(argsFile, "-cp \"" + launch.classpath.mkString(File.pathSeparator).replace("\\", "\\\\") + "\"\n", StandardCharsets.UTF_8)
    val command = List(launch.java) ++ launch.javaOptions ++ List(s"@$argsFile", launch.mainClass) ++ launch.args
    val builder = ProcessBuilder(command*)
      .directory(launch.workingDirectory.toFile)
      .redirectErrorStream(true)
      .redirectOutput(logFile.toFile)
      .redirectInput(ProcessBuilder.Redirect.from(File(if SbtServer.windows then "NUL" else "/dev/null")))
    launch.env.foreach((k, v) => builder.environment().put(k, v))
    val job = Job(id, launch, builder.start(), logFile, System.currentTimeMillis())
    jobs.put(id, job)
    log(s"started $id: ${launch.mainClass} (pid ${job.process.pid}, output: $logFile)")
    val deadline = System.nanoTime() + waitMillis * 1_000_000L
    def matched  = ready.exists(_.matcher(job.output).find())
    while job.process.isAlive && !matched && System.nanoTime() < deadline do Thread.sleep(200)
    (job, matched)

  def all: List[Job] = jobs.values.asScala.toList.sortBy(_.startedAt)

  def get(id: String): Option[Job] = Option(jobs.get(id.trim))

  /** Stop a job (and the processes it started); it's forgotten. */
  def stop(job: Job): Unit =
    kill(job)
    jobs.remove(job.id)
    log(s"stopped ${job.id} (${job.launch.mainClass})")

  private def kill(job: Job): Unit =
    try
      job.process.descendants().forEach(p => { p.destroy(); () })
      job.process.destroy()
      if !job.process.waitFor(5, java.util.concurrent.TimeUnit.SECONDS) then
        job.process.descendants().forEach(p => { p.destroyForcibly(); () })
        job.process.destroyForcibly()
    catch case NonFatal(_) => ()

object Jobs:

  /** How to start a program, as sbt would run it. */
  final case class Launch(
      build: Path,
      project: String,
      mainClass: String,
      java: String,
      javaOptions: List[String],
      classpath: List[String],
      args: List[String],
      env: Map[String, String],
      workingDirectory: Path,
      logDir: Path,
  )

  /** The job's output file (relative to the build root when inside it) and its last lines. */
  def describe(job: Jobs#Job, root: Path, lines: Int = 20): String =
    val absolute = job.logFile.toAbsolutePath.normalize
    val file     = if absolute.startsWith(root) then root.relativize(absolute).toString else absolute.toString
    val output   = job.output.linesIterator.toVector
    s"output ($file, ${output.size} lines${if output.size > lines then s"; the last $lines" else ""}):\n" +
      (if output.isEmpty then "(none yet)" else output.takeRight(lines).mkString("\n"))
