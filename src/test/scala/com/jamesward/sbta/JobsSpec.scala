package com.jamesward.sbta

import java.nio.file.{ Files, Path, Paths }
import java.util.regex.Pattern

import zio.*
import zio.test.*

object JobsSpec extends ZIOSpecDefault:

  private def codePath(clazz: Class[?]): String =
    Paths.get(clazz.getProtectionDomain.getCodeSource.getLocation.toURI).toString

  def spec = suite("Jobs")(
    test("a background program runs until its output says it's ready, is listed, and stops") {
      ZIO.attemptBlocking {
        val dir  = Files.createTempDirectory("sbta-jobs")
        val jobs = Jobs(_ => ())
        val launch = Jobs.Launch(
          build = dir,
          project = "app",
          mainClass = "isolatedfixture.Waiting",
          java = Path.of(java.lang.System.getProperty("java.home"), "bin", "java").toString,
          javaOptions = List("-Xmx64m"),
          classpath = List(codePath(classOf[isolatedfixture.Probe]), codePath(classOf[scala.Option[?]])),
          args = List("on", "port 8080"),
          env = Map("MODE" -> "dev"),
          workingDirectory = dir,
          logDir = dir.resolve("jobs"),
        )
        val (job, ready) = jobs.start(launch, Some(Pattern.compile("listening")), 60_000)
        val listed  = jobs.all.map(_.id)
        val running = job.process.isAlive
        val shown   = Jobs.describe(job, dir)
        jobs.stop(job)
        (job, ready, listed, running, shown, jobs.all)
      }.map { case (job, ready, listed, running, shown, after) =>
        assertTrue(
          ready,
          running,
          listed == List(job.id),
          job.output.contains("starting on port 8080"),
          job.output.contains("listening (MODE=dev)"),
          // Not a line count: the JVM adds `Picked up JAVA_TOOL_OPTIONS: …` lines when those are set.
          shown.startsWith(s"output (jobs/${job.id}-Waiting.log, "),
          shown.endsWith("listening (MODE=dev)"),
          !job.process.isAlive,
          after.isEmpty,
        )
      }
    },
    test("without `ready`, a program that exits is reported with its exit code") {
      ZIO.attemptBlocking {
        val dir  = Files.createTempDirectory("sbta-jobs")
        val jobs = Jobs(_ => ())
        val launch = Jobs.Launch(dir, "app", "NoSuchMain", Path.of(java.lang.System.getProperty("java.home"), "bin", "java").toString,
          Nil, List(dir.toString), Nil, Map.empty, dir, dir.resolve("jobs"))
        jobs.start(launch, None, 30_000)._1
      }.map(job => assertTrue(job.exitCode.contains(1), job.output.contains("NoSuchMain")))
    },
  )
