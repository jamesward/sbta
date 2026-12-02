package com.jamesward.sbta

import java.nio.file.Files

import zio.*
import zio.test.*

object BuildsSpec extends ZIOSpecDefault:

  def spec = suite("Builds")(
    test("`build` names this build, another sbt build (by relative or absolute path, once), or nothing it can drive") {
      ZIO.attempt {
        val parent = Files.createTempDirectory("sbta-builds")
        val here   = Files.createDirectories(parent.resolve("app"))
        val other  = Files.createDirectories(parent.resolve("lib").resolve("project"))
        Files.writeString(other.resolve("build.properties"), "sbt.version=1.12.15\n")
        Files.createDirectories(parent.resolve("notes"))
        val jobs   = Jobs(_ => ())
        val main   = SbtTools(SbtServer(here, StartMode.Never, _ => ()), _ => (), jobs)
        val builds = Builds(here, main, jobs, _ => ())
        val lib    = builds.tools(Some("../lib"))
        assertTrue(
          builds.tools(None).toOption.exists(_ eq main),
          builds.tools(Some(" ")).toOption.exists(_ eq main),
          builds.tools(Some(".")).toOption.exists(_ eq main),
          builds.tools(Some(here.toString)).toOption.exists(_ eq main),
          lib.toOption.exists(_ ne main),
          builds.tools(Some(parent.resolve("lib").toString)).toOption.exists(t => lib.toOption.exists(_ eq t)),
          builds.tools(Some("../notes")).left.toOption.exists(_.contains("is not an sbt build")),
          builds.tools(Some("../missing")).left.toOption.exists(_.contains("no directory")),
          builds.run("compile", Map("build" -> List("../missing"))).startsWith("compile: `build`: no directory"),
        )
      }
    },
  )
