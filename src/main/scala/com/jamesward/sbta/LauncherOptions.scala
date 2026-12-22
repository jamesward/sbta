package com.jamesward.sbta

import scala.annotation.tailrec

/**
 * The launcher options an `sbt-task` command line may start with, as it does when copied
 * from `./sbta -Dnative=false "Test / compile; testFull"`. sbt's shell takes none of
 * them (`Not a valid command: -`), and the running sbt can't take most of them: a JVM
 * option applies when sbt starts. System properties are what `environment` sets, so
 * `-Dkey=value` (and `-Dkey`, which the JVM sets to the empty string) become its
 * `systemProperties`. Any other launcher option is refused, naming `environment`.
 */
object LauncherOptions:

  /** A command line's leading `-D` system properties, in order, and the sbt command after them. */
  final case class Parsed(systemProperties: List[(String, String)], command: String) derives CanEqual

  /**
   * sbt's own commands that start with `-` (its `early` command): a log level, `-warn`
   * or `--warn`, and `--addPluginSbtFile=<file>`. They end the launcher options.
   */
  private def isSbtCommand(word: String): Boolean =
    val name = word.stripPrefix("-").stripPrefix("-")
    Set("debug", "info", "warn", "error").contains(name) || name.startsWith("addPluginSbtFile")

  /**
   * The command line's leading `-D` options and the command after them. A line that
   * doesn't start with `-` is the command, unchanged. Words are split as a shell does
   * (`-Dk="a b"` is one), and a command quoted as one word (`"clean; compile"`) is unquoted.
   */
  def parse(commandLine: String): Either[String, Parsed] =
    if !commandLine.trim.startsWith("-") then Right(Parsed(Nil, commandLine))
    else
      @tailrec def options(from: Int, properties: Vector[(String, String)]): Either[String, Parsed] =
        val start = skipSpace(commandLine, from)
        if start >= commandLine.length then
          Left("no sbt command after the system properties; give one (e.g. `reload`), or only `environment.systemProperties`")
        else
          word(commandLine, start) match
            case Left(error) => Left(error)
            case Right((w, end)) =>
              if w.startsWith("-D") then
                property(w.drop(2)) match
                  case Some(p) => options(end, properties :+ p)
                  case None    => Left(s"`$w` names no system property: give `-Dkey=value` or `-Dkey`")
              else if w.startsWith("-") && !isSbtCommand(w) then Left(unsupported(w))
              else command(commandLine.substring(start)).map(Parsed(properties.toList, _))
      options(0, Vector.empty)

  private def unsupported(option: String): String =
    s"`$option` is an sbt launcher option, not an sbt command, and sbt-task runs commands in the running sbt. " +
      "System properties work as `-Dkey=value` before the command or in `environment.systemProperties`, environment " +
      "variables in `environment.env`; JVM options (`-J…`, `--mem`, `.jvmopts`) apply when sbt starts: put them in " +
      "`.jvmopts` or `.sbtopts` and restart sbt (`shutdown`)."

  private def property(spec: String): Option[(String, String)] =
    spec.split("=", 2) match
      case Array(key, value) if key.nonEmpty => Some(key -> value)
      case Array(key) if key.nonEmpty        => Some(key -> "")
      case _                                 => None

  /** The rest of the line: as is, or unquoted when it's one quoted word. */
  private def command(rest: String): Either[String, String] =
    val trimmed = rest.trim
    if !trimmed.startsWith("\"") && !trimmed.startsWith("'") then Right(trimmed)
    else
      word(trimmed, 0).map { (w, end) =>
        if skipSpace(trimmed, end) >= trimmed.length then w else trimmed
      }

  @tailrec private def skipSpace(s: String, i: Int): Int =
    if i < s.length && s(i).isWhitespace then skipSpace(s, i + 1) else i

  /** The shell word starting at `start` (quotes removed) and the index after it. */
  private def word(s: String, start: Int): Either[String, (String, Int)] =
    @tailrec def loop(i: Int, quote: Option[Char], acc: String): Either[String, (String, Int)] =
      if i >= s.length then quote.fold(Right(acc -> i))(q => Left(s"unclosed $q in `${s.substring(start)}`"))
      else
        val c = s(i)
        quote match
          case Some(q) => if c == q then loop(i + 1, None, acc) else loop(i + 1, quote, acc + c)
          case None =>
            if c == '"' || c == '\'' then loop(i + 1, Some(c), acc)
            else if c.isWhitespace then Right(acc -> i)
            else loop(i + 1, None, acc + c)
    loop(start, None, "")

  /**
   * The call's `environment` (as [[BuildTools.environmentArgs]] gives it) with the
   * command line's system properties added, and a note on what was done. A property
   * `environment.systemProperties` also sets keeps its value from there.
   */
  def withProperties(environment: Map[String, List[String]], parsed: Parsed): (Map[String, List[String]], Option[String]) =
    if parsed.systemProperties.isEmpty then (environment, None)
    else
      val explicit           = SbtTools.environment(environment)._1
      val (kept, overridden) = parsed.systemProperties.toMap.toList.sortBy(_._1).partition((k, _) => !explicit.contains(k))
      val entries            = kept.map((k, v) => s"$k=$v") ++ environment.getOrElse("systemProperties", Nil)
      val options            = parsed.systemProperties.map((k, v) => if v.isEmpty then s"-D$k" else s"-D$k=$v").mkString(" ")
      val overrides =
        if overridden.isEmpty then ""
        else s"; `environment.systemProperties` set ${overridden.map(_._1).mkString(", ")} instead (it wins over the command)"
      (
        environment.updated("systemProperties", entries),
        Some(s"took $options from the command as `environment.systemProperties`$overrides, and ran `${parsed.command}`"),
      )
