package com.jamesward.sbta

import java.nio.charset.StandardCharsets
import java.nio.file.{ Files, Path }
import java.time.LocalDateTime
import java.time.format.DateTimeFormatter
import java.util.regex.{ Pattern, PatternSyntaxException }
import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

/**
 * What a tool result shows of a command's console output. The whole output goes to a
 * file (`project/target/sbta/logs/`), which the result names, and the result carries
 * only the lines that matter: the lines matching the caller's filter; otherwise a short
 * output whole (a `show`'s value, say), and of a longer one its warnings and errors and
 * its last lines, where sbt and test frameworks summarize. Tests' own logging, the bulk
 * of a test run's output, stays in the file, and so do the notices every forked JVM
 * prints as it starts (which sbt logs as `[error]`, as they're on stderr).
 */
object LogView:

  /** At most this many characters of selected lines are returned (the last ones). */
  val MaxChars = 20_000

  /** An output up to this many lines (and [[ShortChars]]) is shown whole. */
  val ShortLines = 60
  val ShortChars = 6_000

  /** Lines from the end of a longer output, where sbt and test frameworks summarize. */
  val Tail = 30

  /**
   * Log files (one per command) are kept for [[KeptFor]], so a `logFile` a result names
   * stays readable; past that only the newest [[Kept]], and never more than [[MaxKept]].
   */
  val Kept    = 30
  val KeptFor = java.time.Duration.ofDays(1)
  val MaxKept = 1000

  /**
   * @param text      the selected lines
   * @param truncated whether `text` is only part of the selection (cut to [[MaxChars]])
   * @param lines     the number of lines in the whole output
   * @param file      where the whole output is, relative to the build root when inside it
   */
  final case class View(text: String, truncated: Boolean, lines: Int, file: Option[String])

  /** A compiled `logFilter`, or why it doesn't compile. */
  def filter(expression: Option[String]): Either[String, Option[Pattern]] =
    expression.map(_.trim).filter(_.nonEmpty) match
      case None => Right(None)
      case Some(e) =>
        try Right(Some(Pattern.compile(e)))
        catch case err: PatternSyntaxException => Left(s"`logFilter` is not a valid regular expression: ${err.getDescription}")

  /** Warnings and errors, and scripted's result for each test (`+ group/test`, `x group/test`). */
  private val Notable = """^\[(warn|error)\]|^\[info\] (?:\[[^\]]*\] )?\+ \S+/\S+\s*$""".r

  /**
   * What a JVM prints as it starts, on stderr: the options it picked up from the
   * environment, and the JDK's warnings about `sun.misc.Unsafe` and native access. A
   * forked JVM (tests, `run`, scripted's sbt) prints them each time, under sbt's prefixes.
   */
  private val JvmNotice =
    ("""^(?:\[[^\]]*\] )*(?:NOTE: )?(?:Picked up (?:JAVA_TOOL_OPTIONS|_JAVA_OPTIONS|JDK_JAVA_OPTIONS):|WARNING: (?:""" +
      """A terminally deprecated method in sun\.misc\.Unsafe|sun\.misc\.Unsafe::|Please consider reporting this to the maintainers|""" +
      """A restricted method in |[\w.$]+::\w+ has been called by|Use --enable-native-access|Restricted methods will be blocked))""").r

  private[sbta] def isJvmNotice(line: String): Boolean = JvmNotice.findPrefixOf(line).isDefined

  /** The lines a result shows (see [[LogView]]), with a first line saying how many JVM notices were left out. */
  def select(output: String, filter: Option[Pattern]): (String, Boolean) =
    val (notices, lines) = output.linesIterator.toVector.partition(isJvmNotice)
    val chosen = filter match
      case Some(p) => lines.filter(l => p.matcher(l).find())
      case None if lines.size <= ShortLines && lines.map(_.length + 1).sum <= ShortChars => lines
      case None =>
        val notable = lines.zipWithIndex.filter((l, _) => Notable.findFirstIn(l).isDefined).map(_._2)
        (notable ++ lines.indices.takeRight(Tail)).distinct.sorted.map(lines)
    val left = Option.when(notices.nonEmpty)(
      s"(${notices.size} JVM startup notice line${if notices.size == 1 then "" else "s"} left out: `Picked up …` and " +
        "`WARNING:`s about sun.misc.Unsafe and native access; the log file has them)"
    )
    val (text, cut) = Text.lastChars(chosen.mkString("\n"), MaxChars)
    (left.fold(text)(l => if text.isEmpty then l else s"$l\n$text"), cut)

  /**
   * Save `output` under `runtimeDir/logs` for `command`, and select from it. When `output`
   * is only the last part of a long command's output, `whole` is the file with all of it
   * (raw console bytes, ANSI codes included), and the log file is that, then `after`
   * (what followed the command, such as a program's output), while the selection still
   * comes from `output`.
   */
  def of(runtimeDir: Path, root: Path, command: String, output: String, filter: Option[Pattern], whole: Option[Path] = None, after: String = ""): View =
    val (text, cut) = select(output, filter)
    whole.flatMap(w => saveWhole(runtimeDir, root, command, w, after)) match
      case Some((file, lines)) => View(text, cut, lines, Some(file))
      case None                => View(text, cut, output.linesIterator.size, save(runtimeDir, root, command, output))

  private val Stamp = DateTimeFormatter.ofPattern("yyyyMMdd-HHmmss-SSS")

  /** Tells apart two logs of one command started in the same millisecond. */
  private val sequence = java.util.concurrent.atomic.AtomicLong()

  private def logFile(runtimeDir: Path, command: String): Path =
    val dir  = runtimeDir.resolve("logs")
    Files.createDirectories(dir)
    val name = command.trim.replaceAll("[^A-Za-z0-9]+", "-").stripPrefix("-").stripSuffix("-").take(60)
    dir.resolve(f"${LocalDateTime.now.format(Stamp)}-${sequence.incrementAndGet() % 1000}%03d-${if name.isEmpty then "command" else name}.log")

  private def named(root: Path, file: Path): String =
    prune(file.getParent)
    val absolute = file.toAbsolutePath.normalize
    if absolute.startsWith(root) then root.relativize(absolute).toString else absolute.toString

  private def save(runtimeDir: Path, root: Path, command: String, output: String): Option[String] =
    try
      val file = logFile(runtimeDir, command)
      Files.writeString(file, output, StandardCharsets.UTF_8)
      Some(named(root, file))
    catch case NonFatal(_) => None

  /** The log file from `whole` (ANSI codes stripped, line by line) and `after`, and its line count. */
  private def saveWhole(runtimeDir: Path, root: Path, command: String, whole: Path, after: String): Option[(String, Int)] =
    try
      val file  = logFile(runtimeDir, command)
      var lines = 0
      Using.resources(Files.newBufferedReader(whole, StandardCharsets.UTF_8), Files.newBufferedWriter(file, StandardCharsets.UTF_8)) { (in, out) =>
        Iterator.continually(in.readLine()).takeWhile(_ != null).foreach { line =>
          if lines > 0 then out.write('\n')
          out.write(Text.stripAnsi(line))
          lines += 1
        }
        if after.nonEmpty then
          if lines > 0 then out.write('\n')
          out.write(after)
          lines += after.linesIterator.size
      }
      Some((named(root, file), lines))
    catch case NonFatal(_) => None

  private def prune(dir: Path): Unit =
    try
      val logs   = Using.resource(Files.list(dir))(_.iterator.asScala.filter(_.getFileName.toString.endsWith(".log")).toList)
      val oldest = System.currentTimeMillis() - KeptFor.toMillis
      def old(p: Path) = try Files.getLastModifiedTime(p).toMillis < oldest catch case NonFatal(_) => true
      val sorted = logs.sortBy(_.getFileName.toString)
      // Past the newest `Kept`: the old ones, and any beyond `MaxKept`.
      val beyond = sorted.dropRight(Kept)
      (beyond.dropRight(MaxKept - Kept) ++ beyond.takeRight(MaxKept - Kept).filter(old)).foreach(Files.deleteIfExists)
    catch case NonFatal(_) => ()
