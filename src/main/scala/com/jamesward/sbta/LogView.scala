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
 * of a test run's output, stays in the file.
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

  private val Notable = """^\[(warn|error)\]""".r

  /** The lines a result shows (see [[LogView]]). */
  def select(output: String, filter: Option[Pattern]): (String, Boolean) =
    val lines = output.linesIterator.toVector
    val chosen = filter match
      case Some(p) => lines.filter(l => p.matcher(l).find())
      case None if lines.size <= ShortLines && output.length <= ShortChars => lines
      case None =>
        val notable = lines.zipWithIndex.filter((l, _) => Notable.findPrefixOf(l).isDefined).map(_._2)
        (notable ++ lines.indices.takeRight(Tail)).distinct.sorted.map(lines)
    Text.lastChars(chosen.mkString("\n"), MaxChars)

  /** Save `output` under `runtimeDir/logs` for `command`, and select from it. */
  def of(runtimeDir: Path, root: Path, command: String, output: String, filter: Option[Pattern]): View =
    val (text, cut) = select(output, filter)
    View(text, cut, output.linesIterator.size, save(runtimeDir, root, command, output))

  private val Stamp = DateTimeFormatter.ofPattern("yyyyMMdd-HHmmss-SSS")

  /** Tells apart two logs of one command started in the same millisecond. */
  private val sequence = java.util.concurrent.atomic.AtomicLong()

  private def save(runtimeDir: Path, root: Path, command: String, output: String): Option[String] =
    try
      val dir  = runtimeDir.resolve("logs")
      Files.createDirectories(dir)
      val name = command.trim.replaceAll("[^A-Za-z0-9]+", "-").stripPrefix("-").stripSuffix("-").take(60)
      val file = dir.resolve(f"${LocalDateTime.now.format(Stamp)}-${sequence.incrementAndGet() % 1000}%03d-${if name.isEmpty then "command" else name}.log")
      Files.writeString(file, output, StandardCharsets.UTF_8)
      prune(dir)
      val absolute = file.toAbsolutePath.normalize
      Some(if absolute.startsWith(root) then root.relativize(absolute).toString else absolute.toString)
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
