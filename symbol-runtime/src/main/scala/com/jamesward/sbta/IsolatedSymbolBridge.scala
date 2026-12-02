package com.jamesward.sbta

import java.net.URI
import java.nio.file.{ FileSystems, Path }

import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

import tastyquery.Classpaths.ClasspathEntry
import tastyquery.Contexts.Context

/**
 * Entry point loaded reflectively inside [[IsolatedSymbolIndex]]'s classloader.
 *
 * Do not expose Scala collections, `Option`, TASTy Query types, or project types
 * from these methods. The caller lives in sbt's Scala runtime, while this object
 * lives in the target project's Scala runtime; only bootstrap/JDK classes have
 * identity across that boundary.
 */
object IsolatedSymbolBridge:

  /**
   * @param searchEntries the build's own entries `globSearch` searches
   * @param usageEntries  the build's own entries `usages` reads (its test code too)
   */
  private final case class BridgeContext(
      context: Context,
      searchEntries: List[ClasspathEntry],
      usageEntries: List[ClasspathEntry],
  )

  def create(
      entries: java.util.List[Path],
      searchEntries: java.util.List[Path],
      usageEntries: java.util.List[Path],
  ): Object =
    val paths     = entries.asScala.toList
    val classpath = LazyClasspath.read(paths ++ jrtBase)
    val byPath    = paths.zip(classpath).toMap
    BridgeContext(
      Context.initialize(classpath),
      searchEntries.asScala.toList.flatMap(byPath.get),
      usageEntries.asScala.toList.flatMap(byPath.get),
    )

  /**
   * Each result is encoded as `kind\u0000fully.qualified.Name`. `kinds` are
   * [[SymbolIndex.Kinds]]; empty for every kind but packages.
   */
  def globSearch(
      context: Object,
      query: String,
      inPackage: String,
      limit: Int,
      kinds: java.util.List[String],
  ): java.util.List[String] =
    val bridgeContext = context.asInstanceOf[BridgeContext]
    given Context = bridgeContext.context
    SymbolIndex
      .globSearch(query, Option(inPackage), limit, bridgeContext.searchEntries, kinds.asScala.toSet)
      .map(hit => s"${hit.kind}\u0000${hit.fqn}")
      .asJava

  /** Returns null when the symbol cannot be found. */
  def inspect(context: Object, fqn: String): String =
    given Context = context.asInstanceOf[BridgeContext].context
    SymbolIndex.inspect(fqn).orNull

  /**
   * Each usage is encoded as `path\u0000line\u0000column`; null when the symbol
   * cannot be found.
   */
  def usages(context: Object, fqn: String): java.util.List[String] =
    val bridgeContext = context.asInstanceOf[BridgeContext]
    given Context = bridgeContext.context
    SymbolUsages.find(fqn, bridgeContext.usageEntries)
      .map(_.map(u => s"${u.path}\u0000${u.line}\u0000${u.column}").asJava)
      .orNull

  /**
   * Each definition is encoded as `path\u0000startLine\u0000endLine`; null when the
   * symbol cannot be found.
   */
  def definitions(context: Object, fqn: String): java.util.List[String] =
    given Context = context.asInstanceOf[BridgeContext].context
    SymbolSources.find(fqn)
      .map(_.map(d => s"${d.path}\u0000${d.startLine}\u0000${d.endLine}").asJava)
      .orNull

  /** Returns null when no source position is available. */
  def location(context: Object, fqn: String): String =
    given Context = context.asInstanceOf[BridgeContext].context
    SymbolIndex.location(fqn).orNull

  def runtimeScalaVersion(): String = scala.util.Properties.versionNumberString

  def readerVersion(): String =
    Option(classOf[Context].getPackage.getImplementationVersion).getOrElse("unknown")

  private def jrtBase: List[Path] =
    try List(FileSystems.getFileSystem(URI.create("jrt:/")).getPath("modules", "java.base"))
    catch { case NonFatal(_) => Nil }
end IsolatedSymbolBridge
