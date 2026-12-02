package com.jamesward.sbta

import scala.collection.mutable
import scala.util.control.NonFatal

import tastyquery.Classpaths.ClasspathEntry
import tastyquery.Contexts.Context
import tastyquery.Names.{ termName, typeName }
import tastyquery.SourcePosition
import tastyquery.Symbols.*
import tastyquery.Traversers.TreeTraverser
import tastyquery.Trees.*
import tastyquery.Types.{ TermRef, TypeRef }

/**
 * Where a symbol is referred to in the build's own code, read from the typed trees in
 * its TASTy: a term by name or selection (a call, a value, an object, a case class's
 * `Foo(…)` and its patterns), a type written in the source (not an inferred one), and
 * an `import` of it inside a class or object. A reference to a member that overrides
 * the symbol counts too.
 *
 * Not found: calls to an `inline` method (TASTy keeps only the expansion), a file's
 * top-level imports (TASTy Query keeps them outside the definitions' trees, and
 * exposes them only internally), and references in compiler-generated code
 * (positions marked synthetic).
 */
object SymbolUsages:

  /** A reference, at the point of its name: 1-based line and column. */
  final case class Usage(path: String, line: Int, column: Int)

  /**
   * The usages of `fqn`, in the order of their files and positions, or None when no
   * such symbol exists. `fqn` names symbols as `inspect` does: a class, trait or object
   * with its companion (`Foo$` for the companion alone), a type, or a member (all its
   * overloads) of a class, object or package.
   */
  def find(fqn: String, entries: List[ClasspathEntry])(using ctx: Context): Option[List[Usage]] =
    val targets = resolve(fqn.trim)
    Option.when(targets.nonEmpty) {
      val matcher = Matcher(targets.toSet)
      val found   = mutable.LinkedHashSet.empty[Usage]
      entries.iterator
        .flatMap(entry => SymbolIndex.attempt(ctx.findSymbolsByClasspathEntry(entry)).getOrElse(Nil))
        .foreach {
          case cls: ClassSymbol =>
            if Thread.currentThread.isInterrupted then throw InterruptedException()
            SymbolIndex.attempt(cls.tree).flatten.foreach { tree =>
              Finder(matcher, tree.pos.sourceFile.path, found += _).traverse(tree)
            }
          case _ => ()
        }
      found.toList.sortBy(u => (u.path, u.line, u.column))
    }

  /** The symbols `fqn` names. */
  private[sbta] def resolve(fqn: String)(using ctx: Context): List[Symbol] =
    val name   = fqn.stripSuffix("$")
    val module = SymbolIndex.attempt(ctx.findStaticModuleClass(name))
      .orElse(SymbolIndex.attempt(ctx.findTopLevelModuleClass(name)))
    val objectSymbols = module.toList.flatMap(m => m :: SymbolIndex.attempt(m.moduleValue).flatten.toList)
    if fqn.endsWith("$") then objectSymbols
    else
      val cls  = SymbolIndex.attempt(ctx.findTopLevelClass(name)).orElse(SymbolIndex.attempt(ctx.findStaticClass(name)))
      val tpe  = SymbolIndex.attempt(ctx.findStaticType(name)).collect { case t: TypeMemberSymbol => t }
      val types = (cls.toList ++ tpe.toList).distinct
      if types.nonEmpty || objectSymbols.nonEmpty then types ++ objectSymbols
      else members(name)

  /** `owner.member`: the member's overloads (or a type member) in a class, an object or a package. */
  private def members(name: String)(using ctx: Context): List[Symbol] =
    name.lastIndexOf('.') match
      case dot if dot <= 0 || dot == name.length - 1 => Nil
      case dot =>
        val (ownerName, member) = (name.take(dot), name.drop(dot + 1))
        val companionOnly = ownerName.endsWith("$")
        val plain         = ownerName.stripSuffix("$")
        val classes = Option.unless(companionOnly)(SymbolIndex.findClass(plain).filterNot(_.isModuleClass)).flatten
        val modules = SymbolIndex.attempt(ctx.findStaticModuleClass(plain))
          .orElse(SymbolIndex.attempt(ctx.findTopLevelModuleClass(plain)))
        // Top-level definitions are members of each file's `<File>$package` object.
        val packageObjects = SymbolIndex.attempt(ctx.findPackage(plain)).toList
          .flatMap(p => SymbolIndex.attempt(p.declarations).getOrElse(Nil))
          .collect { case c: ClassSymbol if c.isModuleClass && (c.name.toString.endsWith("$package$") || c.name.toString == "package$") => c }
        (classes.toList ++ modules.toList ++ packageObjects).distinct.flatMap { owner =>
          SymbolIndex.attempt(owner.getAllOverloadedDecls(termName(member))).getOrElse(Nil) ++
            SymbolIndex.attempt(owner.getDecl(typeName(member))).flatten.toList
        }

  /** Whether a referenced symbol is a target, or a member overriding one. */
  private final class Matcher(targets: Set[Symbol])(using Context):
    private val overriding = mutable.Map.empty[TermSymbol, Boolean]
    private val hasTerms   = targets.exists { case _: TermSymbol => true; case _ => false }

    def apply(sym: Symbol): Boolean =
      targets.contains(sym) || (sym match
        case t: TermSymbol if hasTerms =>
          overriding.getOrElseUpdate(t, SymbolIndex.attempt(t.allOverriddenSymbols.exists(targets.contains)).contains(true))
        case _ => false
      )

    /** An `import owner.name` (or a rename of it) of a target. */
    def imported(owner: Symbol, name: String): Boolean =
      targets.exists { t =>
        val sameOwner = t.owner == owner || (owner match
          case v: TermSymbol => SymbolIndex.attempt(v.moduleClass).flatten.contains(t.owner)
          case _             => false
        )
        sameOwner && t.name.toString.stripSuffix("$") == name
      }
  end Matcher

  /** The references to `matcher`'s targets in one top-level definition's tree, in its own file. */
  private final class Finder(matcher: Matcher, file: String, found: Usage => Unit)(using Context) extends TreeTraverser:

    // An inlined expansion carries the positions of the inline method's own file.
    private def report(pos: SourcePosition): Unit =
      if !pos.isUnknown && !pos.isSynthetic && !pos.isZeroExtent && pos.hasLineColumnInformation &&
        pos.sourceFile.path == file
      then found(Usage(file, pos.pointLine + 1, pos.pointColumn + 1))

    /** A type written in the source, by name or selection. */
    private def reportType(tree: TypeTree): Unit =
      val symbol = SymbolIndex.attempt(tree.toPrefix).flatMap {
        case t: TypeRef => SymbolIndex.attempt(t.optSymbol).flatten
        case t: TermRef => SymbolIndex.attempt(t.optSymbol).flatten
        case _          => None
      }
      if symbol.exists(matcher(_)) then report(tree.pos)

    override def traverse(tree: Tree): Unit =
      tree match
        case ref: TermReferenceTree =>
          if SymbolIndex.attempt(ref.symbol).exists(matcher(_)) then report(ref.pos)
        case t: TypeIdent       => reportType(t)
        case t: SelectTypeTree  => reportType(t)
        case t: TermRefTypeTree => reportType(t)
        case Import(expr: TermReferenceTree, selectors) =>
          SymbolIndex.attempt(expr.symbol).foreach { owner =>
            selectors.filterNot(_.isWildcard).foreach { s =>
              if matcher.imported(owner, s.name.toString) then report(s.imported.pos)
            }
          }
        case _ => ()
      // An inferred type isn't written in the source.
      tree match
        case _: TypeWrapper => ()
        case _              => super.traverse(tree)
  end Finder

end SymbolUsages
