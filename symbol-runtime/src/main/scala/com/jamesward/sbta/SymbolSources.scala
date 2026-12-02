package com.jamesward.sbta

import tastyquery.Contexts.Context
import tastyquery.Symbols.*

/** Where a symbol's definitions are in their source files, from the positions of their trees in TASTy. */
object SymbolSources:

  /** A definition's source file as compiled, and its first and last lines (1-based, inclusive). */
  final case class Definition(path: String, startLine: Int, endLine: Int)

  /**
   * The definitions `fqn` names, as for `get-usages` (a class with its companion, a type,
   * or a member with all its overloads), in file and line order; None when no such
   * symbol exists. An object is its module class's definition (its value has the same).
   */
  def find(fqn: String)(using ctx: Context): Option[List[Definition]] =
    val symbols = SymbolUsages.resolve(fqn.trim)
    Option.when(symbols.nonEmpty) {
      val definitions = symbols.filterNot {
        case t: TermSymbol => t.isModuleVal
        case _             => false
      }
      definitions
        .flatMap(sym => SymbolIndex.attempt(sym.tree).flatten)
        .map(_.pos)
        .filter(pos => !pos.isUnknown && pos.hasLineColumnInformation)
        .map(pos => Definition(pos.sourceFile.path, pos.startLine + 1, pos.endLine + 1))
        .distinct
        .sortBy(d => (d.path, d.startLine))
    }
