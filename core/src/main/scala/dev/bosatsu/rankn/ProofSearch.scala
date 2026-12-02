package dev.bosatsu.rankn

import dev.bosatsu.{Kind, Region}

/** Finds proofs outside inference, for a tree whose types are already fixed.
  * A proof found here is a candidate: the caller replays it with a
  * SubtypeProof.Checker, so nothing rests on this search being right.
  */
final class ProofSearch(env: TypeEnv[Kind.Arg]) {
  private lazy val kinds = Type.builtInKinds ++ env.toKindMap
  private lazy val aliases = env.allTypeAliases.iterator.map(a => a.toTypeConst -> a).toMap
  private val expand = Type.rewriteDeep(env.normalizeAliasHead, preserveQuantifierOrder = true)
  private val nowhere = Region(0, 0)

  private def run[A](search: Infer[A]): Option[A] =
    search.runFully(Map.empty, env.typeConstructors, kinds, aliases).toOption

  /** A proof that `left` is a subtype of `right` under the type variables in
    * `scope`, for an annotation whose evidence was not recorded.
    */
  def subtype(left: Type, right: Type, scope: Map[Type.Var.Bound, Kind]): Option[SubtypeProof] =
    run(Infer.subtypeProof(left, right, scope, nowhere, nowhere))

  /** The proof a pattern annotation needs (see PatternProof.derive). */
  def pattern(from: Type, to: Type, scope: Map[Type.Var.Bound, Kind]): Option[PatternProof] =
    run(PatternProof.derive(from, to, scope, expand, nowhere))
}
