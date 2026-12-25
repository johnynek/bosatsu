package dev.bosatsu.rankn

import dev.bosatsu.{Kind, Region}

/** Finds proofs outside inference, for a tree whose types are already fixed. A
  * proof found here is a candidate: the caller replays it with a
  * SubtypeProof.Checker, so nothing rests on this search being right.
  */
final class ProofSearch(env: TypeEnv[Kind.Arg]) {
  private lazy val kinds = Type.builtInKinds ++ env.toKindMap
  private lazy val aliases =
    env.allTypeAliases.iterator.map(a => a.toTypeConst -> a).toMap
  private val expand = Type.rewriteDeep(env.normalizeAliasHead)
  private val nowhere = Region(0, 0)

  private def run[A](search: Infer[A]): Option[A] =
    search.runFully(Map.empty, env.typeConstructors, kinds, aliases).toOption

  /** A proof that `left` is a subtype of `right` under the type variables in
    * `scope`, for an annotation whose evidence was not recorded.
    */
  def subtype(
      left: Type,
      right: Type,
      scope: Map[Type.Var.Bound, Kind]
  ): Option[SubtypeProof] =
    run(Infer.subtypeProof(left, right, scope, nowhere, nowhere))

  /** Search for a proof that a pattern annotated `to` may match a scrutinee of
    * type `from`, under the type variables in `scope`.
    *
    * Some(p) is a claim of one of two things, by whether `p.slots` is empty:
    *
    *   - `from <: to`, with `p.proof` deriving it. The annotation uses the
    *     scrutinee at a supertype.
    *   - `from` is `forall xs. exists ys. T`, and `to` names its hidden types:
    *     there are types `ws` in scope and distinct new type variables `ns`,
    *     free in neither `from` nor `ws`, with `T[xs := ws, ys := ns] <: to`.
    *     `p.slots` is `ws` followed by `ns`, and `p.proof` derives that
    *     judgment with `ns` in scope.
    *
    * The claim is checked by `p.validate`, not trusted. None means the search
    * found neither. It does not show that neither holds.
    */
  def pattern(
      from: Type,
      to: Type,
      scope: Map[Type.Var.Bound, Kind]
  ): Option[PatternProof] =
    run(PatternProof.derive(from, to, scope, expand, nowhere))
}
