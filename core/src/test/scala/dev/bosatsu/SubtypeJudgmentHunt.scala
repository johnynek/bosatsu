package dev.bosatsu

import cats.Id
import cats.data.{Ior, NonEmptyList, Validated}
import dev.bosatsu.rankn.{ProofSearch, SubtypeJudgmentGen, Type, TypeEnv}
import org.scalacheck.Gen
import scala.util.Random

/** Runs generated subtyping judgments through inference as programs.
  *
  * A judgment from SubtypeJudgmentGen holds by construction. Each one is put
  * into the programs of [[Context]] that need it (a return type, a function
  * argument, an argument to a polymorphic function, a contravariant use, an
  * annotated let, a match, a constructor pattern, a constructor application and
  * a match of two branches inside a pack), and each program is type checked. An
  * accepted program then has its recorded proofs replayed by TypeValidator.
  *
  * This part runs on every platform. The hunt itself, which times each check
  * out on a thread of its own, is JVM only (SubtypeJudgmentHuntRunner).
  */
object SubtypeJudgmentHunt {
  import SubtypeJudgmentGen.Judgment

  /** A seed for one of the generators of types and judgments.
    *
    * Those generators keep state as they go (the names they have used, the
    * structs they have declared), so they are driven by a scala.util.Random and
    * are not ScalaCheck generators. A test takes its seed from this with
    * `forAllNoShrink`: each run of the tests then checks other values than the
    * last, so every run is another chance to find a bug. When one fails,
    * ScalaCheck prints the seed as the argument that failed, and its own seed
    * (scalaCheckInitialSeed) makes the same one again. A smaller seed is no
    * simpler a case, so there is nothing to shrink.
    */
  val genSeed: Gen[Long] = Gen.choose(Long.MinValue, Long.MaxValue)

  val preamble: String =
    """struct Box[a](get: a)
      |struct Sink[a](put: a -> Int)
      |struct Ref[a](get: a, put: a -> Int)
      |struct Ph[a: 👻*](n: Int)
      |struct Lift[f: +* -> *, a](get: f[a])
      |struct Hold[f: * -> *, a](get: f[a])
      |struct Feed[f: -* -> *, a](get: f[a])
      |type Poly = forall a. a -> a
      |type G[b] = forall a. (a -> b, b -> a)
      |type Hide = exists a. (a, a -> Int)
      |type Twice[a] = (a, a)
      |""".stripMargin

  private val constructorNames =
    Set(
      "Int",
      "String",
      "Bool",
      "Option",
      "List",
      "Fn1",
      "Fn2",
      "Tuple2",
      "Box",
      "Sink",
      "Ref",
      "Ph",
      "Lift",
      "Hold",
      "Feed"
    )

  lazy val env: TypeEnv[Kind.Arg] =
    infer(preamble) match {
      case Right((env, _)) => env
      case Left(err)       => sys.error(s"preamble failed: $err")
    }

  lazy val constructors: Vector[SubtypeJudgmentGen.Con] =
    SubtypeJudgmentGen.constructors(
      Type.builtInKinds ++ env.toKindMap,
      constructorNames
    )

  /** Aliases the generator can write, several of which hide a quantifier. */
  lazy val aliases: Vector[SubtypeJudgmentGen.Con] =
    SubtypeJudgmentGen.constructors(
      env.toKindMap,
      Set("Poly", "G", "Hide", "Twice")
    )

  def generator(
      rnd: Random,
      config: SubtypeJudgmentGen.Config
  ): SubtypeJudgmentGen =
    new SubtypeJudgmentGen(
      rnd,
      constructors,
      aliases,
      env.normalizeAliasHead,
      env.expandAliasesDeep,
      config
    )

  def render(t: Type): String =
    TypeRef.document
      .document(
        TypeRefConverter.fromTypeA[Id](
          t,
          sk => TypeRef.TypeVar(s"${sk.name}_${sk.id}"),
          id => TypeRef.TypeVar(s"meta_$id"),
          d => TypeRef.TypeName(d.name)
        )
      )
      .render(100000)

  private val boxType: Type =
    Type.TyConst(
      Type.Const
        .Defined(TestUtils.testPackage, TypeName(Identifier.Constructor("Box")))
    )

  enum Context derives CanEqual {
    case Return, Argument, GenericArgument, Contra, Let, Match, BoxMatch,
      Construct, PackedBranches
  }

  /** `ts` with every bound variable renamed to a, b, c, ... in the order the
    * binders appear. The generator names binders t0, t1, ..., so this gives the
    * same judgment spelled the way normalization spells it.
    */
  def canonical(ts: List[Type]): List[Type] = {
    val names = Iterator
      .from(0)
      .map(i =>
        Type.Var.Bound(if (i < 26) ('a' + i).toChar.toString else s"a$i")
      )
    def rename(
        vs: NonEmptyList[(Type.Var.Bound, Kind)],
        in: Type
    ): (NonEmptyList[(Type.Var.Bound, Kind)], Type) = {
      val ns = vs.map { case (v, k) => (v, names.next(), k) }
      val sub = ns.toList.map { case (v, n, _) =>
        (v: Type.Var) -> (Type.TyVar(n): Type)
      }.toMap
      (ns.map { case (_, n, k) => (n, k) }, Type.substituteVar(in, sub))
    }
    def loop(t: Type): Type = t match {
      case Type.ForAll(vs, in) =>
        val (ns, in1) = rename(vs, in); Type.forAll(ns, loop(in1))
      case Type.Exists(vs, in) =>
        val (ns, in1) = rename(vs, in); Type.exists(ns, loop(in1))
      case ta: Type.TyApply =>
        val (h, args) = Type.unapplyAll(ta); Type.applyAll(h, args.map(loop))
      case other => other
    }
    ts.map(loop)
  }

  /** `t` with binders nothing uses added to its prefix: a universal at the top,
    * and between two binders of one block, a block of the other quantifier.
    * Normalizing drops them again, so this is the same type, as
    * `forall u. exists a. forall v. exists b. T` is `exists a, b. T`. Their
    * kinds cycle through `*`, `* -> *`, and `-* -> -* -> -* -> *`, which no
    * constructor of the hunt has, so nothing can be a witness for a binder of
    * that kind.
    */
  def withUnusedBinders(t: Type): Type = {
    val avoid = Type.tyVarBinders(t :: Nil) ++ Type.freeBoundTyVars(t :: Nil)
    val kinds = Vector(
      Kind.Type,
      Kind(Kind.Type.in),
      Kind(Kind.Type.contra, Kind.Type.contra, Kind.Type.contra)
    )
    val fresh = Iterator
      .from(0)
      .map(i => (Type.Var.Bound(s"u$i"), kinds(i % kinds.length)))
      .filterNot(p => avoid(p._1))
    def unused(q: Type.Quantifier): Type.QuantifierBlock =
      (q, NonEmptyList.one(fresh.next()))
    def other(q: Type.Quantifier): Type.Quantifier = q match {
      case Type.Quantifier.Universal   => Type.Quantifier.Existential
      case Type.Quantifier.Existential => Type.Quantifier.Universal
    }
    val (blocks, body) = Type.prefix(t)
    val split = blocks.flatMap { case (q, vars) =>
      vars.tail match {
        case Nil       => (q, vars) :: Nil
        case h :: rest =>
          (q, NonEmptyList.one(vars.head)) :: unused(other(q)) :: (
            q,
            NonEmptyList(h, rest)
          ) :: Nil
      }
    }
    Type.quantifyPrefix(unused(Type.Quantifier.Universal) :: split, body)
  }

  def program(j: Judgment, context: Context): String = {
    val l = render(j.left)
    val r = render(j.right)
    val used = Type.freeBoundTyVars(j.left :: j.right :: Nil).toSet
    val params = j.scope.collect {
      case (v, k) if used(v) =>
        if (k.isType) v.name else s"${v.name}: ${Kind.toDoc(k).render(80)}"
    }
    val ps = if (params.isEmpty) "" else params.mkString("[", ", ", "]")
    context match {
      case Context.Return   => s"def use$ps(v: $l) -> $r:\n  v\n"
      case Context.Argument =>
        s"def use$ps(take: ($r) -> Int, v: $l) -> Int:\n  take(v)\n"
      // a polymorphic callee given simple arguments: Infer matches the
      // parameter types against the argument types and trusts the match
      case Context.GenericArgument =>
        s"def use$ps(take: forall qq. ($r, qq) -> Int, v: $l) -> Int:\n  take(v, 1)\n"
      case Context.Contra =>
        s"def use$ps(k: ($r) -> Int) -> (($l) -> Int):\n  k\n"
      case Context.Let   => s"def use$ps(v: $l) -> $r:\n  x: $r = v\n  x\n"
      case Context.Match =>
        s"def use$ps(v: $l) -> $r:\n  match v:\n    case y: y\n"
      case Context.BoxMatch =>
        s"def use$ps(v: Box[$l]) -> Box[$r]:\n  match v:\n    case Box(y): Box(y)\n"
      case Context.Construct => s"def use$ps(v: $l) -> Box[$r]:\n  Box(v)\n"
      // A match of two branches inside a pack. The quantifiers of the
      // right type are moved outside a Box, so `exists c. T` is
      // `exists c. Box[T]`, and the Box is built around the match: the
      // match is checked against T with `c` not yet known. One branch has
      // the type by the judgment, which gives `c` a witness, and the other
      // is already at the type, which gives `c` the type `k` hides. The
      // match then has to merge the two (Infer.packBranches). It type
      // checks only if the judgment holds, since Box is covariant.
      case Context.PackedBranches =>
        val (blocks, body) = Type.prefix(j.right)
        val packed = render(
          Type.quantifyPrefix(blocks, Type.applyAll(boxType, body :: Nil))
        )
        s"def use$ps(b: Bool, v: $l, k: $r) -> $packed:\n  Box(\n    match b:\n      case True: v\n      case False: k)\n"
    }
  }

  def infer(src: String): Either[
    String,
    (
        TypeEnv[Kind.Arg],
        Program[TypeEnv[Kind.Arg], TypedExpr[Declaration], List[Statement]]
    )
  ] =
    Parser.parse(Statement.parser, src) match {
      case Validated.Invalid(errs) =>
        Left(
          s"PARSE: ${errs.head.showContext(LocationMap.Colorize.None).render(120)}"
        )
      case Validated.Valid((_, stmts)) =>
        Package.inferBodyUnopt(
          TestUtils.testPackage,
          TestUtils.predefResolvedImport :: Nil,
          Nil,
          stmts
        ) match {
          case Ior.Right(res)    => Right(res)
          case Ior.Left(errs)    => Left(messages(src, errs.toList))
          case Ior.Both(errs, _) => Left(messages(src, errs.toList))
        }
    }

  private def messages(src: String, errs: List[PackageError]): String = {
    val sm = Map(TestUtils.testPackage -> (LocationMap(src), src))
    errs.map(_.message(sm, LocationMap.Colorize.None)).mkString("\n")
  }

  enum Outcome derives CanEqual {
    case Accepted
    case Rejected(message: String)
    case Unproven(message: String)
    case Crashed(message: String)
    case TimedOut
    case Differs(message: String)
    case DiffersExpanded(message: String)
    case DiffersPadded(message: String)

    def kind: String = this match {
      case Differs(_)         => "differs when bound variables are renamed"
      case DiffersExpanded(_) => "differs when aliases are expanded"
      case DiffersPadded(_)   => "differs when unused binders are added"
      case Accepted           => "accepted"
      case Rejected(_)        => "rejected"
      case Unproven(_)        => "accepted, proofs do not replay"
      case Crashed(_)         => "crashed"
      case TimedOut           => "timed out"
    }
  }

  def check(src: String): Outcome =
    infer(preamble + src) match {
      case Left(msg) if msg.startsWith("PARSE:") => Outcome.Crashed(msg)
      case Left(msg)                             => Outcome.Rejected(msg)
      case Right((fullEnv, prog))                =>
        // replays the proofs of the tree inference built, and of the trees
        // each rewrite after it builds, through normalization
        try {
          TypeValidator.normalizeWithRewriteValidation(
            TestUtils.testPackage,
            fullEnv,
            prog
          ): Unit
          Outcome.Accepted
        } catch {
          case err: AssertionError =>
            Outcome.Unproven(String.valueOf(err.getMessage))
        }
    }

  /** What the type-only judgment in Infer (ProofSearch.subtype) says. */
  enum TypeOnly derives CanEqual {
    case Proved, NoProof
    case BadProof(message: String)
    case Crashed(message: String)
  }

  def typeOnly(j: Judgment): TypeOnly =
    try {
      new ProofSearch(env).subtype(j.left, j.right, j.scopeKinds) match {
        case None    => TypeOnly.NoProof
        case Some(p) =>
          p.validate(env, j.left, j.right, j.scopeKinds) match {
            case Right(()) => TypeOnly.Proved
            case Left(err) => TypeOnly.BadProof(err.message)
          }
      }
    } catch {
      case t: Throwable =>
        TypeOnly.Crashed(s"${t.getClass.getName}: ${t.getMessage}")
    }
}
