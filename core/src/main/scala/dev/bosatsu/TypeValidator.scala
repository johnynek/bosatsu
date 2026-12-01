package dev.bosatsu

import cats.Eval
import cats.data.{Chain, NonEmptyList, Validated, ValidatedNec}
import dev.bosatsu.rankn._
import Identifier.Constructor

import cats.syntax.all._

object TypeValidator {

  object TypeValidation {
    type Path = Chain[String]
    final case class Error(path: Path, message: String) {
      override def toString: String = s"${path.iterator.mkString("/")}: $message"
    }
    type Result[+A] = ValidatedNec[Error, A]

    val pass: Result[Unit] =
      Validated.validNec(())

    def fail[A](path: Path, message: String): Result[A] =
      Validated.invalidNec(Error(path, message))
  }

  type TypeValidationError = TypeValidation.Error
  type TypeValidation[+A] = TypeValidation.Result[A]

  private implicit final class PathOps(private val path: TypeValidation.Path)
      extends AnyVal {
    def /(name: String): TypeValidation.Path = path ++ Chain.one(name)
  }

  private def isAppFnPath(path: TypeValidation.Path): Boolean =
    path.reverseIterator.take(2).toList == List("fn", "app")

  private case class LoopContext(argTypes: List[Type], recurType: Type)

  private final class ApplicationTypeNames(names: => Set[Type.Var.Bound]) {
    lazy val mentioned: Set[Type.Var.Bound] = names
  }

  private val typeValidationPass: TypeValidation[Unit] =
    TypeValidation.pass

  private def typeValidationFail(
      path: TypeValidation.Path,
      message: String
  ): TypeValidation[Unit] =
    TypeValidation.fail(path, message)

  private def kindOfForValidation(
      env: TypeEnv[Kind.Arg],
      boundKinds: Map[Type.Var.Bound, Kind]
  ): Type => Option[Kind] = {
    case tc: Type.TyConst =>
      env
        .getType(tc)
        .map(_.kindOf)
        .orElse(env.getTypeAlias(tc).map(_.kindOf))
        .orElse(Type.builtInKinds.get(tc.tpe.toDefined))
    case Type.TyVar(v: Type.Var.Bound) =>
      boundKinds.get(v)
    case _ =>
      None
  }

  private def normalizeTypeForValidation(
      env: TypeEnv[Kind.Arg]
  ): Type => Type = {
    def normalizeAliasHead(tpe: Type): Type = {
      val (root, args) = Type.unapplyAll(tpe)
      root match {
        case tc: Type.TyConst =>
          env.getTypeAlias(tc) match {
            case Some(alias) if alias.typeParams.lengthCompare(args.length) <= 0 =>
              val (appliedArgs, tailArgs) = args.splitAt(alias.typeParams.length)
              val subs =
                alias.typeParams.iterator
                  .zip(appliedArgs.iterator)
                  .map { case (tv, arg) => (tv: Type.Var) -> arg }
                  .toMap
              val expanded =
                Type.applyAll(Type.substituteVar(alias.rhs, subs), tailArgs)
              if (expanded == tpe) tpe
              else normalizeAliasHead(expanded)
            case _ =>
              tpe
          }
        case _ =>
          tpe
      }
    }

    Type.rewriteDeep(normalizeAliasHead)
  }

  /** The type parameters solved so far, threaded across an application's args. */
  private type SolvedFreeBounds = Map[Type.Var, Type]
  private case class RigidWitnesses(
      subst: Map[Type.Var, Type],
      reverse: Map[Type.Const.Defined, Type.Var.Bound]
  )

  private def rigidInstantiateWitnesses(
      envKinds: Map[Type.Var.Bound, Kind],
      vars: Map[Type.Var.Bound, Kind],
      toVars: Map[Type.Var.Bound, Kind]
  ): RigidWitnesses = {
    val rigidVars =
      envKinds.keysIterator
        .filterNot(vars.contains)
        .filterNot(toVars.contains)
        .toList
        .sorted

    val pairs = rigidVars.iterator.zipWithIndex.map { case (b, idx) =>
      val witnessConst =
        Type.Const.Defined(
          PackageName.parts("TypeValidator"),
          TypeName(Identifier.Constructor(s"RigidWitness$idx"))
        )
      val witness = Type.TyConst(witnessConst)
      ((b: Type.Var) -> witness, witnessConst -> b)
    }.toList

    RigidWitnesses(
      subst = pairs.iterator.map(_._1).toMap,
      reverse = pairs.iterator.map(_._2).toMap
    )
  }

  private def thawRigidWitnesses(
      tpe: Type,
      reverse: Map[Type.Const.Defined, Type.Var.Bound]
  ): Type =
    if (reverse.isEmpty) tpe
    else
      tpe match {
        case Type.TyConst(c: Type.Const.Defined) =>
          reverse.get(c) match {
            case Some(b) => Type.TyVar(b)
            case None    => tpe
          }
        case Type.ForAll(vars, in) =>
          val in1 = thawRigidWitnesses(in, reverse)
          if (in1 eq in) tpe else Type.forAll(vars, in1)
        case Type.Exists(vars, in) =>
          val in1 = thawRigidWitnesses(in, reverse)
          if (in1 eq in) tpe else Type.exists(vars, in1)
        case Type.TyApply(on, arg) =>
          val on1 = thawRigidWitnesses(on, reverse)
          val arg1 = thawRigidWitnesses(arg, reverse)
          if ((on1 eq on) && (arg1 eq arg)) tpe else Type.apply1(on1, arg1)
        case _ =>
          tpe
      }

  /** What `illKindedSolutions` finds out about the kind of a solution. */
  private enum SolutionKind derives CanEqual {
    case Known(kind: Kind)
    // it mentions a type constant or variable with no kind here
    case Unknown
    // it applies a type to an argument of the wrong kind
    case IllKinded
  }

  /** The solutions, thawed (see `rigidInstantiateWitnesses`), whose kinds
    * don't fit the kinds of the variables they solve.
    *
    * `Type.instantiate` checks the kinds of only the solutions that are type
    * variables, and inference checks the rest (`Infer.validateSubs`), so the
    * validator has to as well: `f := List` must not solve `f: 👻* -> *`.
    * `localKinds` gives the kinds of the type variables the solutions may
    * mention that `kindOf` does not know.
    *
    * A solution is ill-kinded when its kind is known and doesn't fit, or when
    * it applies a type to an argument of the wrong kind. A solution whose
    * kind can't be found passes: it can mention a binder of the target type,
    * which `Type.instantiate` doesn't report with its kind, or a type
    * constant the environment doesn't have, such as one from a dependency
    * given only as an interface.
    */
  private def illKindedSolutions(
      solutions: Iterator[(Type.Var.Bound, (Kind, Type))],
      rigidReverse: Map[Type.Const.Defined, Type.Var.Bound],
      kindOf: Type => Option[Kind],
      localKinds: Map[Type.Var.Bound, Kind]
  ): List[(Type.Var.Bound, Kind, Type)] = {
    def known(k: Option[Kind]): SolutionKind =
      k.fold(SolutionKind.Unknown)(SolutionKind.Known(_))

    lazy val kindOfSolution: Type => SolutionKind =
      Type.foldKinds[SolutionKind](
        SolutionKind.Known(_),
        b => known(localKinds.get(b).orElse(kindOf(Type.TyVar(b)))),
        tc => known(kindOf(tc))
      ) { (_, fnKind, argKind) =>
        (fnKind, argKind) match {
          case (SolutionKind.IllKinded, _) | (_, SolutionKind.IllKinded) =>
            SolutionKind.IllKinded
          case (SolutionKind.Unknown, _) =>
            SolutionKind.Unknown
          case (SolutionKind.Known(fk), SolutionKind.Known(ak)) =>
            Kind
              .validApply[Unit](fk, ak, ())(_ => ())
              .fold(_ => SolutionKind.IllKinded, SolutionKind.Known(_))
          case (SolutionKind.Known(Kind.Cons(_, res)), SolutionKind.Unknown) =>
            // the argument's kind is unknown, but not the result's
            SolutionKind.Known(res)
          case (SolutionKind.Known(Kind.Type), SolutionKind.Unknown) =>
            SolutionKind.IllKinded
        }
      }

    solutions.flatMap { case (v, (kind, tpe0)) =>
      val tpe = thawRigidWitnesses(tpe0, rigidReverse)
      kindOfSolution(tpe) match {
        case SolutionKind.Known(k) if Kind.leftSubsumesRight(kind, k) => Nil
        case SolutionKind.Unknown                                     => Nil
        case SolutionKind.Known(_) | SolutionKind.IllKinded =>
          (v, kind, tpe) :: Nil
      }
    }.toList
  }

  /** The evidence target with each hidden existential replaced by its witness.
    *
    * This is None unless every hidden variable is an outer existential of the
    * target. Other evidence does not say how to fill in the target: some
    * inference paths hide existentials of argument types, and normalization
    * renames binders without renaming the evidence's variables.
    */
  private def withHiddenWitnesses(
      ev: TypedExpr.QuantifierEvidence
  ): Option[Type] = {
    val (foralls, exists, rho) = Type.splitQuantifiers(ev.targetAtSolve)
    val existNames = exists.iterator.map(_._1).toSet
    if (!ev.existsHidden.keysIterator.forall(existNames)) None
    else {
      val kept = foralls ::: exists.filterNot { case (b, _) =>
        ev.existsHidden.contains(b)
      }
      val avoid =
        Type.freeBoundTyVars(
          ev.targetAtSolve :: ev.existsHidden.valuesIterator.map(_._2).toList
        ).toSet
      // rename the binders we keep so they don't capture a witness's variables
      val (rename, kept1) =
        NonEmptyList.fromList(kept) match {
          case Some(nel) =>
            val (sub, nel1) = Type.unshadow(nel, avoid)
            (sub, nel1.toList)
          case None =>
            (Map.empty[Type.Var, Type.TyVar], Nil)
        }
      val witnesses: Map[Type.Var, Type] =
        ev.existsHidden.iterator.map { case (b, (_, w)) => (b, w) }.toMap
      // the kept and hidden binders are disjoint, so substitute both at once
      val rho1 = Type.substituteVar(rho, rename ++ witnesses)
      val (kept1Foralls, kept1Exists) = kept1.splitAt(foralls.length)
      Some(Type.quantify(kept1Foralls, kept1Exists, rho1))
    }
  }

  /** Whether a value of type `from` can be used where `to` is expected.
    *
    * `freeBoundKinds` are the type variables in scope with their kinds. They
    * stay fixed, as in `typeFitsAndSolve`: a scrutinee of type `List[a]`
    * with `a` in scope does not widen into `List[Int]`. `from`'s outer
    * universals can be instantiated and its outer existentials unpacked (see
    * `existentialUnpacks`). A free variable of `to` that is not in scope is
    * a local var of a pattern annotation, which may be solved.
    *
    * When it widens, the result maps each outer existential of `from` that
    * the widening unpacks, by its name in `from`, to the type variable that
    * names its hidden type.
    */
  private def canWidenInScope(
      from: Type,
      to: Type,
      kindOf: Type => Option[Kind],
      normalizeType: Type => Type,
      freeBoundKinds: Map[Type.Var.Bound, Kind]
  ): Either[List[Type.Var.Bound], Option[Map[Type.Var.Bound, Type.Var.Bound]]] = {
    val from0 = normalizeType(from)
    val to0 = normalizeType(to)

    // inference treats a type and its weak-prenex form, with universals and
    // existentials floated over all-covariant paths, as the same type
    def prenex(t: Type): Type =
      normalizeType(Type.hoistQuantifiersCovariantDeep(t, kindOf))

    if (from0.sameAs(to0) || prenex(from0).sameAs(prenex(to0)))
      Right(Some(Map.empty))
    else {
      // to solve, float only universals: the left side's existentials stay
      // where they are, and the outer ones may only be unpacked
      // (see existentialUnpacks)
      val from1 = normalizeType(Type.hoistForAllCovariantDeep(from0, kindOf))
      val to1 = normalizeType(Type.hoistForAllCovariantDeep(to0, kindOf))
      val unresolvedFrom =
        Type
          .freeBoundTyVars(from1 :: Nil)
          .distinct
          .filterNot(freeBoundKinds.contains)
      if (unresolvedFrom.nonEmpty) Left(unresolvedFrom)
      else {
        // the universals of `to` on contravariant paths can be instantiated,
        // so the solve chooses them too
        val (to2, freedForalls) =
          Type.freeContravariantForalls(
            to1,
            kindOf,
            freeBoundKinds.keySet ++ Type.freeBoundTyVars(from1 :: Nil)
          )
        // Missing bound vars on the right are treated as local existentials to solve.
        // Missing vars on the left are not allowed (see unresolvedFrom above).
        val toVars =
          Type
            .freeBoundTyVars(to1 :: Nil)
            .distinct
            .filterNot(freeBoundKinds.contains)
            .map(_ -> Kind.Type)
            .toMap ++ freedForalls
        val envKinds = freeBoundKinds
        // rename the outer binders apart from everything else, so the solve
        // can't mix them up
        // the renamed existentials keep their names in `from` in
        // `existsInFrom`
        val (foralls, exists, fromRho, existsInFrom) = {
          val (fas, exs, rho) = Type.splitQuantifiers(from1)
          NonEmptyList.fromList(fas ::: exs) match {
            case None =>
              (Nil, Nil, rho: Type, Map.empty[Type.Var.Bound, Type.Var.Bound])
            case Some(nel) =>
              val taken: Set[Type.Var.Bound] =
                envKinds.keySet ++ toVars.keySet ++
                  Type.freeBoundTyVars(from1 :: to2 :: Nil)
              val (sub, nel1) = Type.unshadow(nel, taken)
              val (fas1, exs1) = nel1.toList.splitAt(fas.length)
              val names =
                exs1.iterator.map(_._1).zip(exs.iterator.map(_._1)).toMap
              (fas1, exs1, Type.substituteVar(rho, sub), names)
          }
        }
        val vars = (foralls.iterator ++ exists.iterator).toMap
        // every type variable in scope becomes a rigid witness
        val rigidWitnesses =
          rigidInstantiateWitnesses(envKinds, vars, toVars)

        Type
          .instantiate(
            vars = vars,
            from = Type.substituteVar(fromRho, rigidWitnesses.subst),
            toVars = toVars,
            to = Type.substituteVar(to2, rigidWitnesses.subst),
            env = envKinds
          ) match {
          case None =>
            Right(None)
          case Some(inst) =>
            // The freed universals of `to` keep their declared kinds, so
            // their solutions are checked too. The other vars of `to` are
            // given kind `*` whatever their use, so theirs aren't.
            val freedNames = freedForalls.iterator.map(_._1).toSet
            val wellKinded =
              illKindedSolutions(
                inst.subs.iterator ++
                  inst.toSubs.iterator.filter { case (v, _) => freedNames(v) },
                rigidWitnesses.reverse,
                kindOf,
                envKinds ++ vars ++ toVars
              ).isEmpty
            Right(
              existentialUnpacks(
                exists,
                fromRho,
                toVars,
                rigidWitnesses.reverse,
                inst
              ).filter(_ => wellKinded)
                .map(_.iterator.map { case (e, name) =>
                  existsInFrom.getOrElse(e, e) -> name
                }.toMap)
            )
        }
      }
    }
  }

  /** Each outer existential of the type being widened hides a type the value
    * chose, so a widening may only unpack it: give the hidden type a name.
    * Inference unpacks an existential scrutinee with a pattern annotation
    * that names the hidden type with a type variable: one in scope (bound by
    * a Generic around the match) or a local var of the annotation (one of
    * `toVars`) that is not solved to a type. So each used existential has to
    * match a type variable, two existentials can't match the same one, and
    * nothing else can be solved to a local one. Matching an existential to a
    * type such as `Int` would choose the hidden type, and so would matching
    * it to a type variable that `from` itself uses.
    *
    * Otherwise the in-scope variables are not told apart here: one bound to
    * name an unpacked type and one bound for another reason look the same.
    * `patternBindingTypes` checks the names a pattern gives the hidden types
    * of a constructor's own type parameters.
    *
    * The result pairs each used existential with the type variable it was
    * unpacked to, or is None when the widening does more than unpack them.
    */
  private def existentialUnpacks(
      exists: List[(Type.Var.Bound, Kind)],
      fromRho: Type,
      toVars: Map[Type.Var.Bound, Kind],
      rigidReverse: Map[Type.Const.Defined, Type.Var.Bound],
      inst: Type.Instantiation
  ): Option[List[(Type.Var.Bound, Type.Var.Bound)]] =
    if (exists.isEmpty) Some(Nil)
    else {
      val fromRhoFree = Type.freeBoundTyVars(fromRho :: Nil).toSet
      // the type variable each used existential matched
      val unpacksOpt: Option[List[(Type.Var.Bound, Type.Var.Bound)]] =
        exists.traverseFilter { case (e, _) =>
          // an existential the type doesn't use hides nothing
          if (!fromRhoFree(e)) Some(None)
          else
            inst.subs.get(e) match {
              case Some((_, Type.TyVar(v: Type.Var.Bound))) =>
                Some(Some(e -> v))
              case Some((_, Type.TyConst(c: Type.Const.Defined))) =>
                // a type variable in scope, frozen as a rigid witness
                rigidReverse.get(c).map(v => Some(e -> v))
              case Some(_) => None
              case None    =>
                inst.frees.get(e) match {
                  case Some((_, t))
                      if toVars.contains(t) &&
                        inst.toFrees.get(t).exists { case (_, t1) =>
                          t1 === t
                        } =>
                    Some(Some(e -> t))
                  case _ => None
                }
            }
        }

      unpacksOpt.filter { unpacks =>
        val names = unpacks.map(_._2)
        val existNames = exists.iterator.map(_._1).toSet
        // a local var naming a hidden type exists only for that: nothing
        // else, such as a type variable in scope, may be solved to it
        val localNames = names.iterator.filter(toVars.contains).toSet
        names.distinct.lengthCompare(names) == 0 &&
        // a type variable the type already uses was there before the value
        // was built, so it can't name a type the value hides
        !names.exists(fromRhoFree) &&
        inst.frees.forall { case (v, (_, t)) =>
          existNames(v) || !localNames(t)
        } &&
        inst.subs.iterator.forall { case (v, (_, t)) =>
          existNames(v) || !Type.freeBoundTyVars(t :: Nil).exists(localNames)
        }
      }
    }

  private def mergeSolutions(
      solved: SolvedFreeBounds,
      fresh: Iterable[(Type.Var, Type)]
  ): Option[SolvedFreeBounds] =
    fresh.foldLeft(Option(solved)) {
      case (None, _) => None
      case (Some(acc), (b, tpe0)) =>
        val tpe = Type.substituteVar(tpe0, acc)
        acc.get(b) match {
          // This is not full unification: we require an already-solved
          // variable to be definitionally equal (`sameAs`) to any later
          // witness, rather than attempting another solve step.
          // That is stricter than necessary in principle, but current
          // tests and generated programs have not shown a false negative
          // here, and this preserves the "single consistent solve" rule.
          case Some(existing) if existing.sameAs(tpe) =>
            Some(acc)
          case Some(_) =>
            None
          case None =>
            Some(acc.updated(b, tpe))
        }
    }

  /** Check that a value of type `actual` can be used where `expected` is
    * expected, solving `typeParams` where `expected` mentions them. For an
    * application argument, `actual` is the argument's type, `expected` the
    * parameter's, and `typeParams` the applied function's type parameters.
    *
    * The actual type's universals can be instantiated and the expected type's
    * outer existentials chosen. The expected type's universals, the actual
    * type's existentials and the type variables in scope stay fixed. `solved`
    * holds the type parameters solved so far, and the result adds the ones
    * this check solves, so every argument has to agree.
    */
  private def typeFitsAndSolve(
      actual: Type,
      expected: Type,
      kindOf: Type => Option[Kind],
      normalizeType: Type => Type,
      inScopeKinds: Map[Type.Var.Bound, Kind],
      typeParams: Map[Type.Var.Bound, Kind],
      solved: SolvedFreeBounds
  ): Either[List[Type.Var.Bound], (Boolean, SolvedFreeBounds)] = {
    val actual0 = normalizeType(Type.substituteVar(actual, solved))
    val expected0 = normalizeType(Type.substituteVar(expected, solved))
    def prenex(t: Type): Type =
      normalizeType(Type.hoistQuantifiersCovariantDeep(t, kindOf))

    if (actual0.sameAs(expected0) || prenex(actual0).sameAs(prenex(expected0)))
      Right((true, solved))
    else {
      // as in canWidenInScope, the solve floats only universals
      val actual1 = normalizeType(Type.hoistForAllCovariantDeep(actual0, kindOf))
      val expected1 = normalizeType(Type.hoistForAllCovariantDeep(expected0, kindOf))
      val known = inScopeKinds ++ typeParams
      val unresolved =
        Type
          .freeBoundTyVars(actual1 :: expected1 :: Nil)
          .distinct
          .filterNot(known.contains)
      if (unresolved.nonEmpty) Left(unresolved)
      else {
        // rename the outer binders apart from each other and from everything
        // else, so the solve can't mix them up
        val taken: Set[Type.Var.Bound] =
          known.keySet ++ Type.freeBoundTyVars(actual1 :: expected1 :: Nil)
        val (actualForalls, actualExists, actualRho) = {
          val (fas, exs, rho) = Type.splitQuantifiers(actual1)
          NonEmptyList.fromList(fas ::: exs) match {
            case None => (Nil, Nil, rho: Type)
            case Some(nel) =>
              val (sub, nel1) = Type.unshadow(nel, taken)
              val (fas1, exs1) = nel1.toList.splitAt(fas.length)
              (fas1, exs1, Type.substituteVar(rho, sub))
          }
        }
        val actualBinders = (actualForalls ::: actualExists).iterator.map(_._1).toSet
        val (expectedExists, expectedBody) = {
          val (exs, body) = Type.liftExistentials(expected1)
          NonEmptyList.fromList(exs) match {
            case None => (Nil, body)
            case Some(nel) =>
              val (sub, nel1) = Type.unshadow(nel, taken ++ actualBinders)
              (nel1.toList, Type.substituteVar(body, sub))
          }
        }
        val expectedTypeParams =
          Type
            .freeBoundTyVars(expectedBody :: Nil)
            .distinct
            .flatMap(b => typeParams.get(b).map(b -> _))
            .toMap
        // the universals of the expected type on contravariant paths can be
        // instantiated, so the solve chooses them too
        val (expectedBody1, freedForalls) =
          Type.freeContravariantForalls(
            expectedBody,
            kindOf,
            taken ++ actualBinders ++ expectedExists.iterator.map(_._1)
          )
        val vars = actualForalls.toMap
        val toVars =
          expectedExists.toMap ++ expectedTypeParams ++ freedForalls
        val rigidWitnesses =
          rigidInstantiateWitnesses(
            inScopeKinds ++ actualExists ++ typeParams,
            vars,
            toVars
          )

        Type
          .instantiate(
            vars = vars,
            from = Type.substituteVar(actualRho, rigidWitnesses.subst),
            toVars = toVars,
            to = Type.substituteVar(expectedBody1, rigidWitnesses.subst),
            env = inScopeKinds
          ) match {
          case None =>
            Right((false, solved))
          case Some(inst) =>
            val actualSolutions: Map[Type.Var, Type] =
              inst.subs.iterator.map { case (b, (_, t)) => (b, t) }.toMap
            val fresh =
              expectedTypeParams.keysIterator.flatMap { b =>
                inst.toSubs.get(b).map { case (_, t) =>
                  (b: Type.Var) -> thawRigidWitnesses(
                    Type.substituteVar(t, actualSolutions),
                    rigidWitnesses.reverse
                  )
                }
              }.toList
            // a type parameter solved to one of the actual type's own binders
            // would leave that binder out of scope
            val escapes = fresh.exists { case (_, t) =>
              Type.freeBoundTyVars(t :: Nil).exists(actualBinders)
            }
            val wellKinded =
              illKindedSolutions(
                inst.subs.iterator ++ inst.toSubs.iterator,
                rigidWitnesses.reverse,
                kindOf,
                inScopeKinds ++ typeParams ++ actualExists ++ vars ++ toVars
              ).isEmpty
            if (escapes || !wellKinded) Right((false, solved))
            else {
              val mergedOpt = mergeSolutions(solved, fresh)
              Right((mergedOpt.nonEmpty, mergedOpt.getOrElse(solved)))
            }
        }
      }
    }
  }

  private def typeFitsOrFail(
      actual: Type,
      expected: Type,
      kindOf: Type => Option[Kind],
      normalizeType: Type => Type,
      inScopeKinds: Map[Type.Var.Bound, Kind],
      typeParams: Map[Type.Var.Bound, Kind],
      solved: SolvedFreeBounds,
      path: TypeValidation.Path,
      onMismatch: => String
  ): TypeValidation[SolvedFreeBounds] =
    typeFitsAndSolve(
      actual,
      expected,
      kindOf,
      normalizeType,
      inScopeKinds,
      typeParams,
      solved
    ) match {
      case Right((true, solved1)) =>
        Validated.validNec(solved1)
      case Right((false, _)) =>
        TypeValidation.fail(path, onMismatch)
      case Left(unbound) =>
        TypeValidation.fail(
          path,
          s"$onMismatch; unresolved bound type vars (${unbound.iterator.map(_.name).mkString(", ")}) checking ${actual.show} against ${expected.show}"
        )
    }

  /** Check `canWidenInScope`, returning the existentials it unpacks. */
  private def typeWidensToOrFail(
      from: Type,
      to: Type,
      kindOf: Type => Option[Kind],
      normalizeType: Type => Type,
      freeBoundKinds: Map[Type.Var.Bound, Kind],
      path: TypeValidation.Path,
      onMismatch: => String
  ): TypeValidation[Map[Type.Var.Bound, Type.Var.Bound]] =
    canWidenInScope(from, to, kindOf, normalizeType, freeBoundKinds) match {
      case Right(Some(unpacks)) =>
        Validated.validNec(unpacks)
      case Right(None) =>
        TypeValidation.fail(path, onMismatch)
      case Left(unbound) =>
        TypeValidation.fail(
          path,
          s"$onMismatch; unresolved bound type vars (${unbound.iterator.map(_.name).mkString(", ")}) in widen check from ${from.show} to ${to.show}"
        )
    }

  /** Make sure no illegal final types escaped into a TypedExpr
    */
  def assertValid[A](te: TypedExpr[A]): Unit = {
    def checkType[T <: Type](t: T, bound: Set[Type.Var.Bound]): T =
      t match {
        case t @ Type.TyVar(Type.Var.Skolem(_, _, _, _)) =>
          sys.error(s"illegal skolem ($t) escape in ${te.repr}")
        case Type.TyVar(Type.Var.Bound(_)) => t
        case t @ Type.TyMeta(_)            =>
          sys.error(s"illegal meta ($t) escape in ${te.repr}")
        case Type.TyApply(left, right) =>
          checkType(left, bound): Unit
          checkType(right, bound): Unit
          t
        case Type.ForAll(vars, in) =>
          checkType(in, bound ++ vars.toList.map(_._1)): Unit
          t
        case Type.Exists(vars, in) =>
          checkType(in, bound ++ vars.toList.map(_._1)): Unit
          t
        case Type.TyConst(_) => t
      }
    te.foreachType(t => checkType(t, Set.empty): Unit)

    def checkExpr(expr: TypedExpr[A]): Unit =
      expr match {
        case TypedExpr.Generic(_, in) =>
          checkExpr(in)
        case TypedExpr.Annotation(term, tpe, qev) =>
          qev.collect { case ev: TypedExpr.QuantifierEvidence => ev }.foreach { ev =>
            Require(
              ev.targetAtSolve.sameAs(tpe),
              s"quantifier evidence invariant violated: targetAtSolve ${ev.targetAtSolve} " +
                s"is not sameAs annotation type $tpe in ${te.repr}"
            )
          }
          checkExpr(term)
        case TypedExpr.AnnotatedLambda(_, body, _) =>
          checkExpr(body)
        case TypedExpr.Local(_, _, _) | TypedExpr.Global(_, _, _, _) |
            TypedExpr.Literal(_, _, _) =>
          ()
        case app @ TypedExpr.App(_, _, _, _) =>
          TypedExpr.foldAppChildren(app, ())((_, child) => checkExpr(child))
        case TypedExpr.Let(_, expr0, in, _, _) =>
          checkExpr(expr0)
          checkExpr(in)
        case TypedExpr.Loop(args, body, _) =>
          args.iterator.foreach { case (_, init) =>
            checkExpr(init)
          }
          checkExpr(body)
        case TypedExpr.Recur(args, _, _) =>
          args.iterator.foreach(checkExpr)
        case TypedExpr.Match(arg, branches, _) =>
          checkExpr(arg)
          branches.iterator.foreach { branch =>
            branch.guardExprIterator.foreach(checkExpr)
            checkExpr(branch.expr)
          }
      }

    checkExpr(te)

    val tp = te.getType
    lazy val teStr = Type.fullyResolvedDocument.document(tp).render(80)
    Require(
      Type.freeTyVars(tp :: Nil).isEmpty,
      s"illegal inferred type: $teStr in: ${te.repr}"
    )

    Require(
      Type.metaTvs(tp :: Nil).isEmpty,
      s"illegal inferred type: $teStr in: ${te.repr}"
    )
  }

  private def assertTypeValidationResult(
      stage: String,
      res: TypeValidation[Unit]
  ): Unit =
    validationFailureMessage(stage, res) match {
      case None      => ()
      case Some(msg) => throw new AssertionError(msg)
    }

  def validationFailureMessage(
      stage: String,
      res: TypeValidation[Unit]
  ): Option[String] =
    res match {
      case Validated.Valid(_) =>
        None
      case Validated.Invalid(errs) =>
        val msg = errs.iterator.map(_.toString).mkString("\n")
        Some(s"type connectivity validation failed at $stage:\n$msg")
    }

  private def validateTypedExprInvariants[A](
      te: TypedExpr[A],
      path: TypeValidation.Path
  ): TypeValidation[Unit] =
    Either
      .catchNonFatal(assertValid(te))
      .leftMap(err =>
        TypeValidation.Error(path, Option(err.getMessage).getOrElse(err.toString))
      )
      .toValidatedNec
      .void

  private def globalValuesFromTypeEnv(
      env: TypeEnv[Kind.Arg]
  ): Map[(PackageName, Identifier), Type] =
    env.referencedPackages.iterator
      .flatMap { p =>
        env.localValuesOf(p).iterator.map { case (n, t) =>
          ((p, n: Identifier), t)
        }
      }
      .toMap

  private def letGlobalValues[A](
      pack: PackageName,
      lets: List[(Identifier.Bindable, RecursionKind, TypedExpr[A])]
  ): Map[(PackageName, Identifier), Type] =
    lets.iterator.map { case (n, _, te) =>
      ((pack, n: Identifier), te.getType)
    }.toMap

  /** A type hidden from a pattern (see `patternBindingTypes`). */
  private enum HiddenType derives CanEqual {
    // the type parameter `param` of the constructor matched at `at`
    case ConstructorParam(at: String, param: Type.Var.Bound)
    // an outer existential named `name` of a type being matched
    case Existential(name: Type.Var.Bound)
  }

  /** A pattern annotation at `at` names `hidden` with the type variable `name`.
    */
  private final case class Unpack(
      name: Type.Var.Bound,
      hidden: HiddenType,
      at: TypeValidation.Path
  )

  /** The types of the names `pat` binds when it matches a `scrutineeType`.
    *
    * A constructor's own type parameter, such as `b` in
    * `Mapped[b](prev: FreeF[b], fn: b -> a)`, hides a type the value chose.
    * Inference unpacks it to a fresh type variable and annotates each field
    * pattern with it (`Mapped(prev: FreeF[x], fn: x -> a)`). That type
    * leaves the match only as far as a Generic that binds `x` with `exists`
    * and packs it again, with no function in between (Infer's
    * checkUnpackEscape), so its name has to be fresh. No other hidden type
    * in the pattern gets the same name. The name isn't free in the
    * scrutinee's type or in `namesInUse`: the types of the locals in scope,
    * and the match's type unless such a Generic binds the name (`packable`
    * in validateTypeConnections). Otherwise the branch could use the hidden
    * type as some other type. One hidden type may get more than one name:
    * the branch then knows less, which is safe.
    *
    * This does not check that two patterns under one such Generic give
    * their hidden types different names, which a value combining both
    * matches would need. Inference names each pattern's hidden types apart.
    *
    * The fields of a constructor pattern quantify its type parameters as
    * existentials, so a field's annotation has to unpack them (see
    * `existentialUnpacks`). Those existentials are named apart from
    * everything above them, and `pending` maps each one still to be
    * unpacked to the hidden type it stands for.
    */
  private def patternBindingTypes(
      scrutineeType: Type,
      pat: Pattern[(PackageName, Constructor), Type],
      env: TypeEnv[Kind.Arg],
      boundKinds: Map[Type.Var.Bound, Kind],
      namesInUse: => Set[Type.Var.Bound],
      path: TypeValidation.Path
  ): TypeValidation[Map[Identifier.Bindable, Type]] = {
    type Bindings = Map[Identifier.Bindable, Type]
    type Matched = (Bindings, List[Unpack])
    val kindOf = kindOfForValidation(env, boundKinds)
    val normalizeType = normalizeTypeForValidation(env)
    val noMatches: Matched = (Map.empty, Nil)

    def binds(bindings: Bindings): TypeValidation[Matched] =
      Validated.validNec((bindings, Nil))

    def mergeBindings(
        at: TypeValidation.Path,
        left: TypeValidation[Matched],
        right: TypeValidation[Matched]
    ): TypeValidation[Matched] =
      left.product(right).andThen { case ((lbindings, lunpacks), (rbindings, runpacks)) =>
        val collisions = lbindings.keySet & rbindings.keySet
        val collisionValid = collisions.toList.sortBy(_.sourceCodeRepr).traverse_ {
          name =>
            val leftType = lbindings(name)
            val rightType = rbindings(name)
            if (leftType.sameAs(rightType)) typeValidationPass
            else
              TypeValidation.fail(
                at / name.sourceCodeRepr,
                s"pattern binding type mismatch: existing ${leftType.show}, new ${rightType.show}"
              )
        }

        collisionValid.as((lbindings ++ rbindings, lunpacks ::: runpacks))
      }

    def mergeAll(
        at: TypeValidation.Path,
        checks: List[TypeValidation[Matched]]
    ): TypeValidation[Matched] =
      checks.foldLeft(Validated.validNec(noMatches): TypeValidation[Matched]) {
        (acc, next) =>
          mergeBindings(at, acc, next)
      }

    def listItemTypeOf(tpe: Type): Option[Type] =
      tpe match {
        case Type.ListT(item) => Some(item)
        case Type.ForAll(vars, Type.ListT(item)) if vars.tail.isEmpty =>
          Some(Type.forAll(vars, item))
        case _ => None
      }

    // the field types, and the hidden types of the constructor's own type
    // parameters by the existentials that stand for them in the field types
    def constructorArgTypes(
        at: TypeValidation.Path,
        expectedType: Type,
        pack: PackageName,
        cons: Constructor,
        pending: Map[Type.Var.Bound, HiddenType]
    ): TypeValidation[(List[Type], Map[Type.Var.Bound, HiddenType])] =
      env.getConstructor(pack, cons) match {
        case None =>
          TypeValidation.fail(
            at,
            s"unknown constructor ${pack.asString}::${cons.sourceCodeRepr}"
          )
        case Some((dt, cf)) =>
          val pushedExpected = Type.pushDownForAllCovariant(
            expectedType,
            {
              case tc: Type.TyConst if tc.sameAs(dt.toTypeTyConst) =>
                Some(dt.kindOf)
              case _ => None
            }
          )
          val (foralls, exists, rho) = Type.splitQuantifiers(pushedExpected)
          val (head, targs) = Type.unapplyAll(rho)
          if (!head.sameAs(dt.toTypeTyConst))
            TypeValidation.fail(
              at,
              s"constructor ${pack.asString}::${cons.sourceCodeRepr} does not match scrutinee type ${expectedType.show}"
            )
          else if (targs.length != dt.typeParams.length)
            TypeValidation.fail(
              at,
              s"constructor type argument arity mismatch: expected ${dt.typeParams.length}, got ${targs.length}"
            )
          else {
            // Rename the constructor's own type parameters apart first, so
            // the type args can't capture them and they can't be mistaken
            // for an existential still to be unpacked.
            val consExists: List[(Type.Var.Bound, Kind)] =
              cf.exists.map { case (b, ka) => (b, ka.kind) }
            val (consRename, consExists1) =
              NonEmptyList.fromList(consExists) match {
                case None => (Map.empty[Type.Var, Type.TyVar], Nil)
                case Some(nel) =>
                  val avoid: Set[Type.Var.Bound] =
                    boundKinds.keySet ++ pending.keySet ++
                      (foralls ::: exists).iterator.map(_._1) ++
                      Type.freeBoundTyVars(targs)
                  val (sub, nel1) = Type.unshadow(nel, avoid)
                  (sub, nel1.toList)
              }
            val subMap: Map[Type.Var, Type] =
              dt.typeParams.iterator
                .zip(targs.iterator)
                .map { case (tv, ty) => (tv: Type.Var, ty) }
                .toMap ++ consRename
            val atName = at.iterator.mkString("/")
            val hidden: Map[Type.Var.Bound, HiddenType] =
              consExists.iterator
                .zip(consExists1.iterator)
                .map { case ((param, _), (renamed, _)) =>
                  renamed -> HiddenType.ConstructorParam(atName, param)
                }
                .toMap
            Validated.validNec(
              (
                cf.args.map { arg =>
                  Type.quantify(
                    foralls,
                    exists ::: consExists1,
                    Type.substituteVar(arg.tpe, subMap)
                  )
                },
                hidden
              )
            )
          }
      }

    def loop(
        expectedType: Type,
        pattern: Pattern[(PackageName, Constructor), Type],
        at: TypeValidation.Path,
        pending: Map[Type.Var.Bound, HiddenType]
    ): TypeValidation[Matched] =
      pattern match {
        case Pattern.WildCard | Pattern.Literal(_) =>
          Validated.validNec(noMatches)

        case Pattern.Var(name) =>
          binds(Map(name -> expectedType))

        case Pattern.Named(name, inner) =>
          mergeAll(
            at,
            binds(Map(name -> expectedType)) ::
              loop(expectedType, inner, at / "named", pending) :: Nil
          )

        case Pattern.StrPat(parts) =>
          val strCheck =
            if (expectedType.sameAs(Type.StrType)) typeValidationPass
            else
              typeValidationFail(
                at,
                s"string pattern expects String scrutinee, got ${expectedType.show}"
              )
          val partBindings = parts.toList.collect {
            case Pattern.StrPart.NamedStr(name) =>
              binds(Map(name -> Type.StrType))
            case Pattern.StrPart.NamedChar(name) =>
              binds(Map(name -> Type.CharType))
          }
          val mergedParts = mergeAll(at, partBindings)
          strCheck *> mergedParts

        case Pattern.ListPat(parts) =>
          listItemTypeOf(expectedType) match {
            case None =>
              TypeValidation.fail(
                at,
                s"list pattern expects List scrutinee, got ${expectedType.show}"
              )
            case Some(itemType) =>
              val partChecks = parts.toList.zipWithIndex.map {
                case (Pattern.ListPart.WildList, _) =>
                  Validated.validNec(noMatches)
                case (Pattern.ListPart.NamedList(name), _) =>
                  binds(Map(name -> expectedType))
                case (Pattern.ListPart.Item(inner), idx) =>
                  loop(itemType, inner, at / "list" / s"item[$idx]", pending)
              }
              mergeAll(at, partChecks)
          }

        case Pattern.Annotation(inner, annType: Type) =>
          (
            typeWidensToOrFail(
              expectedType,
              annType,
              kindOf,
              normalizeType,
              boundKinds,
              at / "annotation",
              s"pattern annotation type mismatch: expected scrutinee ${expectedType.show} to widen into ${summon[cats.Show[Type]].show(annType)}"
            ),
            // the annotation names the hidden types it unpacks, so none of
            // them is still to be unpacked inside it
            loop(annType, inner, at / "annotation", Map.empty)
          ).mapN { case (unpacked, (bindings, innerUnpacks)) =>
            val here = unpacked.toList.map { case (ex, name) =>
              Unpack(
                name,
                pending.getOrElse(ex, HiddenType.Existential(ex)),
                at / "annotation"
              )
            }
            (bindings, here ::: innerUnpacks)
          }

        case Pattern.PositionalStruct((pack, cons), args) =>
          constructorArgTypes(at, expectedType, pack, cons, pending).andThen {
            case (inferredArgs, hidden) =>
              val arityCheck =
                if (args.lengthCompare(inferredArgs.length) == 0) typeValidationPass
                else
                  typeValidationFail(
                    at,
                    s"constructor arg arity mismatch for ${pack.asString}::${cons.sourceCodeRepr}: expected ${inferredArgs.length}, got ${args.length}"
                  )

              val argChecks = args.toList
                .zip(inferredArgs)
                .zipWithIndex
                .map { case ((innerPat, argType), idx) =>
                  loop(argType, innerPat, at / s"arg[$idx]", pending ++ hidden)
                }
              val mergedArgs = mergeAll(at, argChecks)

              arityCheck *> mergedArgs
          }

        case Pattern.Union(head, rest) =>
          val branchChecks = (head :: rest.toList).zipWithIndex.map {
            case (innerPat, idx) =>
              loop(expectedType, innerPat, at / s"union[$idx]", pending)
          }
          branchChecks.sequence.andThen { matched =>
            val expectedNames =
              matched.headOption.map(_._1.keySet).getOrElse(Set.empty)
            val sameNameChecks = matched.zipWithIndex.drop(1).map {
              case ((m, _), idx) =>
                if (m.keySet == expectedNames) typeValidationPass
                else
                  typeValidationFail(
                    at / s"union[$idx]",
                    s"union branch binders differ: expected ${expectedNames.map(_.sourceCodeRepr).toList.sorted.mkString(", ")}, got ${m.keySet.map(_.sourceCodeRepr).toList.sorted.mkString(", ")}"
                  )
            }
            // an alternative's names are checked against the others' too,
            // which is stricter than it has to be
            val mergedMaps = mergeAll(at, matched.map(Validated.validNec(_)))
            sameNameChecks.sequence_ *> mergedMaps
          }
      }

    lazy val namesTaken: Set[Type.Var.Bound] =
      Type.freeBoundTyVars(scrutineeType :: Nil).toSet ++ namesInUse

    def checkUnpacks(unpacks: List[Unpack]): TypeValidation[Unit] =
      unpacks.groupBy(_.name).toList.sortBy(_._1.name).traverse_ {
        case (name, group) =>
          group.collectFirst { case u @ Unpack(_, HiddenType.ConstructorParam(_, _), _) =>
            u
          } match {
            case None =>
              // only existentials of the types matched, which inference can
              // pack again, so they are not checked here
              typeValidationPass
            case Some(u) =>
              if (group.iterator.map(_.hidden).distinct.drop(1).hasNext)
                typeValidationFail(
                  u.at,
                  s"pattern names different hidden types with the same type variable ${name.name}"
                )
              else if (namesTaken(name))
                typeValidationFail(
                  u.at,
                  s"pattern names the hidden type of a constructor's type parameter with ${name.name}, which already names a type here"
                )
              else typeValidationPass
          }
      }

    loop(scrutineeType, pat, path, Map.empty).andThen { case (bindings, unpacks) =>
      checkUnpacks(unpacks).as(bindings)
    }
  }

  /** Check that the types in `te` connect.
    *
    * `packable0` are the type variables in scope that an enclosing Generic
    * binds with `exists`, with no function between it and `te` whose type
    * has them. A pattern can name a constructor's hidden type with one of
    * them and let that type leave the match, since the Generic packs it
    * again (see patternBindingTypes).
    */
  private final case class Locals(
      types: Map[Identifier.Bindable, Type],
      opened: Set[Identifier.Bindable]
  ) {
    def get(name: Identifier.Bindable): Option[Type] = types.get(name)
    def valuesIterator: Iterator[Type] = types.valuesIterator
    def updated(name: Identifier.Bindable, tpe: Type): Locals =
      Locals(types.updated(name, tpe), opened - name)
    def ++(bindings: Iterable[(Identifier.Bindable, Type)]): Locals =
      Locals(types ++ bindings, opened -- bindings.iterator.map(_._1))
    def open(name: Identifier.Bindable, tpe: Type): Locals =
      Locals(types.updated(name, tpe), opened + name)
  }

  private def validateTypeConnections[A](
      te: TypedExpr[A],
      locals: Locals,
      globals: Map[(PackageName, Identifier), Type],
      env: TypeEnv[Kind.Arg],
      loopStack: List[LoopContext],
      packable0: Set[Type.Var.Bound],
      boundKinds: Map[Type.Var.Bound, Kind],
      path: TypeValidation.Path
  )(using ApplicationTypeNames): TypeValidation[Unit] =
    validateTypeConnectionsStep(
      te, locals, globals, env, loopStack, packable0, boundKinds, path
    ).value

  private def validateTypeConnectionsStep[A](
      te: TypedExpr[A],
      locals: Locals,
      globals: Map[(PackageName, Identifier), Type],
      env: TypeEnv[Kind.Arg],
      loopStack: List[LoopContext],
      packable0: Set[Type.Var.Bound],
      boundKinds: Map[Type.Var.Bound, Kind],
      path: TypeValidation.Path
  )(using appNames: ApplicationTypeNames): Eval[TypeValidation[Unit]] = {
    val (teForalls, teExists, _) = Type.splitQuantifiers(te.getType)
    val inScopeKinds = boundKinds ++ teForalls.iterator ++ teExists.iterator
    // a name te's own type binds is no longer the one an enclosing Generic
    // binds
    val packable =
      packable0 -- (teForalls.iterator ++ teExists.iterator).map(_._1)
    val kindOf = kindOfForValidation(env, inScopeKinds)
    val normalizeType = normalizeTypeForValidation(env)
    // All checks are directional: left side widens into right side.
    val checked = te match {
      case TypedExpr.Generic(TypedExpr.Quantification.Opening(vars), in) =>
        in match {
          case TypedExpr.Let(name, source, body, RecursionKind.NonRecursive, _) =>
            val names = vars.iterator.map(_._1).toSet
            val sourceType = source.getType
            val fresh =
              names.size == vars.length &&
                !names.exists(boundKinds.contains) &&
                !Type.freeBoundTyVars(locals.valuesIterator.toList).exists(names) &&
                !source.freeTyVars.exists {
                  case b: Type.Var.Bound => names(b)
                  case _ => false
                }
            normalizeType(sourceType) match {
              case Type.Exists(bound, under)
                  if fresh && vars.length <= bound.length &&
                    vars.iterator.zip(bound.iterator).forall { case ((_, k1), (_, k2)) => k1 == k2 } =>
                val (chosen, remaining) = bound.toList.splitAt(vars.length)
                val witnesses = chosen.iterator.zip(vars.iterator).map {
                  case ((old, _), (opened, _)) => (old: Type.Var) -> Type.TyVar(opened)
                }.toMap
                val openedType = Type.substituteVar(Type.exists(remaining, under), witnesses)
                val sourceCheck = validateTypeConnections(
                  source, locals, globals, env, loopStack, packable0, boundKinds, path / "package"
                )
                val bodyCheck = validateTypeConnections(
                  body, locals.open(name, openedType), globals, env, loopStack,
                  packable0 -- names, boundKinds ++ vars.iterator, path / "opened"
                )
                (sourceCheck, bodyCheck).mapN((_, _) => ())
              case _ =>
                typeValidationFail(path, "existential opening requires one fresh binder of the correct kind per hidden type")
            }
          case _ =>
            typeValidationFail(path, "existential opening requires a nonrecursive let")
        }

      case TypedExpr.Generic(quant, in) =>
        val quantKinds = quant.vars.iterator.toMap
        val expected =
          Type.quantify(quant.forallList, quant.existList, in.getType)
        val quantCheck =
          if (te.getType.sameAs(expected)) typeValidationPass
          else
            typeValidationFail(
              path,
              s"generic quantification type mismatch: expected ${expected.show}, got ${te.getType.show}"
            )
        (
          quantCheck ::
            validateTypeConnections(
              in,
              locals,
              globals,
              env,
              loopStack,
              packable -- quant.forallList.iterator.map(_._1) ++
                quant.existList.iterator.map(_._1),
              inScopeKinds ++ quantKinds,
              path / "generic"
            ) :: Nil
        ).sequence_

      case TypedExpr.Annotation(term, tpe, qev) =>
        val evidenceCheck = qev match {
          case Some(_: TypedExpr.PendingOpening) =>
            typeValidationFail(path, "unscoped existential opening")
          case Some(TypedExpr.SubtypeEvidence(proof)) =>
            proof.validate(env, term.getType, tpe, boundKinds) match {
              case Right(()) => typeValidationPass
              case Left(failure) =>
                typeValidationFail(
                  path,
                  s"invalid annotation proof: ${failure.detail} (${failure.left.show} <: ${failure.right.show})"
                )
            }
          case Some(ev: TypedExpr.QuantifierEvidence) if !ev.targetAtSolve.sameAs(tpe) =>
            typeValidationFail(
              path,
              s"annotation evidence target mismatch: evidence=${ev.targetAtSolve.show}, annotation=${tpe.show}"
            )
          case Some(ev: TypedExpr.QuantifierEvidence) if ev.existsHidden.nonEmpty =>
            // the annotation packs witnesses into existentials, so the term
            // has to widen into the annotation with the witnesses filled in
            withHiddenWitnesses(ev) match {
              case Some(target) =>
                typeWidensToOrFail(
                  term.getType,
                  target,
                  kindOf,
                  normalizeType,
                  boundKinds,
                  path,
                  s"annotation hides witnesses the term does not have: term type ${term.getType.show}, annotation ${tpe.show} with witnesses filled in ${target.show}"
                ).void
              case None =>
                typeValidationPass
            }
          case _ =>
            typeValidationPass
        }
        (
          evidenceCheck ::
            validateTypeConnections(
              term,
              locals,
              globals,
              env,
              loopStack,
              packable,
              inScopeKinds,
              path / "annotation"
            ) :: Nil
        ).sequence_

      case TypedExpr.AnnotatedLambda(args, body, _) =>
        val argsMap = args.iterator.toMap
        validateTypeConnections(
          body,
          locals ++ argsMap,
          globals,
          env,
          loopStack,
          // the body runs once per call, and a pattern in it can name a
          // different hidden type each time, so no one Generic outside can
          // pack the ones the function's type has (Infer's
          // checkUnpackEscape)
          packable -- Type.freeBoundTyVars(te.getType :: Nil),
          inScopeKinds,
          path / "lambda"
        )

      case TypedExpr.Local(name, tpe, _) =>
        locals.get(name) match {
          case Some(expected) if locals.opened(name) =>
            if (normalizeType(expected).sameAs(normalizeType(tpe))) typeValidationPass
            else typeValidationFail(
              path,
              s"opened local type mismatch: expected ${expected.show}, got ${tpe.show}"
            )
          case Some(expected) =>
            if (isAppFnPath(path)) typeValidationPass
            else
              // the binding's type has to fit the type the reference has
              typeFitsOrFail(
                expected,
                tpe,
                kindOf,
                normalizeType,
                inScopeKinds,
                Map.empty,
                Map.empty,
                path,
                s"local type mismatch for ${name.sourceCodeRepr}: expected ${expected.show}, got ${tpe.show}"
              ).void
          case None =>
            typeValidationFail(
              path,
              s"unbound local ${name.sourceCodeRepr} with type ${tpe.show}"
            )
        }

      case TypedExpr.Global(pack, name, tpe, _) =>
        globals.get((pack, name)).orElse(env.getValue(pack, name)) match {
          case Some(expected) =>
            // the global's type has to fit the type the reference has
            typeFitsOrFail(
              expected,
              tpe,
              kindOf,
              normalizeType,
              inScopeKinds,
              Map.empty,
              Map.empty,
              path,
              s"global type mismatch for ${pack.asString}::${name.sourceCodeRepr}: expected ${expected.show}, got ${tpe.show}"
            ).void
          case None =>
            typeValidationFail(
              path,
              s"unknown global ${pack.asString}::${name.sourceCodeRepr} with type ${tpe.show}"
            )
        }

      case TypedExpr.App(fn, args, _, _) =>
        // Application checking model:
        //   (app (fn : quant (t1, t2, ..., tn) -> r) a1, a2, ..., an : appT)
        //
        // We check these properties (where `<:<` means "widens to"):
        // P1: We can decompose `fn` into expected arg/result types plus app-local
        //     quantifier kinds, with quantifier shadowing handled safely.
        // P2: For some instantiation S, each argument type satisfies
        //       type(ai) <:< S(ti)
        //     and we thread S so repeated free vars are solved consistently.
        // P3: The application result type satisfies
        //       S(r) <:< appT
        //     including any in-scope free vars solved while checking args.
        @annotation.tailrec
        def consumeArgs(
            currentFnType: Type,
            remaining: Int,
            accRev: List[Type],
            accKinds: Map[Type.Var.Bound, Kind]
        ): Either[String, (List[Type], Type, Map[Type.Var.Bound, Kind])] =
          if (remaining <= 0) Right((accRev.reverse, currentFnType, accKinds))
          else {
            // aliases are transparent, so the function type can be spelled
            // as an alias of one, or of a forall of one: expand them first
            val (foralls0, exists0, rho0) =
              Type.splitQuantifiers(normalizeType(currentFnType))
            val avoid = accKinds.keySet ++ inScopeKinds.keySet
            val quantUnshadowed = Type
              .quantify(foralls0, exists0, rho0) match {
              case fa: Type.ForAll =>
                fa.unshadowAvoiding(avoid, appNames.mentioned)
              case ex: Type.Exists =>
                ex.unshadowAvoiding(avoid, appNames.mentioned)
              case tpe             => tpe
            }
            val (foralls, exists, rho) = Type.splitQuantifiers(quantUnshadowed)
            val nextKinds = accKinds ++ foralls.iterator ++ exists.iterator
            Type.Fun.unapply(rho) match {
              case Some((fnArgs, fnRes)) =>
                val argsList = fnArgs.toList
                if (argsList.lengthCompare(remaining) <= 0)
                  consumeArgs(
                    fnRes,
                    remaining - argsList.length,
                    argsList reverse_::: accRev,
                    nextKinds
                  )
                else {
                  val consumed = argsList.take(remaining)
                  val leftover = argsList.drop(remaining)
                  consumeArgs(
                    Type.quantify(
                      foralls,
                      exists,
                      Type.Fun(NonEmptyList.fromListUnsafe(leftover), fnRes)
                    ),
                    0,
                    consumed reverse_::: accRev,
                    nextKinds
                  )
                }
              case None =>
                Left(
                  s"application head is not a function type: ${currentFnType.show}"
                )
            }
          }

        // here we check P1 (using the annotated type on `fn` first)
        val appDecomposition0 = consumeArgs(fn.getType, args.length, Nil, Map.empty)
        val appDecomposition =
          appDecomposition0 match {
            case right @ Right(_) => right
            case Left(_) =>
              // here we check P1 fallback: prefer env/local/global fn type if needed
              fn match {
                case TypedExpr.Local(name, _, _) =>
                  locals
                    .get(name)
                    .map(tpe => consumeArgs(tpe, args.length, Nil, Map.empty))
                    .getOrElse(appDecomposition0)
                case TypedExpr.Global(pack, name, _, _) =>
                  globals
                    .get((pack, name))
                    .orElse(env.getValue(pack, name))
                    .map(tpe => consumeArgs(tpe, args.length, Nil, Map.empty))
                    .getOrElse(appDecomposition0)
                case _ =>
                  appDecomposition0
              }
          }

        val appBoundKinds = appDecomposition.fold(_ => Map.empty, _._3)
        val appKinds = inScopeKinds ++ appBoundKinds
        // Fresh application variables are needed to check this call, but a
        // descendant cannot refer to a name absent from the typed tree and
        // its bindings. Carrying those variables along the spine makes each
        // constructor validate against a larger set of irrelevant kinds.
        val childKinds = inScopeKinds ++ appBoundKinds.iterator.filter {
          case (name, _) => appNames.mentioned(name)
        }

        // here we check children recursively. This does not propagate solve
        // substitutions upward; it validates each subtree against its own
        // annotated type. P1/P2/P3 below then check the application-specific
        // relation between fn/arg/result boundary types at this node.
        // Each application contributes its own kind scope and diagnostic
        // path. Defer the child checks so all of those scopes stay intact
        // as Eval walks a long application spine.
        val fnCheck = Eval.defer {
          validateTypeConnectionsStep(
            fn, locals, globals, env, loopStack, packable,
            inScopeKinds, path / "app" / "fn"
          )
        }
        val childChecks = args.toList.zipWithIndex.foldLeft(fnCheck) {
          case (checks, (arg, idx)) =>
            val argCheck = Eval.defer(validateTypeConnectionsStep(
              arg,
              locals,
              globals,
              env,
              loopStack,
              packable,
              childKinds,
              path / "app" / s"arg[$idx]"
            ))
            (checks, argCheck).mapN(_ *> _)
        }

        def appTypeChecks: TypeValidation[Unit] = appDecomposition match {
          case Left(message) =>
            typeValidationFail(path, message)
          case Right((expectedArgTypes0, expectedResult0, appBoundKinds)) =>
            val gotArgs = args.toList
            // here we check P3 pre-solve: use result type to seed substitution S
            val solveVars =
              appBoundKinds.filterNot { case (v, _) => inScopeKinds.contains(v) }
            val solveToVars =
              Type
                .freeBoundTyVars(te.getType :: Nil)
                .distinct
                .filterNot(inScopeKinds.contains)
                .map { v =>
                  v -> appKinds.getOrElse(v, Kind.Type)
                }
                .toMap
            val resultRigidWitnesses =
              rigidInstantiateWitnesses(appKinds, solveVars, solveToVars)
            val solvedOpt =
              Type.instantiate(
                vars = solveVars,
                from = Type.substituteVar(
                  expectedResult0,
                  resultRigidWitnesses.subst
                ),
                toVars = solveToVars,
                to = Type.substituteVar(
                  te.getType,
                  resultRigidWitnesses.subst
                ),
                env = inScopeKinds
              )
            val solveSubMap: Map[Type.Var, Type] =
              solvedOpt
                .map { solved =>
                  // a parameter the result leaves free maps to itself; leave
                  // it out so the args can still solve it
                  val freeSubs: Map[Type.Var, Type] =
                    solved.frees.iterator.collect {
                      case (v, (_, b)) if b =!= v =>
                        (v: Type.Var) -> Type.TyVar(b)
                    }.toMap
                  val concreteSubs: Map[Type.Var, Type] =
                    solved.subs.iterator.map { case (v, (_, tpe)) =>
                      (v: Type.Var) -> thawRigidWitnesses(
                        tpe,
                        resultRigidWitnesses.reverse
                      )
                    }.toMap
                  freeSubs ++ concreteSubs
                }
                .getOrElse(Map.empty)
            // the result can't solve a type parameter to a type of another kind
            val presolveKindCheck =
              solvedOpt match {
                case Some(solved) =>
                  val illKinded = illKindedSolutions(
                    solved.subs.iterator,
                    resultRigidWitnesses.reverse,
                    kindOf,
                    appKinds ++ solveToVars
                  )
                  if (illKinded.isEmpty) typeValidationPass
                  else
                    typeValidationFail(
                      path,
                      illKinded.iterator
                        .map { case (v, kind, tpe) =>
                          s"${v.name}: ${Kind.toDoc(kind).render(80)} := ${tpe.show}"
                        }
                        .mkString(
                          s"application result type ${te.getType.show} solves type parameters to types of the wrong kind: ",
                          ", ",
                          ""
                        )
                    )
                case None =>
                  typeValidationPass
              }
            val expectedArgTypes =
              expectedArgTypes0.map(Type.substituteVar(_, solveSubMap))
            val expectedResult = Type.substituteVar(expectedResult0, solveSubMap)
            val initialSolved: SolvedFreeBounds =
              solveSubMap

            // here we check P2: each type(ai) <:< S(ti), threading S across args
            val argSolvedChecks: TypeValidation[SolvedFreeBounds] =
              expectedArgTypes
                .zip(gotArgs)
                .zipWithIndex
                .foldLeft(Validated.validNec(initialSolved): TypeValidation[
                  SolvedFreeBounds
                ]) { case (acc, ((expected, got), idx)) =>
                  acc.andThen { solvedSoFar =>
                    typeFitsOrFail(
                      got.getType,
                      expected,
                      kindOf,
                      normalizeType,
                      inScopeKinds,
                      solveVars,
                      solvedSoFar,
                      path / "app" / s"arg[$idx]",
                      s"app arg type mismatch: expected ${expected.show}, got ${got.getType.show}"
                    )
                  }
                }

            presolveKindCheck *> argSolvedChecks.andThen { solvedAfterArgs =>
              val expectedResultSolved =
                Type.substituteVar(expectedResult, solvedAfterArgs)
              if (expectedArgTypes.lengthCompare(gotArgs.length) == 0) {
                // here we check P3: S(r) <:< appT. The type parameters the
                // args left unsolved can still be instantiated. The type
                // variables in scope stay fixed, and so does anything else
                // the function's type binds.
                val unsolved =
                  Type
                    .freeBoundTyVars(expectedResultSolved :: Nil)
                    .distinct
                    .flatMap(v => solveVars.get(v).map(v -> _))
                typeWidensToOrFail(
                  Type.forAll(unsolved, expectedResultSolved),
                  te.getType,
                  kindOf,
                  normalizeType,
                  appKinds -- unsolved.iterator.map(_._1),
                  path,
                  s"application result type mismatch: expected ${expectedResultSolved.show}, got ${te.getType.show}"
                ).void
              } else typeValidationPass
            }
        }

        return childChecks.map(_ *> appTypeChecks)

      case TypedExpr.Let(arg, expr, in, rec, _) =>
        val exprLocals =
          if (rec.isRecursive) locals.updated(arg, expr.getType)
          else locals
        val inLocals = locals.updated(arg, expr.getType)

        (
          validateTypeConnections(
            expr,
            exprLocals,
            globals,
            env,
            loopStack,
            packable,
            inScopeKinds,
            path / "let" / arg.sourceCodeRepr / "expr"
          ) ::
            validateTypeConnections(
              in,
              inLocals,
              globals,
              env,
              loopStack,
              packable,
              inScopeKinds,
              path / "let" / arg.sourceCodeRepr / "in"
            ) :: Nil
        ).sequence_

      case TypedExpr.Loop(args, body, _) =>
        val initChecks = args.toList.zipWithIndex.map { case ((_, init), idx) =>
          validateTypeConnections(
            init,
            locals,
            globals,
            env,
            loopStack,
            packable,
            inScopeKinds,
            path / "loop" / s"init[$idx]"
          )
        }
        val argTypes = args.toList.map { case (n, init) => (n, init.getType) }
        val duplicateBinds = {
          val seen = scala.collection.mutable.HashSet.empty[Identifier.Bindable]
          argTypes.collect { case (n, _) if !seen.add(n) => n }
        }
        val duplicateCheck =
          if (duplicateBinds.isEmpty) typeValidationPass
          else
            typeValidationFail(
              path,
              s"loop has duplicate binders: ${duplicateBinds.map(_.sourceCodeRepr).mkString(", ")}"
            )
        val bodyChecks = validateTypeConnections(
          body,
          locals ++ argTypes,
          globals,
          env,
          LoopContext(argTypes.map(_._2), te.getType) :: loopStack,
          packable,
          inScopeKinds,
          path / "loop" / "body"
        )

        (duplicateCheck :: bodyChecks :: initChecks).sequence_

      case TypedExpr.Recur(args, tpe, _) =>
        val argChecks = args.toList.zipWithIndex.map { case (arg, idx) =>
          validateTypeConnections(
            arg,
            locals,
            globals,
            env,
            loopStack,
            packable,
            inScopeKinds,
            path / "recur" / s"arg[$idx]"
          )
        }
        val recurChecks =
          loopStack match {
            case Nil =>
              typeValidationFail(path, "recur found outside loop")
            case LoopContext(loopArgTypes, loopType) :: _ =>
              val arityCheck =
                if (loopArgTypes.length == args.length) typeValidationPass
                else
                  typeValidationFail(
                    path,
                    s"recur arity mismatch: loop expects ${loopArgTypes.length} args, got ${args.length}"
                  )
              // the loop has no type parameters, so the args solve nothing
              val argTypeChecks =
                loopArgTypes.zip(args.toList).zipWithIndex.map {
                  case ((expected, got), idx) =>
                    typeFitsOrFail(
                      got.getType,
                      expected,
                      kindOf,
                      normalizeType,
                      inScopeKinds,
                      Map.empty,
                      Map.empty,
                      path / "recur" / s"arg[$idx]",
                      s"recur arg type mismatch: expected ${expected.show}, got ${got.getType.show}"
                    ).void
                }
              val recurTypeCheck =
                typeWidensToOrFail(
                  loopType,
                  tpe,
                  kindOf,
                  normalizeType,
                  inScopeKinds,
                  path,
                  s"recur result type mismatch: expected ${loopType.show}, got ${tpe.show}"
                ).void
              (arityCheck :: recurTypeCheck :: argTypeChecks).sequence_
          }

        (recurChecks :: argChecks).sequence_

      case TypedExpr.Literal(lit, tpe, _) =>
        val expected = Type.getTypeOf(lit)
        if (tpe.sameAs(expected)) typeValidationPass
        else
          typeValidationFail(
            path,
            s"literal type mismatch: expected ${expected.show}, got ${tpe.show}"
          )

      case TypedExpr.Match(arg, branches, _) =>
        // the type variables a pattern can't name a hidden type with, besides
        // those of the type it matches (see patternBindingTypes). The match's
        // type can have a packable one: inference lets a pattern's hidden type
        // leave the match as far as the Generic quantifyFree puts around it.
        lazy val namesInUse: Set[Type.Var.Bound] =
          Type.freeBoundTyVars(te.getType :: Nil).iterator.filterNot(packable).toSet ++
            Type.freeBoundTyVars(locals.valuesIterator.toList)
        val argCheck = validateTypeConnections(
          arg,
          locals,
          globals,
          env,
          loopStack,
          packable,
          inScopeKinds,
          path / "match" / "arg"
        )

        val branchChecks = branches.toList.zipWithIndex.map { case (branch, idx) =>
          val branchPath = path / "match" / s"branch[$idx]"
          val branchLocals = patternBindingTypes(
            arg.getType,
            branch.pattern,
            env,
            inScopeKinds,
            namesInUse,
            branchPath
          )

          // each branch's type has to fit the match's type
          val branchResultTypeCheck =
            typeFitsOrFail(
              branch.expr.getType,
              te.getType,
              kindOf,
              normalizeType,
              inScopeKinds,
              Map.empty,
              Map.empty,
              branchPath,
              s"branch result type mismatch: expected ${te.getType.show}, got ${branch.expr.getType.show}"
            ).void

          branchLocals.andThen { localsFromPattern =>
            val outerScope = locals ++ localsFromPattern
            val branchCheck = branch.guardNode match {
              case None =>
                validateTypeConnections(
                  branch.expr,
                  outerScope,
                  globals,
                  env,
                  loopStack,
                  packable,
                  inScopeKinds,
                  branchPath / "body"
                )
              case Some(TypedExpr.BoolGuard(guard)) =>
                val guardTypeCheck =
                  if (guard.getType.sameAs(Type.BoolType)) typeValidationPass
                  else
                    typeValidationFail(
                      branchPath / "guard",
                      s"guard must be Bool, got ${guard.getType.show}"
                    )
                (
                  guardTypeCheck ::
                    validateTypeConnections(
                      guard,
                      outerScope,
                      globals,
                      env,
                      loopStack,
                      packable,
                      inScopeKinds,
                      branchPath / "guard"
                    ) :: Nil
                ).sequence_ *> validateTypeConnections(
                  branch.expr,
                  outerScope,
                  globals,
                  env,
                  loopStack,
                  packable,
                  inScopeKinds,
                  branchPath / "body"
                )
              case Some(TypedExpr.MatchGuard(argExpr, pattern, guardOpt)) =>
                val guardPath = branchPath / "guard"
                val argExprCheck = validateTypeConnections(
                  argExpr,
                  outerScope,
                  globals,
                  env,
                  loopStack,
                  packable,
                  inScopeKinds,
                  guardPath / "arg"
                )
                patternBindingTypes(
                  argExpr.getType,
                  pattern,
                  env,
                  inScopeKinds,
                  namesInUse ++ Type.freeBoundTyVars(
                    outerScope.valuesIterator.toList
                  ),
                  guardPath / "pattern"
                ).andThen { localsFromGuard =>
                  val innerScope = outerScope ++ localsFromGuard
                  val innerGuardCheck =
                    guardOpt.traverse_ { guard =>
                      val guardTypeCheck =
                        if (guard.getType.sameAs(Type.BoolType)) typeValidationPass
                        else
                          typeValidationFail(
                            guardPath / "inner_guard",
                            s"guard must be Bool, got ${guard.getType.show}"
                          )
                      (
                        guardTypeCheck ::
                          validateTypeConnections(
                            guard,
                            innerScope,
                            globals,
                            env,
                            loopStack,
                            packable,
                            inScopeKinds,
                            guardPath / "inner_guard"
                          ) :: Nil
                      ).sequence_
                    }
                  (
                    argExprCheck ::
                      innerGuardCheck :: Nil
                  ).sequence_ *> validateTypeConnections(
                    branch.expr,
                    innerScope,
                    globals,
                    env,
                    loopStack,
                    packable,
                    inScopeKinds,
                    branchPath / "body"
                  )
                }
            }

            (branchResultTypeCheck :: branchCheck :: Nil).sequence_
          }
        }

        (argCheck :: branchChecks).sequence_
    }
    Eval.now(checked)
  }

  private def validateLetList[A](
      pack: PackageName,
      lets: List[(Identifier.Bindable, RecursionKind, TypedExpr[A])],
      fullTypeEnv: TypeEnv[Kind.Arg],
      globalValues: Map[(PackageName, Identifier), Type],
      stage: String
  ): TypeValidation[Unit] = {
    val localNames = lets.iterator.map { case (n, _, te) => (n, te.getType) }.toMap
    lazy val bindingNames =
      Type.freeBoundTyVars((localNames.valuesIterator ++ globalValues.valuesIterator).toList)

    lets.map { case (name, _, te) =>
      given ApplicationTypeNames = new ApplicationTypeNames(te.allBound.toSet ++ bindingNames)
      val path = Chain.one(stage) / pack.asString / name.sourceCodeRepr
      (
        validateTypedExprInvariants(te, path) ::
          validateTypeConnections(
            te,
            Locals(localNames, Set.empty),
            globalValues,
            fullTypeEnv,
            Nil,
            Set.empty,
            Map.empty,
            path
          ) :: Nil
      ).sequence_
    }.sequence_
  }

  private def allTypeEnvOfPackageMap[A](
      pm: PackageMap.Typed[A]
  ): TypeEnv[Kind.Arg] =
    pm.toMap.valuesIterator.foldLeft(TypeEnv.empty: TypeEnv[Kind.Arg]) {
      (acc, pack) =>
        acc ++ pack.types
    }

  private def lowerPackageMap[A](
      pm: PackageMap.Typed[A]
  ): PackageMap.Typed[A] =
    PackageMap.fromIterable(
      pm.toMap.valuesIterator.map { pack =>
        val (prog, impMap) = pack.program
        val loweredLets = TypedExprLoopRecurLowering.lowerAll(prog.lets)
        pack.copy(program = (prog.copy(lets = loweredLets), impMap))
      }.toList
    )

  private def normalizePackageMap[A: cats.Eq](
      pm: PackageMap.Typed[A]
  ): PackageMap.Typed[A] = {
    val fullTypeEnv = allTypeEnvOfPackageMap(pm)
    PackageMap.fromIterable(
      pm.toMap.valuesIterator.map { pack =>
        val (prog, impMap) = pack.program
        val normalizedLets =
          TypedExprNormalization.normalizeAll(pack.name, prog.lets, fullTypeEnv)
        pack.copy(program = (prog.copy(lets = normalizedLets), impMap))
      }.toList
    )
  }

  def validateTypes[A](
      te: TypedExpr[A],
      names: Map[TypedExpr.Name[A], Type],
      env: TypeEnv[Kind.Arg]
  ): ValidatedNec[TypeValidationError, Unit] = {
    val localNames =
      names.iterator.collect { case (TypedExpr.Local(n, _, _), t) =>
        (n, t)
      }.toMap
    val globalNames =
      names.iterator.collect { case (TypedExpr.Global(p, n, _, _), t) =>
        ((p, n), t)
      }.toMap

    given ApplicationTypeNames = new ApplicationTypeNames(
      te.allBound.toSet ++ Type.freeBoundTyVars(
        names.valuesIterator.toList ::: globalValuesFromTypeEnv(env).valuesIterator.toList
      )
    )
    val path = Chain.one("typed-expr")
    (
      validateTypedExprInvariants(te, path) ::
        validateTypeConnections(
          te,
          Locals(localNames, Set.empty),
          globalNames,
          env,
          Nil,
          Set.empty,
          Map.empty,
          path
        ) :: Nil
    ).sequence_
  }

  def validatePackageMap[A](
      pm: PackageMap.Typed[A],
      stage: String = "package-map"
  ): ValidatedNec[TypeValidationError, Unit] = {
    val packs = pm.toMap.values.toList
    validatePackagesInEnv(packs, packs, stage)
  }

  def validatePackagesInEnv[A, B](
      packs: List[Package.Typed[A]],
      envPacks: List[Package.Typed[B]],
      stage: String
  ): ValidatedNec[TypeValidationError, Unit] = {
    val envPackageMap = PackageMap.fromIterable(envPacks)
    val fullTypeEnv = allTypeEnvOfPackageMap(envPackageMap)
    val globalValues =
      globalValuesFromTypeEnv(fullTypeEnv) ++ envPacks.iterator.flatMap { pack =>
        letGlobalValues(pack.name, pack.lets)
      }.toMap

    packs.map { pack =>
      validateLetList(pack.name, pack.lets, fullTypeEnv, globalValues, stage)
    }.sequence_
  }

  def assertPackageMapTypeConnections[A](
      pm: PackageMap.Typed[A],
      stage: String
  ): Unit =
    assertTypeValidationResult(stage, validatePackageMap(pm, stage))

  def assertRewritePipelineTypeConnections[A: cats.Eq](
      unoptimized: PackageMap.Typed[A]
  ): Unit = {
    assertPackageMapTypeConnections(unoptimized, "unoptimized")
    val lowered = lowerPackageMap(unoptimized)
    assertPackageMapTypeConnections(lowered, "loop/recur lowered")
    val normalized = normalizePackageMap(lowered)
    assertPackageMapTypeConnections(normalized, "typed expr normalization")
  }

  def normalizeWithRewriteValidation(
      pack: PackageName,
      fullTypeEnv: TypeEnv[Kind.Arg],
      unoptimized: Program[
        TypeEnv[Kind.Arg],
        TypedExpr[Declaration],
        List[Statement]
      ]
  ): Program[TypeEnv[Kind.Arg], TypedExpr[Declaration], List[Statement]] = {
    val unoptGlobals =
      globalValuesFromTypeEnv(fullTypeEnv) ++ letGlobalValues(pack, unoptimized.lets)
    assertTypeValidationResult(
      "unoptimized",
      validateLetList(pack, unoptimized.lets, fullTypeEnv, unoptGlobals, "unoptimized")
    )

    val loweredLets = TypedExprLoopRecurLowering.lowerAll(unoptimized.lets)
    val loweredGlobals =
      globalValuesFromTypeEnv(fullTypeEnv) ++ letGlobalValues(pack, loweredLets)
    assertTypeValidationResult(
      "loop/recur lowered",
      validateLetList(
        pack,
        loweredLets,
        fullTypeEnv,
        loweredGlobals,
        "loop/recur lowered"
      )
    )

    val normalizedLets =
      TypedExprNormalization.normalizeAll(pack, loweredLets, fullTypeEnv)
    val normalizedGlobals =
      globalValuesFromTypeEnv(fullTypeEnv) ++ letGlobalValues(pack, normalizedLets)
    assertTypeValidationResult(
      "typed expr normalization",
      validateLetList(
        pack,
        normalizedLets,
        fullTypeEnv,
        normalizedGlobals,
        "typed expr normalization"
      )
    )

    unoptimized.copy(lets = normalizedLets)
  }

}
