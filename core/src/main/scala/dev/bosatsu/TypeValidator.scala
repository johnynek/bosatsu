package dev.bosatsu

import cats.Eval
import cats.data.{Chain, NonEmptyList, Validated, ValidatedNec}
import dev.bosatsu.rankn._
import Identifier.Constructor

import cats.syntax.all._

object TypeValidator {
  import ExistentialLets.Locals

  object TypeValidation {
    type Path = Chain[String]
    final case class Error(path: Path, message: String) {
      override def toString: String =
        s"${path.iterator.mkString("/")}: $message"
    }
    type Result[+A] = ValidatedNec[Error, A]

    val pass: Result[Unit] =
      Validated.validNec(())

    def fail[A](path: Path, message: String): Result[A] =
      Validated.invalidNec(Error(path, message))
  }

  type TypeValidationError = TypeValidation.Error
  type TypeValidation[+A] = TypeValidation.Result[A]

  implicit final private class PathOps(private val path: TypeValidation.Path)
      extends AnyVal {
    def /(name: String): TypeValidation.Path = path ++ Chain.one(name)
  }

  private case class LoopContext(argTypes: List[Type], recurType: Type)

  /** How an annotation has to justify its widening.
    *
    * A tree that inference or a rewrite has just built records a proof on every
    * annotation. Checking it with Recorded replays those proofs and searches
    * for none, and an annotation without a proof is an error: some step dropped
    * it.
    *
    * A tree read from a package has no proofs, since a package stores none.
    * Checking it with Searched finds each one again from the two types and
    * replays what it finds.
    *
    * A pattern never records a proof. Matching the type it annotates against
    * its annotation gives one for either kind of tree (PatternProof.matched),
    * and only Searched looks further.
    */
  enum Evidence derives CanEqual {
    case Recorded, Searched
  }

  private val typeValidationPass: TypeValidation[Unit] =
    TypeValidation.pass

  private def typeValidationFail(
      path: TypeValidation.Path,
      message: String
  ): TypeValidation[Unit] =
    TypeValidation.fail(path, message)

  private def same(
      a: Type,
      b: Type,
      kinds: Type => Option[Kind],
      env: TypeEnv[Kind.Arg]
  ): Boolean =
    a.sameAs(b) || SubtypeProof.prenexEquivalent(
      a,
      b,
      kinds,
      env.normalizeAliasHead
    )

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
        TypeValidation
          .Error(path, Option(err.getMessage).getOrElse(err.toString))
      )
      .toValidatedNec
      .void

  private def globalValuesFromTypeEnv(
      env: TypeEnv[Kind.Arg]
  ): Map[(PackageName, Identifier), Type] =
    env.referencedPackages.iterator.flatMap { p =>
      env.localValuesOf(p).iterator.map { case (n, t) =>
        ((p, n: Identifier), t)
      }
    }.toMap

  private def letGlobalValues[A](
      pack: PackageName,
      lets: List[(Identifier.Bindable, RecursionKind, TypedExpr[A])]
  ): Map[(PackageName, Identifier), Type] =
    lets.iterator.map { case (n, _, te) =>
      ((pack, n: Identifier), te.getType)
    }.toMap

  /** A type hidden from a pattern (see `patternBindingTypes`). */
  private enum HiddenType derives CanEqual {
    def at: TypeValidation.Path
    // the type parameter `param` of the constructor matched at `at`
    case ConstructorParam(at: TypeValidation.Path, param: Type.Var.Bound)
    // an outer existential named `name` of a type being matched
    case Existential(at: TypeValidation.Path, name: Type.Var.Bound)
  }

  /** A pattern annotation at `at` names `hidden` with the type variable `name`.
    */
  final private case class Unpack(
      name: Type.Var.Bound,
      kind: Kind,
      hidden: HiddenType,
      instantiations: Map[Type.Var.Bound, Type],
      at: TypeValidation.Path
  )

  final private class PackingSlot {
    var used = false
  }
  private type Packable = Map[Type.Var.Bound, PackingSlot]

  /** The types of the names `pat` binds when it matches a `scrutineeType`.
    *
    * A constructor's own type parameter, such as `b` in
    * `Mapped[b](prev: FreeF[b], fn: b -> a)`, hides a type the value chose.
    * Inference unpacks it to a fresh type variable and annotates each field
    * pattern with it (`Mapped(prev: FreeF[x], fn: x -> a)`). That type leaves
    * the match only as far as a Generic that binds `x` with `exists` and packs
    * it again, with no function in between (Infer's checkUnpackEscape), so its
    * name has to be fresh. No other hidden type in the pattern gets the same
    * name. The name isn't free in the scrutinee's type or in `namesInUse`: the
    * types of the locals in scope, and the match's type unless such a Generic
    * binds the name (`packable` in validateTypeConnections). Otherwise the
    * branch could use the hidden type as some other type. One hidden type may
    * get more than one name: the branch then knows less, which is safe.
    *
    * An escaping name identifies one hidden type on each execution path.
    * Mutually exclusive match branches can pack different witnesses.
    *
    * The fields of a constructor pattern quantify its type parameters as
    * existentials. A field annotation opens some of those slots. The tree does
    * not say which: matching the field's type against the annotation gives the
    * slots and the proof (PatternProof.matched), and the proof is then checked
    * like a recorded one. The slots have names distinct from everything above
    * them, and `pending` maps each one still to be unpacked to the hidden type
    * it stands for.
    */
  private def patternBindingTypes(
      scrutineeType: Type,
      pat: Pattern[(PackageName, Constructor), Type],
      env: TypeEnv[Kind.Arg],
      boundKinds: Map[Type.Var.Bound, Kind],
      namesInUse: => Set[Type.Var.Bound],
      escaping: => Packable,
      knownSlots: => Map[Type.Var.Bound, Type.Var.Bound],
      path: TypeValidation.Path
  )(using
      checker: SubtypeProof.Checker,
      search: ProofSearch,
      required: Evidence
  ): TypeValidation[
    (Map[Identifier.Bindable, Type], Map[Type.Var.Bound, Kind])
  ] = {
    type Bindings = Map[Identifier.Bindable, Type]
    type Matched = (Bindings, List[Unpack])
    val normalizeType = Type.rewriteDeep(env.normalizeAliasHead)
    val noMatches: Matched = (Map.empty, Nil)

    def binds(bindings: Bindings): TypeValidation[Matched] =
      Validated.validNec((bindings, Nil))

    def mergeBindings(
        at: TypeValidation.Path,
        left: TypeValidation[Matched],
        right: TypeValidation[Matched]
    ): TypeValidation[Matched] =
      left.product(right).andThen {
        case ((lbindings, lunpacks), (rbindings, runpacks)) =>
          val collisions = lbindings.keySet & rbindings.keySet
          val collisionValid =
            collisions.toList.sortBy(_.sourceCodeRepr).traverse_ { name =>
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

    // the field types, and the hidden types of the constructor's own type
    // parameters by the existentials that stand for them in the field types
    def constructorArgTypes(
        at: TypeValidation.Path,
        expectedType: Type,
        pack: PackageName,
        cons: Constructor,
        pending: Map[Type.Var.Bound, HiddenType],
        kinds: Map[Type.Var.Bound, Kind]
    ): TypeValidation[List[(Type, Map[Type.Var.Bound, HiddenType])]] =
      env.typeConstructors.get((pack, cons)) match {
        case None =>
          TypeValidation.fail(
            at,
            s"unknown constructor ${pack.asString}::${cons.sourceCodeRepr}"
          )
        case Some(info) =>
          PatternProof.fields(
            normalizeType(expectedType),
            info,
            kinds.keySet ++ pending.keySet,
            checker.kindIn(kinds),
            env.normalizeAliasHead
          ) match {
            case None =>
              TypeValidation.fail(
                at,
                s"constructor ${pack.asString}::${cons.sourceCodeRepr} does not match scrutinee type ${expectedType.show}"
              )
            case Some(fields) =>
              val outer = fields.outer.map { n =>
                n -> pending.getOrElse(n, HiddenType.Existential(at, n))
              }
              val hidden = fields.constructor.map { case (param, renamed) =>
                renamed -> HiddenType.ConstructorParam(at, param)
              }.toMap
              val projected = outer.toMap ++ hidden
              Validated.validNec(
                fields.items.map(f =>
                  (f.tpe, projected.filter(kv => f.inherited(kv._1)))
                )
              )
          }
      }

    def loop(
        expectedType: Type,
        pattern: Pattern[(PackageName, Constructor), Type],
        at: TypeValidation.Path,
        pending: Map[Type.Var.Bound, HiddenType],
        kinds: Map[Type.Var.Bound, Kind]
    ): Eval[TypeValidation[Matched]] = Eval.defer {
      def whenValid[B](
          v: TypeValidation[B]
      )(f: B => Eval[TypeValidation[Matched]]) =
        v match {
          case Validated.Valid(b)        => f(b)
          case Validated.Invalid(errors) => Eval.now(Validated.Invalid(errors))
        }
      pattern match {
        case Pattern.WildCard =>
          Eval.now(Validated.validNec(noMatches))
        case Pattern.Literal(lit) =>
          val tpe = Type.getTypeOf(lit)
          Eval.now(
            if (same(expectedType, tpe, checker.kindIn(kinds), env))
              Validated.validNec(noMatches)
            else
              TypeValidation.fail(
                at,
                s"literal pattern expects ${tpe.show}, got ${expectedType.show}"
              )
          )

        case Pattern.Var(name) =>
          Eval.now(binds(Map(name -> expectedType)))

        case Pattern.Named(name, inner) =>
          val binding = PatternProof.singleton(inner).flatMap {
            case (pkg, cons) => env.getValue(pkg, cons)
          }
          loop(expectedType, inner, at / "named", pending, kinds)
            .map(
              mergeBindings(
                at,
                binds(Map(name -> binding.getOrElse(expectedType))),
                _
              )
            )

        case Pattern.StrPat(parts) =>
          val strCheck =
            if (same(expectedType, Type.StrType, checker.kindIn(kinds), env))
              typeValidationPass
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
          Eval.now(strCheck *> mergedParts)

        case Pattern.ListPat(parts) =>
          PatternProof.listItem(normalizeType(expectedType)) match {
            case None =>
              Eval.now(
                TypeValidation.fail(
                  at,
                  s"list pattern expects List scrutinee, got ${expectedType.show}"
                )
              )
            case Some(itemType) =>
              val partChecks = parts.toList.zipWithIndex.map {
                case (Pattern.ListPart.WildList, _) =>
                  Eval.now(
                    Validated.validNec(noMatches): TypeValidation[Matched]
                  )
                case (Pattern.ListPart.NamedList(name), _) =>
                  Eval.now(binds(Map(name -> expectedType)))
                case (Pattern.ListPart.Item(inner), idx) =>
                  loop(
                    itemType,
                    inner,
                    at / "list" / s"item[$idx]",
                    pending,
                    kinds
                  )
              }
              partChecks.sequence.map(mergeAll(at, _))
          }

        case Pattern.Annotation(inner, annType: Type) =>
          // The tree records no proof for a pattern, and needs none where
          // matching the two types gives it: which slots the annotation
          // names and which instances it picks. Only a tree that was not
          // just built is searched beyond that. Either candidate is checked
          // like a recorded certificate.
          val proof =
            if (same(expectedType, annType, checker.kindIn(kinds), env))
              Right(PatternProof.Opened.empty)
            else {
              def check(p: PatternProof) =
                p.validate(checker, expectedType, annType, kinds, normalizeType)
                  .leftMap(_.message)
              def searched = required match {
                case Evidence.Searched =>
                  search.pattern(expectedType, annType, kinds).map(check)
                case Evidence.Recorded => None
              }
              PatternProof
                .matched(
                  expectedType,
                  annType,
                  kinds,
                  normalizeType,
                  checker.kindIn
                )
                .map(check) match {
                case Some(valid @ Right(_)) => valid
                case matched                =>
                  searched
                    .orElse(matched)
                    .getOrElse(
                      Left("matching the two types gives no pattern proof")
                    )
              }
            }
          val opened = proof
            .leftMap(msg =>
              TypeValidation.Error(
                at / "annotation",
                s"pattern annotation type mismatch: ${expectedType.show} to ${(annType: Type).show}: $msg"
              )
            )
            .toValidatedNec
          whenValid(opened) { unpacked =>
            loop(
              annType,
              inner,
              at / "annotation",
              Map.empty,
              kinds ++ unpacked.slots.values
            ).map(_.map { case (bindings, innerUnpacks) =>
              val here = unpacked.slots.toList.map { case (ex, (name, kind)) =>
                Unpack(
                  name,
                  kind,
                  pending.getOrElse(ex, HiddenType.Existential(at, ex)),
                  unpacked.instantiations,
                  at / "annotation"
                )
              }
              (bindings, here ::: innerUnpacks)
            })
          }

        case Pattern.PositionalStruct((pack, cons), args) =>
          whenValid(
            constructorArgTypes(at, expectedType, pack, cons, pending, kinds)
          ) { case fieldTypes =>
            val arityCheck =
              if (args.lengthCompare(fieldTypes.length) == 0) typeValidationPass
              else
                typeValidationFail(
                  at,
                  s"constructor arg arity mismatch for ${pack.asString}::${cons.sourceCodeRepr}: expected ${fieldTypes.length}, got ${args.length}"
                )

            val argChecks = args.toList
              .zip(fieldTypes)
              .zipWithIndex
              .map { case ((innerPat, (argType, hidden)), idx) =>
                loop(argType, innerPat, at / s"arg[$idx]", hidden, kinds)
              }
            argChecks.sequence.map(checks => arityCheck *> mergeAll(at, checks))
          }

        case Pattern.Union(head, rest) =>
          val branchChecks = (head :: rest.toList).zipWithIndex.map {
            case (innerPat, idx) =>
              loop(expectedType, innerPat, at / s"union[$idx]", pending, kinds)
          }
          branchChecks.sequence.map(_.sequence.andThen { matched =>
            val expectedNames =
              matched.headOption.map(_._1.keySet).getOrElse(Set.empty)
            val sameNameChecks =
              matched.zipWithIndex.drop(1).map { case ((m, _), idx) =>
                if (m.keySet == expectedNames) typeValidationPass
                else
                  typeValidationFail(
                    at / s"union[$idx]",
                    s"union branch binders differ: expected ${expectedNames.map(_.sourceCodeRepr).toList.sorted.mkString(", ")}, got ${m.keySet.map(_.sourceCodeRepr).toList.sorted.mkString(", ")}"
                  )
              }
            // Every alternative binds the same names, and the branch sees
            // each at the type all of them allow (PatternProof.unionBinding).
            val mergedMaps = matched.foldLeft(
              Validated.validNec(noMatches): TypeValidation[Matched]
            ) { case (acc, (bindings, unpacks)) =>
              acc.andThen { case (seen, seenUnpacks) =>
                bindings.toList
                  .sortBy(_._1.sourceCodeRepr)
                  .traverse { case (name, tpe) =>
                    seen.get(name) match {
                      case None           => Validated.validNec(name -> tpe)
                      case Some(existing) =>
                        PatternProof.unionBinding(existing, tpe) match {
                          case Some(both) => Validated.validNec(name -> both)
                          case None       =>
                            TypeValidation.fail(
                              at / name.sourceCodeRepr,
                              s"pattern binding type mismatch: existing ${existing.show}, new ${tpe.show}"
                            )
                        }
                    }
                  }
                  .map(merged => (seen ++ merged, seenUnpacks ::: unpacks))
              }
            }
            sameNameChecks.sequence_ *> mergedMaps
          })
      }
    }

    lazy val originalSlots = knownSlots
    lazy val namesTaken: Set[Type.Var.Bound] =
      Type.freeBoundTyVars(scrutineeType :: Nil).toSet ++ namesInUse

    // A hidden slot beneath a forall can depend on its instantiation. Fields
    // from a single unpack must agree wherever both specify that universal.
    def consistentInstances(unpacks: List[Unpack]): TypeValidation[Unit] = {
      val sameType = same(_, _, checker.kindIn(boundKinds), env)
      PatternProof.conflict(
        unpacks.map(u => (u.hidden.at, u.instantiations.toList)),
        sameType
      ) match {
        case None                   => typeValidationPass
        case Some((owner, n, t, w)) =>
          // point at the unpack that gave the second type
          val at = unpacks.collectFirst {
            case u
                if (u.hidden.at === owner) && u.instantiations
                  .get(n)
                  .exists(!sameType(t, _)) =>
              u.at
          }
          typeValidationFail(
            at.getOrElse(owner),
            s"fields instantiate ${n.name} at both ${t.show} and ${w.show}"
          )
      }
    }

    def checkUnpacks(unpacks: List[Unpack]): TypeValidation[Unit] =
      unpacks.groupBy(_.name).toList.sortBy(_._1.name).traverse_ {
        case (name, group) =>
          val u = group.head
          if (
            group
              .exists(other => other.hidden != u.hidden || other.kind != u.kind)
          )
            typeValidationFail(
              u.at,
              s"pattern names different hidden types with the same type variable ${name.name}"
            )
          else if (
            u.hidden match {
              case HiddenType.Existential(owner, slot) =>
                (owner === path) && originalSlots.get(slot).contains(name)
              case _ => false
            }
          ) typeValidationPass
          else if (namesTaken(name))
            typeValidationFail(
              u.at,
              s"pattern names a hidden type with ${name.name}, which already names a type here"
            )
          else
            escaping.get(name) match {
              case Some(slot) if slot.used =>
                typeValidationFail(
                  u.at,
                  s"another match already supplied the hidden type ${name.name}"
                )
              case Some(slot) =>
                slot.used = true
                typeValidationPass
              case None => typeValidationPass
            }
      }

    loop(scrutineeType, pat, path, Map.empty, boundKinds).value.andThen {
      case (bindings, unpacks) =>
        (consistentInstances(unpacks) *> checkUnpacks(unpacks)).as(
          (bindings, boundKinds ++ unpacks.map(u => u.name -> u.kind))
        )
    }
  }

  /** Check that the types in `te` connect.
    *
    * `packable` are the type variables in scope that an enclosing Generic binds
    * with `exists`, with no function between it and `te` whose type has them. A
    * pattern can name a constructor's hidden type with one of them and let that
    * type leave the match, since the Generic packs it again (see
    * patternBindingTypes).
    */
  private def validateTypeConnections[A](
      te: TypedExpr[A],
      locals: Locals,
      globals: Map[(PackageName, Identifier), Type],
      env: TypeEnv[Kind.Arg],
      loopStack: List[LoopContext],
      packable: Packable,
      boundKinds: Map[Type.Var.Bound, Kind],
      path: TypeValidation.Path
  )(using SubtypeProof.Checker, ProofSearch, Evidence): TypeValidation[Unit] =
    validateTypeConnectionsStep(
      te,
      locals,
      globals,
      env,
      loopStack,
      packable,
      boundKinds,
      path
    ).value

  private def rootExists(t: Type, env: TypeEnv[Kind.Arg]): Option[Type.Exists] =
    env.normalizeAliasHead(t) match {
      case ex: Type.Exists => Some(ex)
      case _               => None
    }

  private def validateTypeConnectionsStep[A](
      te: TypedExpr[A],
      locals: Locals,
      globals: Map[(PackageName, Identifier), Type],
      env: TypeEnv[Kind.Arg],
      loopStack: List[LoopContext],
      packable: Packable,
      boundKinds: Map[Type.Var.Bound, Kind],
      path: TypeValidation.Path
  )(using
      checker: SubtypeProof.Checker,
      search: ProofSearch,
      required: Evidence
  ): Eval[TypeValidation[Unit]] = Eval.defer {
    lazy val kindOf = checker.kindIn(boundKinds)

    def connected(
        a: Type,
        b: Type,
        at: TypeValidation.Path,
        message: => String
    ): TypeValidation[Unit] =
      if (same(a, b, kindOf, env)) typeValidationPass
      else typeValidationFail(at, message)
    // All checks are directional: left side widens into right side.
    type Check = Eval[TypeValidation[Unit]]
    def child(expr: TypedExpr[A], at: TypeValidation.Path): Check =
      validateTypeConnectionsStep(
        expr,
        locals,
        globals,
        env,
        loopStack,
        packable,
        boundKinds,
        at
      )
    def all(checks: List[Check]): Check = checks.sequence.map(_.sequence_)
    def whenValid[B](result: TypeValidation[B])(next: B => Check): Check =
      result match {
        case Validated.Valid(b)        => next(b)
        case Validated.Invalid(errors) => Eval.now(Validated.Invalid(errors))
      }

    te match {
      // The RHS supplies the leading existential slots. The Generic puts
      // names on them in the continuation and closes its result type.
      case TypedExpr.Let(
            name,
            source,
            gen @ TypedExpr.Generic(
              TypedExpr.Quantification.Exists(vars),
              body
            ),
            RecursionKind.NonRecursive,
            _
          ) if rootExists(source.getType, env).nonEmpty =>
        val sourceType = source.getType
        val names = vars.iterator.map(_._1).toSet
        val fresh =
          names.size == vars.length && !names.exists(boundKinds.contains) &&
            !Type.freeBoundTyVars(locals.valuesIterator.toList).exists(names) &&
            !source.freeTyVars
              .collect { case b: Type.Var.Bound => b }
              .exists(names)
        val sourceCheck = child(source, path / "package")
        val opened =
          if (fresh)
            ExistentialLets
              .opening(sourceType, env.normalizeAliasHead)
              .flatMap(ExistentialLets.payload(_, vars))
          else None
        val bodyCheck = opened match {
          case Some(payload) =>
            validateTypeConnectionsStep(
              body,
              locals.open(name, payload, sourceType, vars.toList),
              globals,
              env,
              loopStack,
              packable -- names,
              boundKinds ++ vars.iterator,
              path / "opened"
            )
          case _ =>
            // An ordinary let may return an unrelated Generic. The name can
            // still be used at the original package type in that continuation.
            validateTypeConnectionsStep(
              gen,
              locals.open(name, sourceType, sourceType, Nil),
              globals,
              env,
              loopStack,
              packable,
              boundKinds,
              path / "body"
            )
        }
        (sourceCheck, bodyCheck).mapN(_ *> _)

      case TypedExpr.Generic(quant, in) =>
        // A binder may shadow another binder in the tree, but cannot rename
        // the type of an outer local, loop parameter, or open package.
        val (body, vars) =
          if (quant.vars.exists(bk => boundKinds.contains(bk._1))) {
            val (rename, fresh) =
              Type.unshadow(quant.vars, boundKinds.keySet ++ in.allBound)
            (TypedExpr.substituteTypeVar(in, rename), fresh)
          } else (in, quant.vars)
        val (foralls, existentials) = vars.toList.splitAt(quant.forallList.size)
        val expected =
          Type.quantify(quant.forallList, quant.existList, in.getType)
        val quantCheck =
          if (te.getType.sameAs(expected)) typeValidationPass
          else
            typeValidationFail(
              path,
              s"generic quantification type mismatch: expected ${expected.show}, got ${te.getType.show}"
            )
        validateTypeConnectionsStep(
          body,
          locals,
          globals,
          env,
          loopStack,
          packable -- foralls.iterator.map(_._1) ++
            existentials.iterator.map { case (b, _) => b -> new PackingSlot },
          boundKinds ++ vars.iterator,
          path / "generic"
        ).map(quantCheck *> _)

      case TypedExpr.Annotation(term, tpe, evidence) =>
        // A recorded proof is replayed as it is. Where none is recorded and
        // none has to be, find one again from the two types and replay that.
        def judgment = s"${term.getType.show} <: ${tpe.show}"
        val proof = (evidence.proofOption, required) match {
          case (Some(recorded), _)       => Right(recorded)
          case (None, Evidence.Recorded) =>
            Left(s"annotation has no recorded proof: $judgment")
          case (None, Evidence.Searched) =>
            search
              .subtype(term.getType, tpe, boundKinds)
              .toRight(s"no annotation proof found: $judgment")
        }
        val evidenceCheck = proof match {
          case Left(message) => typeValidationFail(path, message)
          case Right(p)      =>
            checker.validate(p, term.getType, tpe, boundKinds) match {
              case Right(())     => typeValidationPass
              case Left(failure) =>
                typeValidationFail(
                  path,
                  s"invalid annotation proof: ${failure.message}"
                )
            }
        }
        child(term, path / "annotation").map(evidenceCheck *> _)

      case TypedExpr.AnnotatedLambda(args, body, _) =>
        val argsMap = args.iterator.toMap
        // A parameter's type can only name type variables that are bound
        // around the lambda. One that names another could be captured by a
        // Generic inside the body: in `(x: a) -> (forall a. x)` the inner
        // binder would make x a value of every type.
        val unbound = Type
          .freeBoundTyVars(args.toList.map(_._2))
          .filterNot(boundKinds.contains)
        val scopeCheck =
          if (unbound.isEmpty) typeValidationPass
          else
            typeValidationFail(
              path,
              s"lambda parameter types name type variables that are not in scope: ${unbound.map(_.name).mkString(", ")}"
            )
        validateTypeConnectionsStep(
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
          boundKinds,
          path / "lambda"
        ).map(scopeCheck *> _)

      case TypedExpr.Local(name, tpe, _) =>
        Eval.now(locals.get(name) match {
          case Some(expected) if locals.packages.contains(name) =>
            if (
              same(expected, tpe, kindOf, env) || same(
                locals.packages(name).tpe,
                tpe,
                kindOf,
                env
              )
            ) typeValidationPass
            else
              typeValidationFail(
                path,
                s"local type mismatch for ${name.sourceCodeRepr}: expected ${expected.show}, got ${tpe.show} (unpacking requires a fresh binder of the declared kind)"
              )
          case Some(expected) =>
            // the binding's type has to fit the type the reference has
            connected(
              expected,
              tpe,
              path,
              s"local type mismatch for ${name.sourceCodeRepr}: expected ${expected.show}, got ${tpe.show}"
            )
          case None =>
            typeValidationFail(
              path,
              s"unbound local ${name.sourceCodeRepr} with type ${tpe.show}"
            )
        })

      case TypedExpr.Global(pack, name, tpe, _) =>
        Eval.now(
          globals.get((pack, name)).orElse(env.getValue(pack, name)) match {
            case Some(expected) =>
              // the global's type has to fit the type the reference has
              connected(
                expected,
                tpe,
                path,
                s"global type mismatch for ${pack.asString}::${name.sourceCodeRepr}: expected ${expected.show}, got ${tpe.show}"
              )
            case None =>
              typeValidationFail(
                path,
                s"unknown global ${pack.asString}::${name.sourceCodeRepr} with type ${tpe.show}"
              )
          }
        )

      case TypedExpr.App(fn, args, result, _) =>
        val arrow: Type = Type.Fun(args.map(_.getType), result)
        val boundary =
          if (
            SubtypeProof.sameArrow(
              fn.getType,
              arrow,
              kindOf,
              env.normalizeAliasHead
            )
          ) typeValidationPass
          else
            typeValidationFail(
              path,
              s"application type mismatch: expected ${fn.getType.show}, got ${arrow.show}"
            )
        val children = args.toList.zipWithIndex.map { case (arg, idx) =>
          child(arg, path / "app" / s"arg[$idx]")
        }
        all(child(fn, path / "app" / "fn") :: children).map(_ *> boundary)

      case TypedExpr.Let(arg, expr, in, rec, _) =>
        val exprLocals =
          if (rec.isRecursive) locals.updated(arg, expr.getType)
          else locals
        val inLocals = locals.updated(arg, expr.getType)

        all(
          validateTypeConnectionsStep(
            expr,
            exprLocals,
            globals,
            env,
            loopStack,
            packable,
            boundKinds,
            path / "let" / arg.sourceCodeRepr / "expr"
          ) ::
            validateTypeConnectionsStep(
              in,
              inLocals,
              globals,
              env,
              loopStack,
              packable,
              boundKinds,
              path / "let" / arg.sourceCodeRepr / "in"
            ) :: Nil
        )

      case TypedExpr.Loop(args, body, _) =>
        val initChecks = args.toList.zipWithIndex.map { case ((_, init), idx) =>
          validateTypeConnectionsStep(
            init,
            locals,
            globals,
            env,
            loopStack,
            packable,
            boundKinds,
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
        val bodyChecks = validateTypeConnectionsStep(
          body,
          locals ++ argTypes,
          globals,
          env,
          LoopContext(argTypes.map(_._2), te.getType) :: loopStack,
          packable,
          boundKinds,
          path / "loop" / "body"
        )

        all(initChecks :+ bodyChecks).map(duplicateCheck *> _)

      case TypedExpr.Recur(args, tpe, _) =>
        val argChecks = args.toList.zipWithIndex.map { case (arg, idx) =>
          validateTypeConnectionsStep(
            arg,
            locals,
            globals,
            env,
            loopStack,
            packable,
            boundKinds,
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
                    connected(
                      got.getType,
                      expected,
                      path / "recur" / s"arg[$idx]",
                      s"recur arg type mismatch: expected ${expected.show}, got ${got.getType.show}"
                    )
                }
              val recurTypeCheck =
                connected(
                  loopType,
                  tpe,
                  path,
                  s"recur result type mismatch: expected ${loopType.show}, got ${tpe.show}"
                )
              (arityCheck :: recurTypeCheck :: argTypeChecks).sequence_
          }

        all(argChecks).map(recurChecks *> _)

      case TypedExpr.Literal(lit, tpe, _) =>
        val expected = Type.getTypeOf(lit)
        Eval.now(
          connected(
            tpe,
            expected,
            path,
            s"literal type mismatch: expected ${expected.show}, got ${tpe.show}"
          )
        )

      case TypedExpr.Match(arg, branches, _) =>
        // the type variables a pattern can't name a hidden type with, besides
        // those of the type it matches (see patternBindingTypes). The match's
        // type can have a packable one: inference lets a pattern's hidden type
        // leave the match as far as the Generic quantifyFree puts around it.
        lazy val resultNames = Type.freeBoundTyVars(te.getType :: Nil).toSet
        lazy val namesInUse: Set[Type.Var.Bound] =
          (resultNames -- packable.keySet) ++
            Type.freeBoundTyVars(locals.valuesIterator.toList)
        // A match can inspect the original package after the let has named its
        // payload. Replay those recorded slots against this spelling of the
        // scrutinee before allowing the pattern to reuse their names.
        def knownSlots(
            arg: TypedExpr[A],
            bindings: Locals
        ): Map[Type.Var.Bound, Type.Var.Bound] =
          arg match {
            case TypedExpr.Local(n, t, _) =>
              (for {
                packed <- bindings.packages.get(n)
                slots <- NonEmptyList.fromList(packed.slots)
                ex <- ExistentialLets.opening(t, env.normalizeAliasHead)
                payload <- ExistentialLets.payload(ex, slots)
                if bindings.get(n).exists(tp => same(tp, payload, kindOf, env))
                if same(t, packed.tpe, kindOf, env)
              } yield ex.vars.iterator
                .zip(slots.iterator)
                .map { case ((a, _), (b, _)) => a -> b }
                .toMap).getOrElse(Map.empty)
            case _ => Map.empty
          }
        lazy val subjectSlots = knownSlots(arg, locals)
        val argCheck = child(arg, path / "match" / "arg")

        // The scrutinee runs first. Start each alternative with the same
        // available slots, then retain any it used for subsequent expressions.
        argCheck.flatMap { argResult =>
          val available = packable.iterator.collect {
            case (b, slot) if !slot.used => b
          }.toList
          def checkBranch(branch: TypedExpr.Branch[A], idx: Int): Check =
            Eval.defer {
              val branchSlots =
                packable ++ available.iterator.map(b => b -> new PackingSlot)
              lazy val escaping = branchSlots.filter(p => resultNames(p._1))
              val branchPath = path / "match" / s"branch[$idx]"
              val branchLocals = patternBindingTypes(
                arg.getType,
                branch.pattern,
                env,
                boundKinds,
                namesInUse,
                escaping,
                subjectSlots,
                branchPath
              )

              // each branch's type has to fit the match's type
              val branchResultTypeCheck =
                connected(
                  branch.expr.getType,
                  te.getType,
                  branchPath,
                  s"branch result type mismatch: expected ${te.getType.show}, got ${branch.expr.getType.show}"
                )

              val checked = whenValid(branchLocals) {
                case (localsFromPattern, branchKinds) =>
                  val outerScope = locals ++ localsFromPattern
                  type Kinds = Map[Type.Var.Bound, Kind]
                  def check(
                      t: TypedExpr[A],
                      bindings: Locals,
                      kinds: Kinds,
                      at: TypeValidation.Path
                  ): Check =
                    validateTypeConnectionsStep(
                      t,
                      bindings,
                      globals,
                      env,
                      loopStack,
                      branchSlots,
                      kinds,
                      at
                    )
                  def body(bindings: Locals, kinds: Kinds): Check =
                    check(branch.expr, bindings, kinds, branchPath / "body")
                  def boolGuard(
                      g: TypedExpr[A],
                      bindings: Locals,
                      kinds: Kinds,
                      at: TypeValidation.Path
                  ): Check = {
                    val result = connected(
                      g.getType,
                      Type.BoolType,
                      at,
                      s"guard must be Bool, got ${g.getType.show}"
                    )
                    check(g, bindings, kinds, at).map(result *> _)
                  }

                  val branchCheck = branch.guardNode match {
                    case None => body(outerScope, branchKinds)
                    case Some(TypedExpr.BoolGuard(guard)) =>
                      (
                        boolGuard(
                          guard,
                          outerScope,
                          branchKinds,
                          branchPath / "guard"
                        ),
                        body(outerScope, branchKinds)
                      ).mapN(_ *> _)
                    case Some(TypedExpr.MatchGuard(subject, pattern, guard)) =>
                      val at = branchPath / "guard"
                      check(subject, outerScope, branchKinds, at / "arg")
                        .flatMap { subjectResult =>
                          val matched = patternBindingTypes(
                            subject.getType,
                            pattern,
                            env,
                            branchKinds,
                            namesInUse ++ Type.freeBoundTyVars(
                              outerScope.valuesIterator.toList
                            ),
                            escaping,
                            knownSlots(subject, outerScope),
                            at / "pattern"
                          )
                          whenValid(matched) {
                            case (guardBindings, guardKinds) =>
                              val inner = outerScope ++ guardBindings
                              val guards = guard.toList.map(
                                boolGuard(
                                  _,
                                  inner,
                                  guardKinds,
                                  at / "inner_guard"
                                )
                              )
                              all(guards :+ body(inner, guardKinds))
                          }.map(subjectResult *> _)
                        }
                  }

                  branchCheck.map(branchResultTypeCheck *> _)
              }
              checked.map { result =>
                available.foreach { b =>
                  if (branchSlots(b).used) packable(b).used = true
                }
                result
              }
            }

          all(branches.toList.zipWithIndex.map(checkBranch)).map(argResult *> _)
        }
    }
  }

  private def validateLetList[A](
      pack: PackageName,
      lets: List[(Identifier.Bindable, RecursionKind, TypedExpr[A])],
      fullTypeEnv: TypeEnv[Kind.Arg],
      globalValues: Map[(PackageName, Identifier), Type],
      stage: String,
      evidence: Evidence
  ): TypeValidation[Unit] = {
    val localNames = lets.iterator.map { case (n, _, te) =>
      (n, te.getType)
    }.toMap
    val proofs = new SubtypeProof.Checker(fullTypeEnv)
    val patterns = new ProofSearch(fullTypeEnv)
    lets.map { case (name, _, te) =>
      given SubtypeProof.Checker = proofs
      given ProofSearch = patterns
      given Evidence = evidence
      val path = Chain.one(stage) / pack.asString / name.sourceCodeRepr
      (
        validateTypedExprInvariants(te, path) ::
          validateTypeConnections(
            te,
            Locals(localNames, Map.empty),
            globalValues,
            fullTypeEnv,
            Nil,
            Map.empty,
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
      env: TypeEnv[Kind.Arg],
      evidence: Evidence
  ): ValidatedNec[TypeValidationError, Unit] = {
    val localNames =
      names.iterator.collect { case (TypedExpr.Local(n, _, _), t) =>
        (n, t)
      }.toMap
    val globalNames =
      names.iterator.collect { case (TypedExpr.Global(p, n, _, _), t) =>
        ((p, n), t)
      }.toMap

    given SubtypeProof.Checker = new SubtypeProof.Checker(env)
    given ProofSearch = new ProofSearch(env)
    given Evidence = evidence
    val path = Chain.one("typed-expr")
    (
      validateTypedExprInvariants(te, path) ::
        validateTypeConnections(
          te,
          Locals(localNames, Map.empty),
          globalNames,
          env,
          Nil,
          Map.empty,
          Map.empty,
          path
        ) :: Nil
    ).sequence_
  }

  def validatePackageMap[A](
      pm: PackageMap.Typed[A],
      stage: String,
      evidence: Evidence
  ): ValidatedNec[TypeValidationError, Unit] = {
    val packs = pm.toMap.values.toList
    validatePackagesInEnv(packs, packs, stage, evidence)
  }

  def validatePackagesInEnv[A, B](
      packs: List[Package.Typed[A]],
      envPacks: List[Package.Typed[B]],
      stage: String,
      evidence: Evidence
  ): ValidatedNec[TypeValidationError, Unit] = {
    val envPackageMap = PackageMap.fromIterable(envPacks)
    val fullTypeEnv = allTypeEnvOfPackageMap(envPackageMap)
    val globalValues =
      globalValuesFromTypeEnv(fullTypeEnv) ++ envPacks.iterator.flatMap { pack =>
        letGlobalValues(pack.name, pack.lets)
      }.toMap

    packs.map { pack =>
      validateLetList(
        pack.name,
        pack.lets,
        fullTypeEnv,
        globalValues,
        stage,
        evidence
      )
    }.sequence_
  }

  def assertPackageMapTypeConnections[A](
      pm: PackageMap.Typed[A],
      stage: String,
      evidence: Evidence
  ): Unit =
    assertTypeValidationResult(stage, validatePackageMap(pm, stage, evidence))

  /** Check the trees of `unoptimized`, which inference has just built, and
    * check them again after each rewrite. Every annotation has to carry its
    * proof at every stage, so a rewrite that loses one is reported.
    */
  def assertRewritePipelineTypeConnections[A: cats.Eq](
      unoptimized: PackageMap.Typed[A]
  ): Unit = {
    assertPackageMapTypeConnections(
      unoptimized,
      "unoptimized",
      Evidence.Recorded
    )
    val lowered = lowerPackageMap(unoptimized)
    assertPackageMapTypeConnections(
      lowered,
      "loop/recur lowered",
      Evidence.Recorded
    )
    val normalized = normalizePackageMap(lowered)
    assertPackageMapTypeConnections(
      normalized,
      "typed expr normalization",
      Evidence.Recorded
    )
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
      globalValuesFromTypeEnv(fullTypeEnv) ++ letGlobalValues(
        pack,
        unoptimized.lets
      )
    assertTypeValidationResult(
      "unoptimized",
      validateLetList(
        pack,
        unoptimized.lets,
        fullTypeEnv,
        unoptGlobals,
        "unoptimized",
        Evidence.Recorded
      )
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
        "loop/recur lowered",
        Evidence.Recorded
      )
    )

    val normalizedLets =
      TypedExprNormalization.normalizeAll(pack, loweredLets, fullTypeEnv)
    val normalizedGlobals =
      globalValuesFromTypeEnv(fullTypeEnv) ++ letGlobalValues(
        pack,
        normalizedLets
      )
    assertTypeValidationResult(
      "typed expr normalization",
      validateLetList(
        pack,
        normalizedLets,
        fullTypeEnv,
        normalizedGlobals,
        "typed expr normalization",
        Evidence.Recorded
      )
    )

    unoptimized.copy(lets = normalizedLets)
  }

}
