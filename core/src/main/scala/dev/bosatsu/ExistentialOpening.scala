package dev.bosatsu

import cats.{Eval, Id}
import cats.data.NonEmptyList
import cats.syntax.all._
import dev.bosatsu.rankn.Type

/** Put the opened value and its consumer in the same lexical scope. */
private[bosatsu] object ExistentialOpening {
  import TypedExpr._

  private final case class Binding[A](
      name: Identifier.Bindable,
      value: TypedExpr[A],
      opening: Option[Quantification.Opening]
  ) {
    def wrap(body: TypedExpr[A]): TypedExpr[A] = {
      val let = Let(name, value, body, RecursionKind.NonRecursive, value.tag)
      opening.fold[TypedExpr[A]](let)(Generic(_, let))
    }
  }

  private final case class Plan[A](
      value: TypedExpr[A],
      bindings: List[Binding[A]],
      closed: List[Type.Var.Bound]
  )

  def lower[A](te: TypedExpr[A]): TypedExpr[A] =
    if (TypedExpr.existsIn(te) {
      case Annotation(_, _, Some(_: PendingOpening)) => true
      case _ => false
    }) lowerPending(te)
    else te

  private def lowerPending[A](te: TypedExpr[A]): TypedExpr[A] = {
    lazy val names = Identifier.Bindable.freshSyntheticIterator(TypedExpr.allVarsSet(te :: Nil))
    lazy val used = te.allBound
    val typeNames = Iterator.from(0).map(i => Type.Var.Bound(s"$$opened$i")).filterNot(used)
    val scoped = te.traverseUp[Id] {
      case g @ Generic(quant, body) if !quant.opensValue && quant.existList.nonEmpty =>
        scope(body, quant, g, () => names.next(), () => typeNames.next()).getOrElse(g)
      case other => other
    }
    scoped.traverseUp[Id] {
      case Annotation(term, tpe, Some(_: PendingOpening)) =>
        Annotation(term, tpe, None)
      case other => other
    }
  }

  private def scope[A](
      body: TypedExpr[A],
      outer: Quantification,
      original: TypedExpr[A],
      fresh: () => Identifier.Bindable,
      freshType: () => Type.Var.Bound
  ): Option[TypedExpr[A]] = {
    val available = outer.existList.toMap
    type Result = Option[Plan[A]]

    def mentions(value: TypedExpr[A], hidden: Set[Type.Var.Bound]): Boolean =
      hidden.nonEmpty && value.freeTyVars.exists {
        case b: Type.Var.Bound => hidden(b)
        case _                 => false
      }

    def introduced(bindings: List[Binding[A]]): Iterator[Type.Var.Bound] =
      bindings.iterator.flatMap(_.opening.iterator.flatMap(_.vars.iterator.map(_._1)))

    // Evaluate an earlier operand before a later package. Its erased type
    // annotations can still be applied inside the scope of that package.
    def save(
        term: TypedExpr[A],
        later: Set[Type.Var.Bound]
    ): Eval[Option[(TypedExpr[A], List[Binding[A]])]] =
      term match {
        // Creating a lambda does not run its body. Leave the lambda under
        // any forall that binds type variables in its parameters or body.
        case AnnotatedLambda(_, _, _) =>
          Eval.now(Some((term, Nil)))
        case _ if !mentions(term, later) =>
          val name = fresh()
          Eval.now(Some((Local(name, term.getType, term.tag), List(Binding(name, term, None)))))
        case Annotation(inner, target, qev @ Some(_: SubtypeEvidence)) =>
          Eval.defer(save(inner, later)).map(_.map { case (value, bindings) =>
            (Annotation(value, target, qev), bindings)
          })
        case _ => Eval.now(None)
      }

    def sequence(terms: NonEmptyList[Plan[A]]): Eval[Option[PlanOperands[A]]] = {
      val initial = Option(PlanOperands(List.empty[TypedExpr[A]], List.empty[Binding[A]], Nil))
      terms.toList.reverse.foldLeft(Eval.now(initial)) { (prev, term) =>
        prev.flatMap {
          case Some(acc) if acc.bindings.nonEmpty =>
            save(term.value, introduced(acc.bindings).toSet).map(_.map { case (value, stored) =>
              PlanOperands(value :: acc.values, term.bindings ::: stored ::: acc.bindings,
                term.closed ::: acc.closed)
            })
          case Some(acc) =>
            Eval.now(Some(PlanOperands(term.value :: acc.values, term.bindings, term.closed ::: acc.closed)))
          case None => Eval.now(None)
        }
      }
    }

    def close(plan: Plan[A]): Option[(TypedExpr[A], List[Type.Var.Bound])] = {
      val names = introduced(plan.bindings).toList
      val hidden = names.toSet
      def hasPendingWitness(value: TypedExpr[A]): Boolean =
        TypedExpr.existsIn(value) {
          case Annotation(_, _, Some(PendingOpening(witnesses))) =>
            witnesses.exists {
              case (Type.TyVar(b: Type.Var.Bound), _) => hidden(b)
              case _ => false
            }
          case _ => false
        }

      if (names.length != hidden.size) None
      else if (names.isEmpty) Some((plan.value, plan.closed))
      else {
        val hasForwardReference = plan.bindings.foldLeft((hidden, false)) {
          case ((remaining, bad), binding) =>
            val own = binding.opening.iterator.flatMap(_.vars.iterator.map(_._1))
            (remaining -- own, bad || mentions(binding.value, remaining) || hasPendingWitness(binding.value))
        }._2
        if (hasForwardReference || hasPendingWitness(plan.value)) None
        else {
          val renaming = names.iterator.map(b => b -> freshType()).toMap
          val replacements: Map[Type.Var, Type] = renaming.iterator.map {
            case (before, after) => (before: Type.Var) -> Type.TyVar(after)
          }.toMap
          val renamed = plan.bindings.map { binding =>
            binding.copy(
              value = TypedExpr.substituteTypeVar(binding.value, replacements),
              opening = binding.opening.map(o =>
                Quantification.Opening(o.vars.map { case (b, k) => (renaming(b), k) })
              )
            )
          }
          val scoped = renamed.reverse.foldLeft(TypedExpr.substituteTypeVar(plan.value, replacements))(
            (t, binding) => binding.wrap(t)
          )
          Some((scoped, names ::: plan.closed))
        }
      }
    }

    // An invocation or a branch can evaluate a different package each time.
    // Keep the opening inside that evaluation, with the same exposed type.
    def region(term: TypedExpr[A]): Eval[(TypedExpr[A], List[Type.Var.Bound])] =
      loop(term).map(_.flatMap(close).filter(_._1.getType.sameAs(term.getType))
        .getOrElse((term, Nil)))

    def loop(value: TypedExpr[A]): Eval[Result] = Eval.defer {
      value match {
        case Annotation(source, opened, Some(PendingOpening(ws))) =>
          val bound = ws.traverse {
            case (Type.TyVar(b: Type.Var.Bound), kind) if available.get(b).contains(kind) =>
              Some(b -> kind)
            case _ => None
          }
          bound match {
            case Some(vars) =>
              loop(source).map(_.map { p =>
                val name = fresh()
                val binding = Binding(name, p.value, Some(Quantification.Opening(vars)))
                Plan(Local(name, opened, source.tag), p.bindings :+ binding, p.closed)
              })
            case None =>
              Eval.now(Some(Plan(value, Nil, Nil)))
          }
        case Annotation(term, tpe, evidence) =>
          loop(term).map(_.map(p => p.copy(value = Annotation(p.value, tpe, evidence))))
        case App(fn, args, result, tag) =>
          NonEmptyList(fn, args.toList).traverse(loop).flatMap { planned =>
            planned.sequence match {
              case Some(operands) =>
                sequence(operands).map(_.map { plan =>
                  Plan(App(plan.values.head, NonEmptyList.fromListUnsafe(plan.values.tail), result, tag),
                    plan.bindings, plan.closed)
                })
              case None => Eval.now(None)
            }
          }
        case Let(name, rhs, in, RecursionKind.NonRecursive, tag) =>
          loop(rhs).flatMap {
            case None => Eval.now(None)
            case Some(left) =>
              val renamed = fresh()
              val body = TypedExpr.substituteAll(Map(name -> renamed), in)
              loop(body).map(_.map { right =>
                if (right.bindings.isEmpty) {
                  val rebuilt = Let(renamed, left.value, right.value, RecursionKind.NonRecursive, tag)
                  Plan(rebuilt, left.bindings, left.closed ::: right.closed)
                } else {
                  val let = Binding(renamed, left.value, None)
                  Plan(right.value, left.bindings ::: let :: right.bindings, left.closed ::: right.closed)
                }
              })
          }
        case AnnotatedLambda(args, in, tag) =>
          region(in).map { case (body, used) => Some(Plan(AnnotatedLambda(args, body, tag), Nil, used)) }
        case m @ Match(arg, branches, tag) =>
          loop(arg).flatMap {
            case Some(p) =>
              branches.traverse { branch =>
                val guard = branch.guardNode match {
                  case None => Eval.now((None, Nil))
                  case Some(BoolGuard(expr)) =>
                    region(expr).map { case (e, used) => (Some(BoolGuard(e)), used) }
                  case Some(g @ MatchGuard(arg, pattern, check)) =>
                    (region(arg), check.traverse(region)).mapN { case ((arg, argNames), check) =>
                      val node = MatchGuard(arg, pattern, check.map(_._1))(using g.patternRegion)
                      (Some(node), argNames ::: check.toList.flatMap(_._2))
                    }
                }
                (guard, region(branch.expr)).mapN { case ((g, guardNames), (b, bodyNames)) =>
                  (branch.copyNode(branch.pattern, g, b)(using branch.patternRegion), guardNames ::: bodyNames)
                }
              }.map { planned =>
                Some(p.copy(
                  value = Match(m.matchKind, p.value, planned.map(_._1), tag),
                  closed = p.closed ::: planned.toList.flatMap(_._2)
                ))
              }
            case None => Eval.now(None)
          }
        case Let(name, rhs, in, rec, tag) =>
          (region(rhs), region(in)).mapN { case ((r, rNames), (b, bNames)) =>
            Some(Plan(Let(name, r, b, rec, tag), Nil, rNames ::: bNames))
          }
        case Loop(args, body, tag) =>
          args.map(_._2).traverse(loop).flatMap { planned =>
            planned.sequence match {
              case Some(initializers) =>
                (sequence(initializers), region(body)).mapN { case (init, (in, used)) =>
                  init.map { p =>
                    val named = args.map(_._1).zip(NonEmptyList.fromListUnsafe(p.values))
                    Plan(Loop(named, in, tag), p.bindings, p.closed ::: used)
                  }
                }
              case None => Eval.now(None)
            }
          }
        case Recur(args, result, tag) =>
          args.traverse(loop).flatMap { planned =>
            planned.sequence match {
              case Some(operands) =>
                sequence(operands).map(_.map { p =>
                  Plan(Recur(NonEmptyList.fromListUnsafe(p.values), result, tag), p.bindings, p.closed)
                })
              case None => Eval.now(None)
            }
          }
        case Generic(quant, in) if !quant.opensValue &&
            !quant.vars.exists { case (b, _) => available.contains(b) } =>
          val innerNames = quant.vars.iterator.map(_._1).toSet
          loop(in).map(_.flatMap { p =>
            if (p.bindings.exists(b => mentions(b.value, innerNames))) None
            else Some(p.copy(value = Generic(quant, p.value)))
          })
        case _ =>
          Eval.now(Some(Plan(value, Nil, Nil)))
      }
    }

    loop(body).value.flatMap(close).flatMap { case (scoped, names) =>
      val hidden = names.toSet
      if (hidden.isEmpty || names.length != hidden.size || mentions(scoped, hidden)) None
      else {
        val candidate = TypedExpr.quantVars(
          outer.forallList, outer.existList.filterNot { case (b, _) => hidden(b) }, scoped
        )
        Option.when(candidate.getType.sameAs(original.getType))(candidate)
      }
    }
  }

  private final case class PlanOperands[A](
      values: List[TypedExpr[A]],
      bindings: List[Binding[A]],
      closed: List[Type.Var.Bound]
  )
}
