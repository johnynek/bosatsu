package dev.bosatsu

import cats.Order
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.matchless.{Expr, ExprTraversal, FromTypedExpr, Lambda, Name}

/** Evidence that a `loop` is a loop in the code we run.
  *
  * The recursion check accepts a `loop` when every recursive call can be one
  * step of a loop. Three separate pieces of code have to agree with it: the
  * check, the typed lowering, and the Matchless lowering that takes what the
  * typed one leaves (polymorphic recursion). This reads the result instead:
  * a definition that was not made a loop is a Matchless lambda that still
  * refers to its own name.
  */
object LoopLoweringEvidence {

  private def children[A](te: TypedExpr[A]): List[TypedExpr[A]] =
    te match {
      case TypedExpr.Generic(_, in)              => in :: Nil
      case TypedExpr.Annotation(in, _, _)        => in :: Nil
      case TypedExpr.AnnotatedLambda(_, body, _) => body :: Nil
      case TypedExpr.App(fn, args, _, _)         => fn :: args.toList
      case TypedExpr.Let(_, value, in, _, _)     => value :: in :: Nil
      case TypedExpr.Loop(args, body, _)         =>
        body :: args.toList.map(_._2)
      case TypedExpr.Recur(args, _, _)           => args.toList
      case TypedExpr.Match(arg, branches, _)     =>
        arg :: branches.toList.flatMap { branch =>
          val guards =
            branch.guardNode match {
              case Some(TypedExpr.BoolGuard(guard))             => guard :: Nil
              case Some(TypedExpr.MatchGuard(on, _, condition)) =>
                on :: condition.toList
              case None                                         => Nil
            }
          branch.expr :: guards
        }
      case TypedExpr.Local(_, _, _) | TypedExpr.Global(_, _, _, _) |
          TypedExpr.Literal(_, _, _) =>
        Nil
    }

  // Every node of `te`, itself included.
  private def nodes[A](te: TypedExpr[A]): Iterator[TypedExpr[A]] =
    Iterator.unfold(te :: Nil) {
      case Nil          => None
      case next :: rest => Some((next, children(next) ::: rest))
    }

  /** Whether loop lowering left a typed loop anywhere in `te`. */
  def hasTypedLoop[A](te: TypedExpr[A]): Boolean =
    nodes(te).exists {
      case TypedExpr.Loop(_, _, _) => true
      case _                       => false
    }

  // How many `loop` matches `te` has. Each is the body of one definition
  // written with `loop`, whatever was made of the definition around it.
  private def loopMatches[A](te: TypedExpr[A]): Int =
    nodes(te).count {
      case m @ TypedExpr.Match(_, _, _) =>
        m.matchKind == Declaration.MatchKind.Loop
      case _ => false
    }

  // Whether `value`, bound by a recursive let, was written with `loop`. That
  // is the kind of the first `loop` or `recur` match of its body. A recursive
  // let inside it is another definition with a match of its own, so its
  // value is not searched.
  private def isLoop[A](value: TypedExpr[A]): Boolean = {
    @annotation.tailrec
    def loop(todo: List[TypedExpr[A]]): Boolean =
      todo match {
        case Nil => false
        case (m @ TypedExpr.Match(_, _, _)) :: _ if m.matchKind.isRecursive =>
          m.matchKind == Declaration.MatchKind.Loop
        case TypedExpr.Let(_, _, in, rec, _) :: rest if rec.isRecursive =>
          loop(in :: rest)
        case next :: rest =>
          loop(children(next) ::: rest)
      }

    loop(value :: Nil)
  }

  // Every recursive let inside `te`, as its name and whether it is a `loop`.
  private def recursiveLets[A](te: TypedExpr[A]): List[(Bindable, Boolean)] =
    nodes(te).collect {
      case TypedExpr.Let(name, value, _, rec, _) if rec.isRecursive =>
        (name, isLoop(value))
    }.toList

  /** The name of each lambda of `expr` that still calls itself, once for each
    * such lambda. Matchless names every recursive lambda, including one it
    * made a loop, so the name alone does not tell: its body has to use it.
    */
  def selfCalling[A](expr: Expr[A]): List[Name] =
    ExprTraversal.foldNodes(expr, List.empty[Name]) {
      case (acc, Lambda(_, Some(name), _, body))
          if Expr.referencesName(body, name) =>
        name :: acc
      case (acc, _) => acc
    }

  /** The Matchless of every top-level let of `pm` as lowering gives it,
    * before the clean-up passes, so each let keeps the name it has in `pm`.
    */
  def matchless[A](
      pm: PackageMap.Typed[A]
  )(using Par.EC): FromTypedExpr.Compiled[Unit] = {
    given Order[Unit] = Order.fromOrdering
    FromTypedExpr.compileRaw((), pm)
  }

  /** What became of the `loop` definitions of a package map.
    *
    * Only a let that is still recursive after the typed passes can be a
    * lambda that calls itself. Such a let written with `loop` is one that
    * typed lowering left to Matchless, or a helper typed lowering made for
    * a `loop` it could not make a loop of, which would be a bug.
    *
    * Matchless has no source positions, so a lambda is matched to its let by
    * name inside one top-level let: with one name, there must be no more
    * lambdas that call themselves than recursive lets that are not a `loop`.
    * The one case this can miss is a name both kinds have, when Matchless
    * made a loop of the `recur`.
    *
    * @param loops how many `loop` matches the typed trees have
    * @param shared how many names of a top-level let both a recursive `loop`
    *   and another recursive let have
    * @param notLoops the package, top-level let and name of each lambda that
    *   calls itself and can only be a `loop`
    */
  final case class Report(
      loops: Int,
      shared: Int,
      notLoops: List[(PackageName, Bindable, Name)]
  )

  def report[A](pm: PackageMap.Typed[A])(using Par.EC): Report = {
    val compiled = matchless(pm)
    pm.toMap.iterator.foldLeft(Report(0, 0, Nil)) { case (res, (pack, typed)) =>
      val exprs = compiled.getOrElse(pack, Nil)
      val lets = typed.lets
      require(
        lets.map(l => Name.fromBindable(l._1)) == exprs.map(_._1),
        s"Matchless of $pack does not have the lets of the package"
      )
      lets.zip(exprs).foldLeft(res) { case (res, ((top, rec, te), (_, expr))) =>
        val nested = recursiveLets(te)
        val defs = if (rec.isRecursive) (top, isLoop(te)) :: nested else nested
        val recurs = defs.collect { case (name, false) => Name.fromBindable(name) }
        val loops = defs.collect { case (name, true) => Name.fromBindable(name) }
        val still = selfCalling(expr)
        val notLoops =
          still.distinct.collect {
            case name if still.count(_ == name) > recurs.count(_ == name) =>
              (pack, top, name)
          }
        Report(
          res.loops + loopMatches(te),
          res.shared + loops.distinct.count(recurs.contains(_)),
          notLoops ::: res.notLoops
        )
      }
    }
  }
}
