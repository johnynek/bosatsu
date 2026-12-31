package dev.bosatsu

import Parser.{
  Combinators,
  Indy,
  maybeSpace,
  maybeSpacesAndLines,
  spaces,
  toEOL1,
  keySpace,
  MaybeTupleOrParens
}
import cats.{Applicative, Id}
import cats.data.NonEmptyList
import dev.bosatsu.graph.Memoize
import cats.parse.{Parser0 => P0, Parser => P}
import org.typelevel.paiges.{Doc, Document}
import scala.collection.immutable.SortedSet
import scala.util.hashing.MurmurHash3

import Indy.IndyMethods

import ListLang.{KVPair, SpliceOrItem}

import Identifier.{Bindable, Constructor}

import cats.implicits._

/** Represents the syntactic version of Expr
  */
sealed abstract class Declaration extends Product derives CanEqual {
  import Declaration._

  // A TypedExpr hashes its tag when it is built, and one declaration tags many
  // of them, so hash each declaration once. Doing it here, bottom up as the
  // parser builds the tree, also keeps a deep tree from overflowing the stack.
  // This runs before the body of the case class, but after its constructor
  // parameters are set, and those are all it reads.
  final override val hashCode: Int =
    MurmurHash3.caseClassHash(this: @unchecked)

  def region: Region

  def toDoc: Doc =
    this match {
      case Annotation(term, tpe) =>
        val tDoc = term match {
          case Var(_) | Parens(_) | Apply(_, _, _) => term.toDoc
          case _ => Doc.char('(') + term.toDoc + Doc.char(')')
        }
        tDoc + Doc.text(": ") + tpe.toDoc
      case Apply(fn, args, kind) =>
        val fnDoc = fn match {
          case Var(_) | Parens(_) | Apply(_, _, _) => fn.toDoc
          case other => Doc.char('(') + other.toDoc + Doc.char(')')
        }

        val (prefix, body) =
          kind match {
            case ApplyKind.Parens =>
              (fnDoc, args.toList)
            case ApplyKind.Parens0 =>
              (fnDoc, Nil)
            case ApplyKind.Dot =>
              (args.head.toDoc + Doc.char('.') + fnDoc, args.tail)
          }

        prefix + Doc.char('(') + Doc.intercalate(
          Doc.text(", "),
          body.map(_.toDoc)
        ) + Doc.char(')')
      case op: ApplyOp =>
        op.foldInfix(_.toDoc) { (node, left, right) =>
          // A full-width word such as 0xffff_ffff_ffff_ffffi64
          // prints as -1i64. A leading minus needs grouping before **.
          val lhs = node.left match {
            case Literal(Lit.Int64(n))
                if n < 0 && Operators.isPower(node.op.asString) =>
              Doc.char('(') + left + Doc.char(')')
            case _ => left
          }
          lhs space Doc.text(node.op.asString) space right
        }
      case Binding(b) =>
        val d0 = Document[Padding[Declaration]]
        locally {
          given Document[Padding[Declaration]] =
            Document.instance(pd => Doc.line + d0.document(pd))
          Document[BindingStatement[Pattern.Parsed, NonBinding, Padding[
            Declaration
          ]]].document(b)
        }
      case LeftApply(pat, _, arg, body) =>
        Document[Pattern.Parsed].document(pat) + Doc.text(
          " <- "
        ) + arg.toDoc + Doc.line +
          Document[Padding[Declaration]].document(body)
      case Comment(c) =>
        CommentStatement.document[Padding[Declaration]].document(c)
      case CommentNB(c) =>
        CommentStatement.document[Padding[NonBinding]].document(c)
      case DefFn(d) =>
        implicit val pairDoc
            : Document[(OptIndent[Declaration], Padding[Declaration])] =
          Document.instance { case (fnBody, letBody) =>
            fnBody.sepDoc +
              Document[OptIndent[Declaration]].document(fnBody) +
              Doc.line +
              Document[Padding[Declaration]].document(letBody)
          }
        DefStatement
          .document[
            Pattern.Parsed,
            (OptIndent[Declaration], Padding[Declaration])
          ]
          .document(d)
      case IfElse(ifCases, elseCase) =>
        def checkBody(cb: (Declaration, OptIndent[Declaration])): Doc = {
          val (check, optbody) = cb
          val sep = optbody.sepDoc
          val rest = sep + Document[OptIndent[Declaration]].document(optbody)
          check.toDoc + Doc.char(':') + rest
        }

        val elseDoc =
          elseCase.sepDoc + Document[OptIndent[Declaration]].document(elseCase)
        val tail = Doc.text("else:") + elseDoc :: Nil
        val parts = (Doc.text("if ") + checkBody(ifCases.head)) :: (ifCases.tail
          .map(Doc.text("elif ") + checkBody(_))) ::: tail
        Doc.intercalate(Doc.line, parts)
      case Ternary(
            Var(Identifier.Constructor(PredefNames.True.asString)),
            m @ Matches(_, _, Some(_)),
            falseCase
          ) =>
        m.toDoc + Doc.text(" else ") + falseCase.toDoc
      case Ternary(trueCase, cond, falseCase) =>
        Doc.intercalate(
          Doc.space,
          trueCase.toDoc :: Doc.text("if") :: cond.toDoc :: Doc.text(
            "else"
          ) :: falseCase.toDoc :: Nil
        )
      case Lambda(args, body) =>
        val argDoc = args match {
          case NonEmptyList(one, Nil) =>
            val od = Document[Pattern.Parsed].document(one)
            if (Pattern.isNonUnitTuple(one)) {
              // wrap with parens
              Doc.char('(') + od + Doc.char(')')
            } else od
          case args =>
            // more than one must wrap in ()
            Doc.char('(') + Doc.intercalate(
              Doc.text(", "),
              args.toList.map(Document[Pattern.Parsed].document(_))
            ) + Doc.char(')')
        }
        argDoc + Doc.text(" -> ") + body.toDoc
      case Literal(lit)                => Document[Lit].document(lit)
      case Match(kind, typeName, args) =>
        val pid = Document[OptIndent[Declaration]]

        implicit val branchDoc: Document[MatchBranch] =
          Document.instance[MatchBranch] { branch =>
            val header = branch.header match {
              case MatchBranchHeader.Case(pattern, guard) =>
                val guardDoc =
                  guard.fold(Doc.empty)(g => Doc.text(" if ") + g.toDoc)
                Doc.text("case ") + Document[Pattern.Parsed].document(pattern) +
                  guardDoc
              case MatchBranchHeader.If(guard) =>
                Doc.text("if ") + guard.toDoc
              case MatchBranchHeader.Else =>
                Doc.text("else")
            }
            header + Doc.char(':') + branch.body.sepDoc + pid.document(
              branch.body
            )
          }
        implicit def linesDoc[T: Document]: Document[NonEmptyList[T]] =
          Document.instance { ts =>
            Doc.intercalate(Doc.line, ts.toList.map(Document[T].document))
          }

        val piPat = Document[OptIndent[NonEmptyList[MatchBranch]]]
        val kindDoc = Doc.text(kind.keyword) + Doc.space
        // TODO this isn't quite right
        kindDoc + typeName.toDoc + Doc.char(':') + args.sepDoc +
          piPat.document(args)
      case m @ Matches(arg, p, guard) =>
        val da = arg match {
          // matches binds tighter than all these
          case Lambda(_, _) | IfElse(_, _) | ApplyOp(_, _, _) | Match(_, _, _) |
              Matches(_, _, Some(_)) | Ternary(_, _, _) =>
            Parens(arg)(using m.region).toDoc
          case _ =>
            arg.toDoc
        }
        @annotation.tailrec
        def syntacticGuardParens(g: NonBinding): Boolean =
          g match {
            case Annotation(of, _) => syntacticGuardParens(of)
            case Lambda(_, _) | IfElse(_, _) | Match(_, _, _) |
                Ternary(_, _, _) =>
              true
            case _ =>
              false
          }

        @annotation.tailrec
        def guardNeedsParens(g: NonBinding): Boolean =
          g match {
            case Annotation(of, _)      => guardNeedsParens(of)
            case Matches(_, _, Some(_)) =>
              true
            case g if syntacticGuardParens(g) =>
              true
            case Parens(_) =>
              false
            case _ =>
              false
          }
        val guardDoc =
          guard.fold(Doc.empty) { g =>
            val gd =
              g match {
                case Parens(inner: NonBinding) if syntacticGuardParens(inner) =>
                  Parens(g)(using g.region).toDoc
                case _ if guardNeedsParens(g) =>
                  Parens(g)(using g.region).toDoc
                case _ =>
                  g.toDoc
              }
            Doc.text(" if ") + gd
          }
        da + Doc.text(" matches ") + Document[Pattern.Parsed].document(
          p
        ) + guardDoc
      case Parens(p) =>
        Doc.char('(') + p.toDoc + Doc.char(')')
      case TupleCons(h :: Nil) =>
        // we need a trailing comma here:
        Doc.char('(') + h.toDoc + Doc.char(',') + Doc.char(')')
      case TupleCons(items) =>
        Doc.char('(') + Doc.intercalate(
          Doc.text(", "),
          items.map(_.toDoc)
        ) + Doc.char(')')
      case Var(name) =>
        Document[Identifier].document(name)

      case StringDecl(parts) =>
        val useDouble = parts.exists {
          case StringDecl.Literal(_, str) =>
            str.contains('\'') && !str.contains('"')
          case _ => false
        }
        val q = if (useDouble) '"' else '\''
        val inner = Doc.intercalate(
          Doc.empty,
          parts.toList.map {
            case StringDecl.Literal(_, str) =>
              Doc.text(StringUtil.escape(q, str))
            case StringDecl.StrExpr(decl) =>
              Doc.text("${") + decl.toDoc + Doc.char('}')
            case StringDecl.CharExpr(decl) =>
              Doc.text("$.{") + decl.toDoc + Doc.char('}')
          }
        )
        Doc.char(q) + inner + Doc.char(q)

      case ListDecl(list) =>
        ListLang.document[NonBinding, Pattern.Parsed].document(list)

      case DictDecl(dict, updateFrom) =>
        ListLang
          .documentDict[NonBinding, Pattern.Parsed](updateFrom.map(updateDoc))
          .document(dict)

      case SetDecl(set, updateFrom) =>
        ListLang
          .documentSet[NonBinding, Pattern.Parsed](updateFrom.map(updateDoc))
          .document(set)

      case RecordConstructor(name, args, updateFrom) =>
        val updateItems = updateFrom.toList.map(updateDoc)
        val items = args.map(_.toDoc) ::: updateItems
        val argDoc = Doc.char('{') +
          Doc.intercalate(
            Doc.char(',') + Doc.space,
            items
          ) + Doc.char('}')

        Declaration.identDoc.document(name) + Doc.space + argDoc
    }

  /** Get the set of free variables in this declaration. These are variables
    * that must be defined at an outer lexical scope in order to typecheck
    */
  def freeVars: SortedSet[Bindable] = {
    def loop(
        decl: Declaration,
        bound: Set[Bindable],
        acc: SortedSet[Bindable]
    ): SortedSet[Bindable] =
      decl match {
        case Annotation(term, _) => loop(term, bound, acc)
        case Apply(fn, args, _)  =>
          (fn :: args).foldLeft(acc)((acc0, d) => loop(d, bound, acc0))
        case op: ApplyOp =>
          op.foldNames(acc)(
            (term, names) => loop(term, bound, names),
            !bound(_)
          )
        case Binding(BindingStatement(n, v, in)) =>
          val acc0 = loop(v, bound, acc)
          val bound1 = bound ++ n.names
          loop(in.padded, bound1, acc0)
        case Comment(c)   => loop(c.on.padded, bound, acc)
        case CommentNB(c) => loop(c.on.padded, bound, acc)
        case DefFn(d)     =>
          val (body, rest) = d.result
          // def sets up a binding to itself, which
          // may or may not be recursive

          val boundRest = bound + d.name
          val boundBody = boundRest ++ d.args.toList.flatMap(_.patternNames)

          val acc1 = loop(body.get, boundBody, acc)
          loop(rest.padded, boundRest, acc1)
        case IfElse(ifCases, elseCase) =>
          val acc2 = ifCases.foldLeft(acc) { case (acc0, (cond, v)) =>
            val acc1 = loop(cond, bound, acc0)
            val bound1 = ConditionalMatch
              .unapply(cond)
              .fold(bound) { case (m, _) => bound ++ m.pattern.names }
            loop(v.get, bound1, acc1)
          }
          loop(elseCase.get, bound, acc2)
        case Ternary(t, c, f) =>
          val acc1 = loop(c, bound, acc)
          val bound1 = ConditionalMatch
            .unapply(c)
            .fold(bound) { case (m, _) => bound ++ m.pattern.names }
          val acc2 = loop(t, bound1, acc1)
          loop(f, bound, acc2)
        case Lambda(args, body) =>
          val bound1 = bound ++ args.patternNames
          loop(body, bound1, acc)
        case la @ LeftApply(_, _, _, _) =>
          loop(la.rewrite, bound, acc)
        case Literal(_)               => acc
        case Match(_, typeName, args) =>
          val acc1 = loop(typeName, bound, acc)
          args.get.foldLeft(acc1) { (acc0, branch) =>
            val guard = branch.guard
            val bound1 = bound ++ branch.pattern.names
            val acc1 = guard.fold(acc0)(loop(_, bound1, acc0))
            val bound2 = guard
              .flatMap(ConditionalMatch.unapply(_))
              .fold(bound1) { case (m, _) => bound1 ++ m.pattern.names }
            loop(branch.body.get, bound2, acc1)
          }
        case Matches(a, p, guard) =>
          val acc1 = loop(a, bound, acc)
          val bound1 = bound ++ p.names
          guard.fold(acc1)(loop(_, bound1, acc1))
        case Parens(p)        => loop(p, bound, acc)
        case TupleCons(items) =>
          items.foldLeft(acc)((acc0, d) => loop(d, bound, acc0))
        case Var(name: Bindable) if !bound(name) => acc + name
        case Var(_)                              => acc
        case StringDecl(items)                   =>
          items.foldLeft(acc) {
            case (acc, StringDecl.StrExpr(nb))  => loop(nb, bound, acc)
            case (acc, StringDecl.CharExpr(nb)) => loop(nb, bound, acc)
            case (acc, _)                       => acc
          }
        case ListDecl(ListLang.Cons(items)) =>
          items.foldLeft(acc) { (acc0, sori) =>
            loop(sori.value, bound, acc0)
          }
        case ListDecl(ListLang.Comprehension(ex, b, in, filter)) =>
          val acc1 = loop(in, bound, acc)
          val bound1 = bound ++ b.names
          val acc2 = loop(ex.value, bound1, acc1)
          filter.fold(acc2)(loop(_, bound1, acc2))
        case DictDecl(ListLang.Cons(items), updateFrom) =>
          val start = updateFrom.fold(acc)(loop(_, bound, acc))
          items.foldLeft(start) { (acc0, kv) =>
            val acc1 = loop(kv.key, bound, acc0)
            loop(kv.value, bound, acc1)
          }
        case DictDecl(ListLang.Comprehension(ex, b, in, filter), updateFrom) =>
          val start = updateFrom.fold(acc)(loop(_, bound, acc))
          val acc1 = loop(in, bound, start)
          val bound1 = bound ++ b.names
          val acc2 = loop(ex.key, bound1, acc1)
          val acc3 = loop(ex.value, bound1, acc2)
          filter.fold(acc3)(loop(_, bound1, acc3))
        case SetDecl(ListLang.NonEmpty.Items(items), updateFrom) =>
          val start = updateFrom.fold(acc)(loop(_, bound, acc))
          items.foldLeft(start)((acc0, item) => loop(item, bound, acc0))
        case SetDecl(
              ListLang.NonEmpty.Comp(
                ListLang.Comprehension(ex, b, in, filter)
              ),
              updateFrom
            ) =>
          val start = updateFrom.fold(acc)(loop(_, bound, acc))
          val acc1 = loop(in, bound, start)
          val bound1 = bound ++ b.names
          val acc2 = loop(ex, bound1, acc1)
          filter.fold(acc2)(loop(_, bound1, acc2))
        case RecordConstructor(_, args, updateFrom) =>
          // A constructor doesn't introduce new bindings
          val fromArgs = args.foldLeft(acc) {
            case (acc, RecordArg.Pair(_, v)) =>
              loop(v, bound, acc)
            case (acc, RecordArg.Simple(v)) =>
              loop(Var(v)(using decl.region), bound, acc)
          }
          updateFrom.fold(fromArgs)(loop(_, bound, fromArgs))
      }

    loop(this, Set.empty, SortedSet.empty)
  }

  final def isCheap: Boolean = {
    @annotation.tailrec
    def loop(decl: Declaration): Boolean =
      decl match {
        case Var(_) | Literal(_) => true
        case Annotation(term, _) => loop(term)
        case Parens(p)           => loop(p)
        case _                   => false
      }

    loop(this)
  }

  /** Wrap in Parens is needed
    */
  def toNonBinding: NonBinding =
    this match {
      case nb: NonBinding => nb
      case decl           => Parens(decl)(using decl.region)
    }

  /** This returns *all* names in the declaration, bound or not
    */
  def allNames: SortedSet[Bindable] = {
    def loop(decl: Declaration, acc: SortedSet[Bindable]): SortedSet[Bindable] =
      decl match {
        case Annotation(term, _) => loop(term, acc)
        case Apply(fn, args, _)  =>
          (fn :: args).foldLeft(acc)((acc0, d) => loop(d, acc0))
        case op: ApplyOp =>
          op.foldNames(acc)(loop, _ => true)
        case Binding(BindingStatement(n, v, in)) =>
          val acc0 = loop(v, acc ++ n.names)
          loop(in.padded, acc0)
        case Comment(c)   => loop(c.on.padded, acc)
        case CommentNB(c) => loop(c.on.padded, acc)
        case DefFn(d)     =>
          // def sets up a binding to itself, which
          // may or may not be recursive
          val acc1 = (acc + d.name) ++ d.args.toList.flatMap(_.patternNames)
          val (body, rest) = d.result
          val acc2 = loop(body.get, acc1)
          loop(rest.padded, acc2)
        case IfElse(ifCases, elseCase) =>
          val acc2 = ifCases.foldLeft(acc) { case (acc0, (cond, v)) =>
            val acc1 = loop(cond, acc0)
            val acc2 = ConditionalMatch
              .unapply(cond)
              .fold(acc1) { case (m, _) => acc1 ++ m.pattern.names }
            loop(v.get, acc2)
          }
          loop(elseCase.get, acc2)
        case la @ LeftApply(_, _, _, _) =>
          loop(la.rewrite, acc)
        case Ternary(t, c, f) =>
          val acc1 = loop(c, acc)
          val acc2 = ConditionalMatch
            .unapply(c)
            .fold(acc1) { case (m, _) => acc1 ++ m.pattern.names }
          val acc3 = loop(t, acc2)
          loop(f, acc3)
        case Lambda(args, body) =>
          val acc1 = acc ++ args.patternNames
          loop(body, acc1)
        case Literal(_)               => acc
        case Match(_, typeName, args) =>
          val acc1 = loop(typeName, acc)
          args.get.foldLeft(acc1) { (acc0, branch) =>
            val guard = branch.guard
            val acc1 = acc0 ++ branch.pattern.names
            val acc2 = guard.fold(acc1)(loop(_, acc1))
            val acc3 = guard
              .flatMap(ConditionalMatch.unapply(_))
              .fold(acc2) { case (m, _) => acc2 ++ m.pattern.names }
            loop(branch.body.get, acc3)
          }
        case Matches(a, p, guard) =>
          val acc1 = loop(a, acc ++ p.names)
          guard.fold(acc1)(loop(_, acc1))
        case Parens(p)        => loop(p, acc)
        case TupleCons(items) =>
          items.foldLeft(acc)((acc0, d) => loop(d, acc0))
        case Var(name: Bindable) => acc + name
        case Var(_)              => acc
        case StringDecl(nel)     =>
          nel.foldLeft(acc) {
            case (acc0, StringDecl.StrExpr(decl))  => loop(decl, acc0)
            case (acc0, StringDecl.CharExpr(decl)) => loop(decl, acc0)
            case (acc0, _)                         => acc0
          }
        case ListDecl(ListLang.Cons(items)) =>
          items.foldLeft(acc) { (acc0, sori) =>
            loop(sori.value, acc0)
          }
        case ListDecl(ListLang.Comprehension(ex, b, in, filter)) =>
          val acc1 = loop(in, acc)
          val acc2 = loop(ex.value, acc1 ++ b.names)
          filter.fold(acc2)(loop(_, acc2))
        case DictDecl(ListLang.Cons(items), updateFrom) =>
          val start = updateFrom.fold(acc)(loop(_, acc))
          items.foldLeft(start) { (acc0, kv) =>
            val acc1 = loop(kv.key, acc0)
            loop(kv.value, acc1)
          }
        case DictDecl(ListLang.Comprehension(ex, b, in, filter), updateFrom) =>
          val start = updateFrom.fold(acc)(loop(_, acc))
          val acc1 = loop(in, start)
          val acc2 = loop(ex.key, acc1 ++ b.names)
          val acc3 = loop(ex.value, acc2)
          filter.fold(acc3)(loop(_, acc3))
        case SetDecl(ListLang.NonEmpty.Items(items), updateFrom) =>
          val start = updateFrom.fold(acc)(loop(_, acc))
          items.foldLeft(start)((acc0, item) => loop(item, acc0))
        case SetDecl(
              ListLang.NonEmpty.Comp(
                ListLang.Comprehension(ex, b, in, filter)
              ),
              updateFrom
            ) =>
          val start = updateFrom.fold(acc)(loop(_, acc))
          val acc1 = loop(in, start)
          val acc2 = loop(ex, acc1 ++ b.names)
          filter.fold(acc2)(loop(_, acc2))
        case RecordConstructor(_, args, updateFrom) =>
          val fromArgs = args.foldLeft(acc) {
            case (acc, RecordArg.Pair(_, v)) => loop(v, acc)
            case (acc, RecordArg.Simple(n))  => acc + n
          }
          updateFrom.fold(fromArgs)(loop(_, fromArgs))
      }
    loop(this, SortedSet.empty)
  }

  def replaceRegions(r: Region): Declaration =
    this match {
      case Binding(BindingStatement(n, v, in)) =>
        Binding(
          BindingStatement(
            n,
            v.replaceRegionsNB(r),
            in.map(_.replaceRegions(r))
          )
        )(using r)
      case Comment(CommentStatement(lines, c)) =>
        Comment(CommentStatement(lines, c.map(_.replaceRegions(r))))(using r)
      case DefFn(d) =>
        DefFn(
          d.copy(result =
            (
              d.result._1.map(_.replaceRegions(r)),
              d.result._2.map(_.replaceRegions(r))
            )
          )
        )(using r)
      case LeftApply(p, _, right, b) =>
        LeftApply(p, r, right.replaceRegionsNB(r), b.map(_.replaceRegions(r)))
      case nb: NonBinding => nb.replaceRegionsNB(r)
    }
}

object Declaration {
  private def updateDoc(from: NonBinding): Doc = {
    val doc = from.toDoc
    // Disambiguate dot-leading expressions such as .'x' from `...`.
    val needSpace = doc.renderWideStream.headOption.exists(_.startsWith("."))
    Doc.text(if (needSpace) ".. " else "..") + doc
  }

  implicit val eqDeclaration: cats.Eq[Declaration] =
    cats.Eq.fromUniversalEquals
  implicit val document: Document[Declaration] =
    Document.instance[Declaration](_.toDoc)
  implicit val hasRegion: HasRegion[Declaration] =
    HasRegion.instance[Declaration](_.region)

  sealed abstract class ApplyKind derives CanEqual
  object ApplyKind {
    case object Dot extends ApplyKind
    case object Parens extends ApplyKind
    case object Parens0 extends ApplyKind
  }

  sealed abstract class MatchKind(val isRecursive: Boolean, val keyword: String)
      derives CanEqual
  object MatchKind {
    case object Match extends MatchKind(false, "match")
    case object Recur extends MatchKind(true, "recur")
    case object Loop extends MatchKind(true, "loop")

    // the kinds whose isRecursive is true
    type Recursive = Recur.type | Loop.type
  }

  object ConditionalMatch {
    def unapply(cond: NonBinding): Option[(Matches, List[TypeRef])] =
      cond match {
        case m @ Matches(_, _, _) => Some((m, Nil))
        case Annotation(of, tpe)  =>
          unapply(of).map { case (m, annots) => (m, tpe :: annots) }
        case Parens(of: NonBinding) => unapply(of)
        case _                      => None
      }
  }

  /** Try to substitute ex for ident in the expression: in
    *
    * This can fail if the free variables in ex are shadowed above ident in in.
    *
    * this code is very similar to TypedExpr.substitute if bugs are found in
    * one, consult the other
    */
  def substitute[A](
      ident: Bindable,
      ex: NonBinding,
      in: Declaration
  ): Option[Declaration] = {
    // if we hit a shadow, we don't need to substitute down
    // that branch
    inline def shadows(i: Bindable): Boolean = i == ident

    // free variables in ex are being rebound,
    // this causes us to return None
    lazy val masks: Bindable => Boolean = ex.freeVars

    // Substitutes in the comprehension `ex for b in in if filt`.
    def loopComp[F[_]](
        ex: F[NonBinding],
        b: Pattern.Parsed,
        in: NonBinding,
        filt: Option[NonBinding]
    )(
        fn: F[NonBinding] => Option[F[NonBinding]]
    ): Option[ListLang.Comprehension[F, NonBinding, Pattern.Parsed]] =
      // b sets up bindings for filt and ex
      loop(in)
        .flatMap { in1 =>
          val pnames = b.names
          if (pnames.exists(masks)) None
          else if (pnames.exists(shadows))
            Some(ListLang.Comprehension(ex, b, in1, filt))
          else {
            // no shadowing or masking
            (fn(ex), filt.traverse(loop))
              .mapN(ListLang.Comprehension(_, b, in1, _))
          }
        }

    def loopLL[F[_]](ll: ListLang[F, NonBinding, Pattern.Parsed])(
        fn: F[NonBinding] => Option[F[NonBinding]]
    ): Option[ListLang[F, NonBinding, Pattern.Parsed]] =
      ll match {
        case ListLang.Cons(items) =>
          items
            .traverse(fn)
            .map(ListLang.Cons(_))
        case ListLang.Comprehension(ex, b, in, filt) =>
          loopComp(ex, b, in, filt)(fn)
      }

    def loopRA(ra: RecordArg): Option[RecordArg] =
      ra match {
        case RecordArg.Pair(fn, a) =>
          loop(a).map(RecordArg.Pair(fn, _))
        case RecordArg.Simple(fn) =>
          if (fn == ident) {
            ex match {
              case Var(newIdent) if newIdent == fn =>
                // this is identity
                Some(ra)
              case _ =>
                // This is no longer a simple RecordArg
                Some(RecordArg.Pair(fn, ex))
            }
          } else Some(ra)
      }

    def loopScopedDecl(
        body: Declaration,
        pnames: Iterable[Bindable]
    ): Option[Declaration] =
      if (pnames.exists(masks)) None
      else if (pnames.exists(shadows)) Some(body)
      else loopDec(body)

    def loopScopedNB(
        body: NonBinding,
        pnames: Iterable[Bindable]
    ): Option[NonBinding] =
      if (pnames.exists(masks)) None
      else if (pnames.exists(shadows)) Some(body)
      else loop(body)

    def loop(decl: NonBinding): Option[NonBinding] =
      decl match {
        case Annotation(term, tpe) =>
          loop(term).map(Annotation(_, tpe)(using decl.region))
        case Apply(fn, args, kind) =>
          (loop(fn), args.traverse(loop))
            .mapN(Apply(_, _, kind)(using decl.region))
        case op: ApplyOp =>
          op.foldInfix(loop) { (node, left, right) =>
            (left, right).mapN { (l, r) =>
              if ((node.op: Bindable) != ident)
                ApplyOp(l, node.op, r)(using node.opRegion)
              else
                ex match {
                  case Var(op1: Identifier.Operator) =>
                    ApplyOp(l, op1, r)(using node.opRegion)
                  case _ =>
                    Apply(
                      ex.replaceRegionsNB(node.opRegion),
                      NonEmptyList.of(l, r),
                      ApplyKind.Parens
                    )(using node.region)
                }
            }
          }
        case CommentNB(CommentStatement(msg, Padding(l, nb))) =>
          loop(nb).map { nb1 =>
            CommentNB(CommentStatement(msg, Padding(l, nb1)))(using decl.region)
          }
        case IfElse(ifCases, elseCase) =>
          val ifs = ifCases.traverse { case (cond, br) =>
            val br1 = ConditionalMatch.unapply(cond) match {
              case Some((m, _)) =>
                br.traverse(loopScopedDecl(_, m.pattern.names))
              case None => br.traverse(loopDec)
            }
            (loop(cond), br1).tupled
          }
          val elsec = elseCase.traverse(loopDec)

          (ifs, elsec).mapN(IfElse(_, _)(using decl.region))
        case Ternary(t, c, f) =>
          val t1 = ConditionalMatch.unapply(c) match {
            case Some((m, _)) => loopScopedNB(t, m.pattern.names)
            case None         => loop(t)
          }
          (t1, loop(c), loop(f)).mapN(Ternary(_, _, _))
        case Lambda(args, body) =>
          // sets up a binding
          val pnames = args.patternNames
          if (pnames.exists(masks)) None
          else if (pnames.exists(shadows)) Some(decl)
          else loopDec(body).map(Lambda(args, _)(using decl.region))
        case l @ Literal(_)       => Some(l)
        case Match(k, arg, cases) =>
          val caseRes =
            cases
              .traverse { nel =>
                nel.traverse { branch =>
                  val pat = branch.pattern
                  // like lambda:
                  val pnames = pat.names
                  if (pnames.exists(masks)) None
                  else if (pnames.exists(shadows)) Some(branch)
                  else {
                    val body1 = branch.guard
                      .flatMap(ConditionalMatch.unapply(_))
                      .fold(branch.body.traverse(loopDec)) { case (m, _) =>
                        branch.body.traverse(loopScopedDecl(_, m.pattern.names))
                      }
                    (branch.header.traverseGuard(loop), body1)
                      .mapN { (header, body) =>
                        MatchBranch(header, body)(using branch.patternRegion)
                      }
                  }
                }
              }

          (loop(arg), caseRes).mapN(Match(k, _, _)(using decl.region))
        case Matches(a, p, guard) =>
          loop(a).flatMap { a1 =>
            guard match {
              case None =>
                Some(Matches(a1, p, None)(using decl.region))
              case Some(g) =>
                val pnames = p.names
                if (pnames.exists(masks)) None
                else if (pnames.exists(shadows))
                  Some(Matches(a1, p, guard)(using decl.region))
                else
                  loop(g).map(g1 => Matches(a1, p, Some(g1))(using decl.region))
            }
          }
        case Parens(p) =>
          loopDec(p).map(Parens(_)(using decl.region))
        case TupleCons(items) =>
          items.traverse(loop).map(TupleCons(_)(using decl.region))
        case Var(name: Bindable) if name == ident =>
          // here is the substition
          Some(ex.replaceRegionsNB(decl.region))
        case Var(_)          => Some(decl)
        case StringDecl(nel) =>
          nel
            .traverse {
              case StringDecl.StrExpr(nb) => loop(nb).map(StringDecl.StrExpr(_))
              case StringDecl.CharExpr(nb) =>
                loop(nb).map(StringDecl.CharExpr(_))
              case lit => Some(lit)
            }
            .map(StringDecl(_)(using decl.region))
        case ListDecl(ll) =>
          loopLL(ll)(_.traverse(loop))
            .map(ListDecl(_)(using decl.region))
        case DictDecl(ll, updateFrom) =>
          (loopLL(ll)(_.traverse(loop)), updateFrom.traverse(loop))
            .mapN(DictDecl(_, _)(using decl.region))
        case SetDecl(ListLang.NonEmpty.Items(items), updateFrom) =>
          (items.traverse(loop), updateFrom.traverse(loop))
            .mapN { (items1, from1) =>
              SetDecl(ListLang.NonEmpty.Items[Id, NonBinding](items1), from1)(
                using decl.region
              )
            }
        case SetDecl(
              ListLang.NonEmpty.Comp(
                ListLang.Comprehension(ex, b, in, filt)
              ),
              updateFrom
            ) =>
          (loopComp[Id](ex, b, in, filt)(loop), updateFrom.traverse(loop))
            .mapN { (comp1, from1) =>
              SetDecl(ListLang.NonEmpty.Comp(comp1), from1)(using decl.region)
            }
        case RecordConstructor(c, args, updateFrom) =>
          (args.traverse(loopRA), updateFrom.traverse(loop))
            .mapN(RecordConstructor(c, _, _)(using decl.region))
      }

    def loopDec(decl: Declaration): Option[Declaration] =
      decl match {
        case Binding(BindingStatement(n, v, in)) =>
          val thisNames = n.names
          if (thisNames.exists(masks)) None
          else if (thisNames.exists(shadows)) {
            // we only substitute on v
            loop(v)
              .map { v1 =>
                Binding(BindingStatement(n, v1, in))(using decl.region)
              }
          } else {
            // we substitute on both
            (loop(v), in.traverse(loopDec))
              .mapN { (v1, in1) =>
                Binding(BindingStatement(n, v1, in1))(using decl.region)
              }
          }
        case Comment(c) =>
          c.on
            .traverse(loopDec)
            .map { p1 =>
              Comment(CommentStatement(c.message, p1))(using decl.region)
            }
        case DefFn(DefStatement(nm, ta, args, rtype, (body, rest))) =>
          def go(scope: List[Bindable], d0: Declaration): Option[Declaration] =
            if (scope.exists(masks)) None
            else if (scope.exists(shadows)) Some(d0)
            else loopDec(d0)

          val bodyScope = nm :: args.toList.flatMap(_.patternNames)
          val restScope = nm :: Nil

          (body.traverse(go(bodyScope, _)), rest.traverse(go(restScope, _)))
            .mapN { (b, r) =>
              DefFn(DefStatement(nm, ta, args, rtype, (b, r)))(using
                decl.region
              )
            }
        case LeftApply(n, r, v, in) =>
          val thisNames = n.names
          if (thisNames.exists(masks)) None
          else if (thisNames.exists(shadows)) {
            // we only substitute on v
            loop(v)
              .map { v1 =>
                LeftApply(n, r, v1, in)
              }
          } else {
            // we substitute on both
            (loop(v), in.traverse(loopDec))
              .mapN { (v1, in1) =>
                LeftApply(n, r, v1, in1)
              }
          }
        case nb: NonBinding => loop(nb)
      }

    loopDec(in)
  }

  private val identDoc: Document[Identifier] =
    Identifier.document

  private val colonSpace = Doc.text(": ")

  sealed abstract class RecordArg {
    def toDoc: Doc =
      this match {
        case RecordArg.Pair(f, a) =>
          identDoc.document(f) + colonSpace + a.toDoc
        case RecordArg.Simple(f) =>
          identDoc.document(f)
      }
  }
  object RecordArg {
    final case class Pair(field: Bindable, arg: NonBinding) extends RecordArg
    // for cases like:
    // age = 47
    // Person { name: "Frank", age }
    final case class Simple(field: Bindable) extends RecordArg

    def parser(indent: String, declP: P[NonBinding]): P[RecordArg] = {
      val pairFn: P[Bindable => Pair] = {
        val ws = Parser.maybeIndentedOrSpace(indent)
        ((ws.with1.soft *> P.char(':')) *> ws *> declP)
          .map(decl => Pair(_, decl))
      }

      (Identifier.bindableParser ~ (pairFn.?))
        .map {
          case (b, None)     => Simple(b)
          case (b, Some(fn)) => fn(b)
        }
    }
  }

  /** These are all Declarations other than Binding, DefFn and Comment, in other
    * words, things that don't need to start with indentation
    */
  sealed abstract class NonBinding extends Declaration {
    def replaceRegionsNB(r: Region): NonBinding =
      this match {
        case Annotation(term, t) =>
          Annotation(term.replaceRegionsNB(r), t)(using r)
        case Apply(fn, args, s) =>
          Apply(fn.replaceRegionsNB(r), args.map(_.replaceRegionsNB(r)), s)(
            using r
          )
        case op: ApplyOp =>
          op.foldInfix(_.replaceRegionsNB(r)) { (node, left, right) =>
            ApplyOp(left, node.op, right)(using r)
          }
        case CommentNB(CommentStatement(msg, p)) =>
          CommentNB(CommentStatement(msg, p.map(_.replaceRegionsNB(r))))(using
            r
          )
        case IfElse(ifCases, elseCase) =>
          IfElse(
            ifCases.map { case (bool, res) =>
              (bool.replaceRegionsNB(r), res.map(_.replaceRegions(r)))
            },
            elseCase.map(_.replaceRegions(r))
          )(using r)
        case Ternary(t, c, f) =>
          Ternary(
            t.replaceRegionsNB(r),
            c.replaceRegionsNB(r),
            f.replaceRegionsNB(r)
          )
        case Lambda(args, body) =>
          Lambda(args, body.replaceRegions(r))(using r)
        case l: Literal => new Literal(l.lit)(r, l.hasLeadingMinus)
        case Match(rec, arg, branches) =>
          Match(
            rec,
            arg.replaceRegionsNB(r),
            branches.map(_.map { branch =>
              MatchBranch(
                branch.header.traverseGuard[Id](_.replaceRegionsNB(r)),
                branch.body.map(_.replaceRegions(r))
              )(using r)
            })
          )(using r)
        case Matches(a, p, guard) =>
          Matches(
            a.replaceRegionsNB(r),
            p,
            guard.map(_.replaceRegionsNB(r))
          )(using r)
        case Parens(p)        => Parens(p.replaceRegions(r))(using r)
        case TupleCons(items) =>
          TupleCons(items.map(_.replaceRegionsNB(r)))(using r)
        case Var(b)          => Var(b)(using r)
        case StringDecl(nel) =>
          val ne1 = nel.map {
            case StringDecl.Literal(_, s) => StringDecl.Literal(r, s)
            case StringDecl.CharExpr(e)   =>
              StringDecl.CharExpr(e.replaceRegionsNB(r))
            case StringDecl.StrExpr(e) =>
              StringDecl.StrExpr(e.replaceRegionsNB(r))
          }
          StringDecl(ne1)(using r)
        case ListDecl(ListLang.Cons(items)) =>
          ListDecl(ListLang.Cons(items.map(_.map(_.replaceRegionsNB(r)))))(using
            r
          )
        case ListDecl(ListLang.Comprehension(ex, b, in, filter)) =>
          ListDecl(
            ListLang.Comprehension(
              ex.map(_.replaceRegionsNB(r)),
              b,
              in.replaceRegionsNB(r),
              filter.map(_.replaceRegionsNB(r))
            )
          )(using r)
        case DictDecl(ListLang.Cons(items), updateFrom) =>
          DictDecl(
            ListLang.Cons(items.map(_.map(_.replaceRegionsNB(r)))),
            updateFrom.map(_.replaceRegionsNB(r))
          )(using r)
        case DictDecl(ListLang.Comprehension(ex, b, in, filter), updateFrom) =>
          DictDecl(
            ListLang.Comprehension(
              ex.map(_.replaceRegionsNB(r)),
              b,
              in.replaceRegionsNB(r),
              filter.map(_.replaceRegionsNB(r))
            ),
            updateFrom.map(_.replaceRegionsNB(r))
          )(using r)
        case SetDecl(ListLang.NonEmpty.Items(items), updateFrom) =>
          SetDecl(
            ListLang.NonEmpty.Items[Id, NonBinding](
              items.map(_.replaceRegionsNB(r))
            ),
            updateFrom.map(_.replaceRegionsNB(r))
          )(using r)
        case SetDecl(
              ListLang.NonEmpty.Comp(
                ListLang.Comprehension(ex, b, in, filter)
              ),
              updateFrom
            ) =>
          SetDecl(
            ListLang.NonEmpty.Comp(
              ListLang.Comprehension[Id, NonBinding, Pattern.Parsed](
                ex.replaceRegionsNB(r),
                b,
                in.replaceRegionsNB(r),
                filter.map(_.replaceRegionsNB(r))
              )
            ),
            updateFrom.map(_.replaceRegionsNB(r))
          )(using r)
        case RecordConstructor(c, args, updateFrom) =>
          val args1 = args.map {
            case RecordArg.Simple(b)  => RecordArg.Simple(b)
            case RecordArg.Pair(k, v) =>
              RecordArg.Pair(k, v.replaceRegionsNB(r))
          }
          val update1 = updateFrom.map(_.replaceRegionsNB(r))
          RecordConstructor(c, args1, update1)(using r)
      }
  }

  object NonBinding {
    implicit val document: Document[NonBinding] =
      Document.instance(_.toDoc)
  }

  /** These are "binding" kinds, (not-NonBinding)
    */
  case class Binding(
      binding: BindingStatement[Pattern.Parsed, NonBinding, Padding[
        Declaration
      ]]
  )(using val region: Region)
      extends Declaration
  case class Comment(comment: CommentStatement[Padding[Declaration]])(implicit
      val region: Region
  ) extends Declaration
  case class DefFn(
      deffn: DefStatement[
        Pattern.Parsed,
        (OptIndent[Declaration], Padding[Declaration])
      ]
  )(using val region: Region)
      extends Declaration
  case class LeftApply(
      arg: Pattern.Parsed,
      argRegion: Region,
      fn: NonBinding,
      result: Padding[Declaration]
  ) extends Declaration {
    def region: Region = argRegion + result.padded.region
    def rewrite: NonBinding = {
      val lam = Lambda(NonEmptyList.one(arg), result.padded)(using
        argRegion + result.padded.region
      )
      def appendToOutermostApply(argFn: NonBinding): NonBinding =
        argFn match {
          // Parentheses around plain expressions are syntactic wrappers.
          // Peel them so `p <- foo(a)` and `p <- (foo(a))` desugar the same.
          case Parens(nb: NonBinding) =>
            appendToOutermostApply(nb)
          case Apply(fn, args, kind) =>
            val newArgs = args :+ lam
            Apply(fn, newArgs, kind)(using argFn.region + lam.region)
          case other =>
            Apply(other, NonEmptyList.one(lam), ApplyKind.Parens)(using
              other.region + lam.region
            )
        }

      appendToOutermostApply(fn)
    }
  }

  //
  // We use the pattern of an implicit region for two reasons:
  // 1. we don't want the region to play a role in pattern matching or equality, since it is about
  //    error reporting, and if we include it in equality it massively complicates tests.
  // 2. we want to be able to construct these for tests dummy values, so we can set up an implicit
  //    value in tests and construct them.
  // These reasons are a bit abusive, and we may revisit this in the future
  //
  case class Annotation(fn: NonBinding, tpe: TypeRef)(implicit
      val region: Region
  ) extends NonBinding
  case class Apply(
      fn: NonBinding,
      args: NonEmptyList[NonBinding],
      kind: ApplyKind
  )(using val region: Region)
      extends NonBinding
  case class ApplyOp(
      left: NonBinding,
      op: Identifier.Operator,
      right: NonBinding
  )(using val opRegion: Region)
      extends NonBinding {
    val region = left.region + right.region

    def opVar: Var = Var(op)(using opRegion)

    // A flat line of source can build an arbitrarily deep tree on either
    // side. Visit its operands in source order and combine bottom up.
    // Parentheses are leaves here and start a separate infix chain.
    private[bosatsu] def foldInfix[A](leaf: NonBinding => A)(
        combine: (ApplyOp, A, A) => A
    ): A = {
      sealed trait Frame
      case class VisitRight(node: ApplyOp) extends Frame
      case class Combine(node: ApplyOp, left: A) extends Frame
      var pending = List.empty[Frame]

      @annotation.tailrec
      def descend(expr: NonBinding): A =
        expr match {
          case node: ApplyOp =>
            pending = VisitRight(node) :: pending
            descend(node.left)
          case term => leaf(term)
        }

      var result = descend(this)
      while (pending.nonEmpty) {
        val frame = pending.head
        pending = pending.tail
        frame match {
          case VisitRight(node) =>
            pending = Combine(node, result) :: pending
            result = descend(node.right)
          case Combine(node, left) =>
            result = combine(node, left, result)
        }
      }
      result
    }

    private[Declaration] def foldNames(initial: SortedSet[Bindable])(
        visit: (NonBinding, SortedSet[Bindable]) => SortedSet[Bindable],
        include: Bindable => Boolean
    ): SortedSet[Bindable] = {
      var names = initial
      foldInfix(term => names = visit(term, names)) { (node, _, _) =>
        if (include(node.op)) names += node.op
      }
      names
    }

    def toApply: Apply =
      Apply(opVar, NonEmptyList(left, right :: Nil), ApplyKind.Parens)(using
        region
      )
  }
  case class CommentNB(comment: CommentStatement[Padding[NonBinding]])(implicit
      val region: Region
  ) extends NonBinding

  case class IfElse(
      ifCases: NonEmptyList[(NonBinding, OptIndent[Declaration])],
      elseCase: OptIndent[Declaration]
  )(using val region: Region)
      extends NonBinding
  case class Ternary(
      trueCase: NonBinding,
      cond: NonBinding,
      falseCase: NonBinding
  ) extends NonBinding {
    val region = trueCase.region + falseCase.region
  }
  case class Lambda(args: NonEmptyList[Pattern.Parsed], body: Declaration)(
      implicit val region: Region
  ) extends NonBinding
  // The minus is syntax even when the parsed value loses it (e.g. -0).
  // Like the region, it does not participate in literal equality.
  case class Literal(lit: Lit)(
      val region: Region,
      private[bosatsu] val hasLeadingMinus: Boolean
  ) extends NonBinding
  object Literal {
    def apply(lit: Lit)(using region: Region): Literal =
      new Literal(lit)(region, hasLeadingMinus = false)
  }

  enum MatchBranchHeader derives CanEqual {
    case Case(pattern: Pattern.Parsed, guard: Option[NonBinding])
    case If(guard: NonBinding)
    case Else

    def traverseGuard[F[_]: Applicative](
        fn: NonBinding => F[NonBinding]
    ): F[MatchBranchHeader] =
      this match {
        case Case(pattern, guard) => guard.traverse(fn).map(Case(pattern, _))
        case If(guard)            => fn(guard).map(If(_))
        case Else                 => Applicative[F].pure(Else)
      }
  }

  case class MatchBranch(
      header: MatchBranchHeader,
      body: OptIndent[Declaration]
  )(using val patternRegion: Region)
      derives CanEqual {
    def pattern: Pattern.Parsed =
      header match {
        case MatchBranchHeader.Case(pattern, _) => pattern
        case _                                  => Pattern.WildCard
      }

    def guard: Option[NonBinding] =
      header match {
        case MatchBranchHeader.Case(_, guard) => guard
        case MatchBranchHeader.If(guard)      => Some(guard)
        case MatchBranchHeader.Else           => None
      }
  }

  object MatchBranch {
    def apply(
        pattern: Pattern.Parsed,
        guard: Option[NonBinding],
        body: OptIndent[Declaration]
    )(using Region): MatchBranch =
      MatchBranch(MatchBranchHeader.Case(pattern, guard), body)
  }

  case class Match(
      kind: MatchKind,
      arg: NonBinding,
      cases: OptIndent[NonEmptyList[MatchBranch]]
  )(using val region: Region)
      extends NonBinding
  case class Matches(
      arg: NonBinding,
      pattern: Pattern.Parsed,
      guard: Option[NonBinding]
  )(implicit
      val region: Region
  ) extends NonBinding
  case class Parens(of: Declaration)(using val region: Region)
      extends NonBinding
  case class TupleCons(items: List[NonBinding])(using val region: Region)
      extends NonBinding
  case class Var(name: Identifier)(using val region: Region) extends NonBinding

  /** This represents code like: Foo { bar: 12 }
    */
  case class RecordConstructor(
      cons: Constructor,
      args: List[RecordArg],
      updateFrom: Option[NonBinding] = None
  )(implicit
      val region: Region
  ) extends NonBinding

  /** This represents interpolated strings
    */
  case class StringDecl(items: NonEmptyList[StringDecl.Part])(implicit
      val region: Region
  ) extends NonBinding
  object StringDecl {
    sealed abstract class Part
    case class Literal(region: Region, toStr: String) extends Part
    case class StrExpr(nonBinding: NonBinding) extends Part
    case class CharExpr(nonBinding: NonBinding) extends Part
  }

  /** This represents the list construction language
    */
  case class ListDecl(list: ListLang[SpliceOrItem, NonBinding, Pattern.Parsed])(
      implicit val region: Region
  ) extends NonBinding

  /** Here are dict constructors and comprehensions
    */
  case class DictDecl(
      list: ListLang[KVPair, NonBinding, Pattern.Parsed],
      updateFrom: Option[NonBinding]
  )(implicit val region: Region)
      extends NonBinding

  /** Here are set constructors and comprehensions, such as `{a, b}` and `{f(x)
    * for x in xs}`. As in DictDecl, updateFrom is the trailing `..base` that
    * the items are added to. A set literal has at least one item, because `{}`
    * is a DictDecl.
    */
  case class SetDecl(
      list: ListLang.NonEmpty[Id, NonBinding, Pattern.Parsed],
      updateFrom: Option[NonBinding]
  )(implicit val region: Region)
      extends NonBinding

  private def matchHeaderKeyword(keyword: String): P[Unit] =
    // Backtrack only at keyword boundary so `loop(...)` stays a normal
    // identifier/apply expression while `loop <target>:` parses as a header.
    ((P.string(keyword) <* P.charIn(Set(' ', '\t')).peek).backtrack).void

  val matchKindParser: P[MatchKind] =
    matchHeaderKeyword("match")
      .as(MatchKind.Match)
      .orElse(
        matchHeaderKeyword("recur")
          .as(MatchKind.Recur)
      )
      .orElse(
        matchHeaderKeyword("loop")
          .as(MatchKind.Loop)
      )

  /** A pattern can also be a declaration in some cases
    *
    * TODO, patterns don't parse with regions, so we lose track of precise
    * (https://github.com/johnynek/bosatsu/issues/132) position information if
    * we want to point to an inner portion of it
    */
  def toPattern(d: NonBinding): Option[Pattern.Parsed] =
    d match {
      case Annotation(term, tpe) =>
        toPattern(term).map(Pattern.Annotation(_, tpe))
      case Var(nm @ Identifier.Constructor(_)) =>
        Some(
          Pattern.PositionalStruct(
            Pattern.StructKind.Named(nm, Pattern.StructKind.Style.TupleLike),
            Nil
          )
        )
      case Var(v: Bindable) => Some(Pattern.Var(v))
      case Literal(lit)     => Some(Pattern.Literal(lit))
      case StringDecl(NonEmptyList(StringDecl.Literal(_, s), Nil)) =>
        Some(Pattern.Literal(Lit.Str(s)))
      case StringDecl(items) =>
        def toStrPart(p: StringDecl.Part): Option[Pattern.StrPart] =
          p match {
            case StringDecl.Literal(_, str) => Some(Pattern.StrPart.LitStr(str))
            case StringDecl.StrExpr(Var(v: Bindable)) =>
              Some(Pattern.StrPart.NamedStr(v))
            case StringDecl.CharExpr(Var(v: Bindable)) =>
              Some(Pattern.StrPart.NamedChar(v))
            case _ => None
          }
        items.traverse(toStrPart).map(Pattern.StrPat(_))
      case ListDecl(ListLang.Cons(elems)) =>
        val optParts: Option[List[Pattern.ListPart[Pattern.Parsed]]] =
          elems.traverse {
            case SpliceOrItem.Splice(Var(bn: Bindable)) =>
              Some(Pattern.ListPart.NamedList(bn))
            case SpliceOrItem.Item(p) =>
              toPattern(p).map(Pattern.ListPart.Item(_))
            case _ => None
          }
        optParts.map(Pattern.ListPat(_))
      case ApplyOp(left, Identifier.Operator("|"), right) =>
        // this could be a pattern
        (toPattern(left), toPattern(right)).mapN { (l, r) =>
          Pattern.union(l, r :: Nil)
        }
      case Apply(Var(nm @ Identifier.Constructor(_)), args, ApplyKind.Parens) =>
        args.traverse(toPattern(_)).map { argPats =>
          Pattern.PositionalStruct(
            Pattern.StructKind.Named(nm, Pattern.StructKind.Style.TupleLike),
            argPats.toList
          )
        }
      case TupleCons(ps) =>
        ps.traverse(toPattern(_)).map { argPats =>
          Pattern.PositionalStruct(Pattern.StructKind.Tuple, argPats.toList)
        }
      case Parens(p: NonBinding)               => toPattern(p)
      case RecordConstructor(cons, args, None) =>
        args
          .traverse {
            case RecordArg.Simple(b)  => Some(Left(b))
            case RecordArg.Pair(k, v) =>
              toPattern(v).map { vpat =>
                Right((k, vpat))
              }
          }
          .flatMap {
            case h :: tail =>
              Some(
                Pattern.recordPat(cons, NonEmptyList(h, tail))(
                  Pattern.StructKind.Named(_, _)
                )
              )
            case Nil =>
              None
          }
      case RecordConstructor(_, _, Some(_)) =>
        None
      case _ => None
    }

  val eqP: P[Unit] = P.char('=') <* (!Operators.multiToksP)
  val leftApplyFnP: P[Unit] = P.string("<-") <* (!Operators.multiToksP)
  val rightArrow: P[Unit] = P.string("->") <* (!Operators.multiToksP)

  def bindOp: P[PatternBindKind] = PatternBindKind.parser

  private def restP(parser: Indy[Declaration]): Indy[Padding[Declaration]] =
    parser.indentBefore.mapF(Padding.parser(_))

  def commentP(parser: Indy[Declaration]): Parser.Indy[Declaration] =
    CommentStatement
      .parser(indent =>
        Padding.parser(P.string0(indent).with1 *> parser(indent))
      )
      .region
      .map { case (r, c) =>
        c.on.padded match {
          case nb: NonBinding =>
            CommentNB(CommentStatement(c.message, Padding(c.on.lines, nb)))(
              using r
            )
          case _ =>
            Comment(c)(using r)
        }
      }

  def commentNBP(parser: P[NonBinding]): Indy[CommentNB] =
    CommentStatement
      .parser(indent =>
        Padding.parser(
          P.string0(indent).with1 *> (Parser.maybeSpace.soft.with1 *> parser)
        )
      )
      .region
      .map { case (r, c) => CommentNB(c)(using r) }

  def defP(parser: Indy[Declaration]): Indy[DefFn] = {
    val restParser: Indy[(OptIndent[Declaration], Padding[Declaration])] =
      OptIndent.indy(parser).product(Indy.lift(toEOL1) *> restP(parser))

    restParser.mapF { rp =>
      DefStatement
        .parser(
          Pattern.bindParser,
          maybeSpace.with1 *> rp
        )
        .region
        .map { case (r, d) => DefFn(d)(using r) }
    }
  }

  def ifElseP(arg: Indy[NonBinding], expr: Indy[Declaration]): Indy[IfElse] = {

    def ifelif(str: String): Indy[(NonBinding, OptIndent[Declaration])] =
      OptIndent.block(Indy.lift(Parser.keySpace(str)).cutRight(arg), expr)

    /*
     * We don't need to parse the else term to the end,
     * EOL is a kind of a separator we only have in between
     */
    val elseTerm: Indy[OptIndent[Declaration]] =
      OptIndent
        .block(Indy.lift(P.string("else") <* maybeSpace), expr)
        .map(_._2)

    val elifs1 =
      ifelif("elif").nonEmptyList(sepIndy =
        Indy.toEOLIndentWithComments
      ) <* Indy.toEOLIndentWithComments

    val notIfs = Indy { indent =>
      elifs1(indent).?.with1 ~ elseTerm(indent)
    }.maybeMore

    (ifelif("if") <* Indy.toEOLIndentWithComments)
      .cutThen(notIfs)
      .region
      .map { case (region, (ifcase, (optElses, elseBody))) =>
        val elses =
          optElses match {
            case None    => Nil
            case Some(s) =>
              s.toList // type inference works better than fold sadly
          }
        IfElse(NonEmptyList(ifcase, elses), elseBody)(using region)
      }
  }

  def stringDeclOrLit(inner: Indy[NonBinding]): Indy[NonBinding] = {
    val start = P.string("${").as((a: NonBinding) => StringDecl.StrExpr(a)) |
      P.string("$.{").as((a: NonBinding) => StringDecl.CharExpr(a))
    val end = P.char('}')
    val q1 = '\''
    val q2 = '"'

    inner.mapF { p =>
      val plist = StringUtil
        .interpolatedString(q1, start, p, end)
        .orElse(StringUtil.interpolatedString(q2, start, p, end))

      plist.region.map {
        case (r, Nil) =>
          // this is the empty string:
          Literal(Lit.EmptyStr)(using r)
        case (r, Right((_, str)) :: Nil) =>
          Literal(Lit.Str(str))(using r)
        case (r, h :: tail) =>
          StringDecl(NonEmptyList(h, tail).map {
            case Right((region, str)) => StringDecl.Literal(region, str)
            case Left(expr)           => expr
          })(using r)
      }
    }
  }

  def lambdaP(parser: Indy[Declaration]): Indy[Lambda] = {
    val noSlashParamsArrow =
      // patterns are ambiguous with expressions wo se need backtracking
      MaybeTupleOrParens.parser(
        Pattern.bindParser
      ) <* (maybeSpace *> ((!Operators.operatorToken) *> rightArrow))

    val noSlash = OptIndent
      .blockLike(Indy.lift(noSlashParamsArrow.backtrack), parser, P.unit)
      .region
      .map { case (r, (rawPat, body)) =>
        val args = rawPat match {
          case MaybeTupleOrParens.Bare(b) =>
            NonEmptyList.one(b)
          case MaybeTupleOrParens.Parens(p) =>
            NonEmptyList.one(p)
          case MaybeTupleOrParens.Tuple(Nil) =>
            // consider this the same as the pattern ()
            NonEmptyList.one(Pattern.tuple(Nil))
          case MaybeTupleOrParens.Tuple(h :: tail) =>
            // we consider a top level non-empty tuple to be a list:
            NonEmptyList(h, tail)
        }
        Lambda(args, body.get)(using r)
      }

    noSlash
  }

  def matchP(arg: Indy[NonBinding], expr: Indy[Declaration]): Indy[Match] = {
    val withTrailingExpr = expr.cutLeftP(maybeSpace)

    def branch(header: Indy[(Region, MatchBranchHeader)]): Indy[MatchBranch] =
      OptIndent.block(header, withTrailingExpr).map {
        case ((region, head), body) => MatchBranch(head, body)(using region)
      }

    val caseHeader: Indy[(Region, MatchBranchHeader)] = Indy { indent =>
      val pattern =
        (P.string("case") *> spaces).with1 *> Pattern.matchParser.region
      val guard = ((spaces *> keySpace("if")).backtrack *> arg(indent)).?
      (pattern ~ guard).map { case ((region, pat), cond) =>
        (region, MatchBranchHeader.Case(pat, cond))
      }
    }

    val ifHeader: Indy[(Region, MatchBranchHeader)] = Indy { indent =>
      ((P.string("if").region.soft <* spaces) ~ arg(indent)).map {
        case ((region, _), guard) => (region, MatchBranchHeader.If(guard))
      }
    }

    val elseHeader: Indy[(Region, MatchBranchHeader)] =
      Indy.lift(
        (P.string("else").region.soft <* (maybeSpace ~ P.char(':')).peek)
          .map { case (region, _) => (region, MatchBranchHeader.Else) }
      )

    val caseBranch = branch(caseHeader)
    val caseOrIfBranch = branch(Indy(i => caseHeader(i).orElse(ifHeader(i))))
    val elseBranch = branch(elseHeader)

    def branchList(
        indent: String,
        indented: Boolean
    ): P[NonEmptyList[MatchBranch]] = {
      val leadingComments: P0[Unit] =
        ((maybeSpace.with1.soft *> Parser.lineComment)
          .orElse(Parser.lineComment) <* toEOL1 <* P.string0(indent)).rep0.void
      val sep = Indy.toEOLIndentWithComments
      val branches =
        if (indented) {
          val ordinary = caseOrIfBranch.nonEmptyList(sep)(indent)
          val fallback = elseBranch(indent)
          // A fallback at this indentation belongs to this match. An enclosing
          // if can still use an extra-indented else at a shallower indentation.
          val trailing = (sep(indent).backtrack.soft *> fallback).?
          (ordinary ~ trailing)
            .map { case (arms, last) => last.fold(arms)(arms.append) }
            .orElse(fallback.map(NonEmptyList.one))
        } else caseBranch.nonEmptyList(sep)(indent)
      (leadingComments.with1.soft *> branches).orElse(branches)
    }

    val left: Indy[(MatchKind, NonBinding)] = Indy { indent =>
      // Keep `loop` contextual in declaration position:
      // - `loop = ...` should remain a normal binding
      // - malformed recursion headers should commit once the header is chosen
      ((((matchKindParser <* spaces).soft <* P.not(P.char('='))) ~ arg(
        indent
      )) <* maybeSpace)
    }
    Indy { indent =>
      // An inline match shares the enclosing indentation, where a following
      // `if` or `else` can belong to the enclosing expression.
      val branches = Indy(i => branchList(i, indented = i != indent))
      OptIndent.block(left, branches)(indent)
    }.region
      .map { case (r, ((kind, arg), branches)) =>
        Match(kind, arg, branches)(using r)
      }
  }

  /** These are keywords inside declarations (if, match, def) that cannot be
    * used by identifiers
    */
  val keywords: Set[String] =
    Set(
      "from",
      "import",
      "if",
      "else",
      "elif",
      "match",
      "matches",
      "def",
      "recur",
      "struct",
      "enum"
    )

  /** A Parser that matches keywords
    */
  val keywordsP: P[Unit] =
    P.oneOf(keywords.toList.sorted.map(P.string(_))) <* spaces

  val varP: P[Var] =
    (!keywordsP).with1 *> Identifier.bindableParser.region.map { case (r, i) =>
      Var(i)(using r)
    }

  // this returns a Var with a Constructor or a RecordConstrutor
  def recordConstructorP(
      indent: String,
      declP: P[NonBinding],
      noAnn: P[NonBinding]
  ): P[NonBinding] = {
    val ws = Parser.maybeIndentedOrSpace(indent)
    val kv: P[RecordArg] = RecordArg.parser(indent, noAnn)
    val kvs = Parser.nonEmptyListToList(kv.nonEmptyListOfWs(ws))
    val kvsNoTrail = Parser.nonEmptyListToList(
      kv.nonEmptyListOfWsSep(ws, P.char(',').void, allowTrailing = false)
    )
    val sep: P0[Unit] = (ws.soft ~ P.char(',') ~ ws).void
    val trailingSep: P0[Unit] = sep.?.void

    val spread: P[NonBinding] = {
      val rejectPatternSpread =
        P.string("...") *>
          P.failWith(
            "`...` is only valid in patterns; use `..expr` in record constructors"
          )
      rejectPatternSpread.orElse(P.string("..") *> ws *> noAnn)
    }

    val argsWithSpread: P0[(List[RecordArg], Option[NonBinding])] =
      ((kvsNoTrail <* sep) ~ spread <* trailingSep).map { case (args, from) =>
        (args, Some(from): Option[NonBinding])
      }

    val spreadOnly: P0[(List[RecordArg], Option[NonBinding])] =
      (spread <* trailingSep).map(from => (Nil, Some(from): Option[NonBinding]))

    val argsOnly: P0[(List[RecordArg], Option[NonBinding])] =
      kvs.map(args => (args, None: Option[NonBinding]))

    val recParts: P0[(List[RecordArg], Option[NonBinding])] =
      argsWithSpread.backtrack
        .orElse(spreadOnly)
        .orElse(argsOnly)
        .orElse(P.pure((Nil, None: Option[NonBinding])))

    // here is the record style: Foo {x: 1, ...
    val recArgs: P[(List[RecordArg], Option[NonBinding])] =
      (maybeSpace.with1.soft *> P.char('{') *> ws *> recParts) <* (ws ~ P.char(
        '}'
      ))

    // here is tuple style: Foo(a, b) and Foo()
    val tupArgs = declP.parensLines0Cut.region.map {
      case (r, Nil) => { (nm: Var) =>
        val unitArg = TupleCons(Nil)(using r)
        Apply(nm, NonEmptyList.one(unitArg), ApplyKind.Parens0)(using
          nm.region + r
        )
      }
      case (r, h :: tail) => { (nm: Var) =>
        Apply(nm, NonEmptyList(h, tail), ApplyKind.Parens)(using
          nm.region + r
        )
      }
    }

    (Identifier.consParser ~ Parser.either(recArgs, tupArgs).?).region
      .map {
        case (region, (n, Some(Left((args, updateFrom))))) =>
          RecordConstructor(n, args, updateFrom)(using region)
        case (region, (n, Some(Right(build)))) =>
          build(Var(n)(using region))
        case (region, (n, None)) =>
          Var(n)(using region)
      }
  }

  sealed abstract class PatternBindKind derives CanEqual
  object PatternBindKind {

    case object Equals extends PatternBindKind
    case object LeftApplyFn extends PatternBindKind

    val parser: P[PatternBindKind] =
      eqP.as(Equals) | leftApplyFnP.as(LeftApplyFn)
  }

  private def patternBind(
      nonBindingParser: Indy[NonBinding],
      decl: Indy[Declaration]
  ): Indy[Declaration] = {
    val pat = MaybeTupleOrParens.parser(Pattern.bindParser)
    val patPart =
      pat.region ~ (maybeSpace *> PatternBindKind.parser <* maybeSpace)
    val parser = nonBindingParser <* Indy.lift(toEOL1)
    // we can't cut the pattern here because we have some ambiguity in declarations
    // allow = to be like a block, we can continue on the next line indented
    OptIndent
      .blockLike(Indy.lift(patPart.backtrack), parser, P.unit)
      .cutThen(restP(decl))
      .region
      .map { case (region, ((((preg, rawPat), pbk), value), decl)) =>
        pbk match {
          case PatternBindKind.Equals =>
            // TODO: we should keep the pattern region (https://github.com/johnynek/bosatsu/issues/962)
            val pat = Pattern.fromMaybeTupleOrParens(rawPat)
            Binding(BindingStatement(pat, value.get, decl))(using region)
          case PatternBindKind.LeftApplyFn =>
            val pat = Pattern.fromMaybeTupleOrParens(rawPat)
            LeftApply(pat, preg, value.get, decl)

        }
      }
  }

  private def listP(p: P[NonBinding], src: P[NonBinding]): P[ListDecl] =
    ListLang
      .parser(p, src, Pattern.bindParser)
      .region
      .map { case (r, l) => ListDecl(l)(using r) }

  // A `{ ... }` literal is a DictDecl or a SetDecl.
  private def bracesP(p: P[NonBinding], src: P[NonBinding]): P[NonBinding] =
    ListLang
      .bracesParser(p, src, Pattern.bindParser)
      .region
      .map {
        case (r, (ListLang.Braces.OfDict(l), base)) =>
          DictDecl(l, base)(using r)
        case (r, (ListLang.Braces.OfSet(l), base)) => SetDecl(l, base)(using r)
      }

  val lits: P[Literal] = {
    val literal =
      Lit.float64Parser.backtrack | Lit.integerParser | Lit.codePointParser
    (P.char('-').peek.?.with1 ~ literal).region.map { case (r, (minus, l)) =>
      new Literal(l)(r, minus.isDefined)
    }
  }

  // the modes of the NonBinding parser
  sealed abstract private class ParseMode(
      val isBranchArg: Boolean,
      val isComprehensionSource: Boolean,
      val allowGuardedMatchesElse: Boolean
  ) derives CanEqual
  private object ParseMode {
    case object NB extends ParseMode(false, false, true)
    case object NBNoGuardedMatchesElse extends ParseMode(false, false, false)
    case object BranchArg extends ParseMode(true, false, true)
    case object BranchArgNoGuardedMatchesElse
        extends ParseMode(true, false, false)
    case object ComprehensionSource extends ParseMode(false, true, true)

    given cats.Eq[ParseMode] = cats.Eq.fromUniversalEquals
  }
  /*
   * The parsers are memoized by indentation, and the NonBinding parsers
   * also by mode. A Declaration parser tries Bind, Def and Comment, then
   * the NB parser of its indentation. The two caches refer to each other
   * only inside P.defer or an Indy, so building one parser builds no
   * other, except that a Declaration parser builds its NB parser.
   */
  private val nonBindingParserCache: ((ParseMode, String)) => P[NonBinding] =
    Memoize.memoizeDagHashedConcurrent[(ParseMode, String), P[NonBinding]] {
      case ((pm, indent), rec) =>
        // TODO:
        // since we do a hard set of the mode in these, we lose the thread if we are inside a
        // BranchArg so the trailing values : should be interpretted as a the branch end.
        // This may actually make the file ambiguous in some cases, or at least point
        // to a strange place on parse errors.
        //
        // I think we need to separate block-like expressions using : from NonBinding
        // and make sure that we don't have block like expressions in certain places

        val recurseDecl: P[Declaration] = P.defer(
          declParserCache(indent)
        ) // needs to be inside a P for laziness
        val recIndy: Indy[Declaration] = Indy(i => declParserCache(i))

        // TODO: aren't NonBinding independent of indentation level>
        val recNonBind: P[NonBinding] =
          P.defer(rec((ParseMode.NB, indent)))
        val recNBIndy: Indy[NonBinding] = Indy(i => rec((ParseMode.NB, i)))

        val recArg: P[NonBinding] = P.defer(
          rec((ParseMode.BranchArg, indent))
        )
        val recArgIndy: Indy[NonBinding] =
          Indy(i => rec((ParseMode.BranchArg, i)))
        val recNBNoGuardedMatchesElse: P[NonBinding] =
          P.defer(
            rec((ParseMode.NBNoGuardedMatchesElse, indent))
          )
        val recArgNoGuardedMatchesElse: P[NonBinding] = P.defer(
          rec((ParseMode.BranchArgNoGuardedMatchesElse, indent))
        )

        val recComp: P[NonBinding] = P
          .defer(rec((ParseMode.ComprehensionSource, indent)))

        val nestedBlock: P[Region => Declaration.NonBinding] = {

          /** we can either do: ( y = 1 y) starting a new declaration without
            * indentation, or ( y = 1 y) where we allow more indentation.
            */
          val noIndent = recurseDecl
          val withIndent = Parser.newline *> Parser.spaces.string.flatMap {
            indent => recIndy(indent)
          }
          maybeSpace.with1 *> (withIndent | noIndent).map { d => (r: Region) =>
            Parens(d)(using r)
          } <* maybeSpacesAndLines
        }

        val tupOrPar: P[NonBinding] =
          // TODO: the backtrack here is bad... (https://github.com/johnynek/bosatsu/issues/344)
          Parser
            .parens(
              ((maybeSpacesAndLines.with1.soft *> ((recNonBind <* (!(maybeSpace ~ bindOp))).backtrack <* maybeSpacesAndLines)).tupleOrParens0
                .map {
                  case Left(p)    => { (r: Region) => Parens(p)(using r) }
                  case Right(tup) => { (r: Region) =>
                    TupleCons(tup.toList)(using r)
                  }
                })
                .orElse(nestedBlock)
                // or it could be () which is just unit
                .orElse(P.pure((r: Region) => TupleCons(Nil)(using r))),
              P.unit
            )
            .region
            .map { case (r, fn) => fn(r) }

        // since x -> y: t will parse like x -> (y: t)
        // if we are in a branch arg, we can't parse annotations on the body of the lambda
        val lambBody: Indy[Declaration] =
          if (pm.isBranchArg)
            Indy(i => rec((ParseMode.BranchArg, i)))
          else recIndy
        val ternaryElseP =
          if (pm.isBranchArg) recArg else recNonBind
        val ternaryCondP =
          if (pm.isBranchArg) recArgNoGuardedMatchesElse
          else recNBNoGuardedMatchesElse

        val allNonBind: P[NonBinding] =
          P.defer(
            P.oneOf(
              lambdaP(lambBody)(indent) ::
                ifElseP(recArgIndy, recIndy)(indent) ::
                matchP(recArgIndy, recIndy)(indent) ::
                bracesP(recArg, recComp) ::
                varP ::
                listP(recNonBind, recComp) ::
                lits ::
                stringDeclOrLit(recNBIndy)(indent) ::
                tupOrPar ::
                recordConstructorP(indent, recNonBind, recArg) ::
                // TODO: comment is ambiguous with binding/non-binding... (https://github.com/johnynek/bosatsu/issues/326)
                // so it prevents us commenting a binding statement
                commentNBP(recNonBind)(indent) ::
                Nil
            )
          )

        /*
         * This is where we parse application, either direct, or dot-style
         */
        val applied: P[NonBinding] = {
          // here we are using . syntax foo.bar(1, 2)
          // we also allow foo.(anyExpression)(1, 2)
          val fn = varP.orElse(recNonBind.parensCut)
          val slashcontinuation = ((maybeSpace ~ P.char(
            '\\'
          ) ~ toEOL1).backtrack ~ Parser.maybeSpacesAndLines).?.void
          // 0 or more args
          val dotParams = recNonBind.parensLines0Cut
          val justDot =
            P.not(P.string(".\"") | P.string(".'")).with1 *> P.char('.')
          val dotApply: P[NonBinding => NonBinding] =
            (slashcontinuation.with1 *> justDot *> (fn ~ dotParams)).region
              .map {
                case (r2, (fn, args)) => { (head: NonBinding) =>
                  Apply(fn, NonEmptyList(head, args), ApplyKind.Dot)(using
                    head.region + r2
                  )
                }
              }

          // here we directly call a function foo(1, 2)
          val applySuffix: P[NonBinding => NonBinding] =
            recNonBind.parensLines0Cut.region
              .map {
                case (r, args) => { (fn: NonBinding) =>
                  args match {
                    case Nil =>
                      val unitArg = TupleCons(Nil)(using r)
                      Apply(fn, NonEmptyList.one(unitArg), ApplyKind.Parens0)(
                        using fn.region + r
                      )
                    case h :: tail =>
                      Apply(fn, NonEmptyList(h, tail), ApplyKind.Parens)(using
                        fn.region + r
                      )
                  }
                }
              }

          def repFn[A](fn: P[A => A]): P0[A => A] =
            fn.rep0.map { opList => (a: A) =>
              opList.foldLeft(a)((arg, fn) => fn(arg))
            }

          (allNonBind ~ repFn(dotApply.orElse(applySuffix)))
            .map { case (a, f) => f(a) }
        }
        // lower priority than calls is type annotation
        val annotated: P[NonBinding] =
          if (pm.isBranchArg) applied
          else {
            val an: P[NonBinding => NonBinding] =
              TypeRef.annotationParser
                // TODO remove this backtrack, (https://github.com/johnynek/bosatsu/issues/344)
                // currently we can confuse ending a block with type annotation
                // without backtracking here due to nesting losing track of
                // when a trailing item is in a BranchArg in e.g. match or if bodies
                .backtrack.region
                .map {
                  case (r, tpe) => { (nb: NonBinding) =>
                    Annotation(nb, tpe)(using nb.region + r)
                  }
                }

            applied.maybeAp(an)
          }

        // matched
        val matched: P[NonBinding] = {
          val spaceBeforeIf: P[Unit] = P.charIn(Set(' ', '\t')).rep.void
          val guardIf: P[Unit] = (spaceBeforeIf *> P.string("if")).void
          val guardPrefix: P[Unit] = spaceBeforeIf *> Parser.keySpace("if")
          def stripsSyntacticGuardParens(g: NonBinding): Boolean =
            g match {
              case Annotation(of, _) => stripsSyntacticGuardParens(of)
              case Lambda(_, _) | IfElse(_, _) | Match(_, _, _) |
                  Ternary(_, _, _) =>
                true
              case _ =>
                false
            }

          def stripSyntacticGuardParens(g: NonBinding): NonBinding =
            g match {
              case Parens(inner: NonBinding)
                  if stripsSyntacticGuardParens(inner) =>
                inner
              case _ =>
                g
            }
          val guard: P0[Option[NonBinding]] =
            // Peek for bare `if` so `x matches p if` stays committed to parsing
            // a guard even when the guard expression is missing. We also parse
            // guards with nested guarded-`matches` `else` disabled so
            // unparenthesized nested forms cannot rely on precedence.
            (P.peek(guardIf.backtrack) *>
              (guardPrefix *> ternaryCondP).map(g =>
                Some(stripSyntacticGuardParens(g))
              )).orElse(P.pure(None))

          // x matches p [if guard]
          val matchesOp =
            ((maybeSpace.with1 *> P.string(
              "matches"
            ) *> spaces).backtrack *> (Pattern.matchParser ~ guard).region)
              .map {
                case (region, (pat, guard)) => { (nb: NonBinding) =>
                  Matches(nb, pat, guard)(using nb.region + region)
                }
              }
              .rep
              .map(fns => fns.toList.reduceLeft(_.andThen(_)))

          annotated.maybeAp(matchesOp)
        }

        // Applying is higher precedence than any operators
        // now parse an operator apply
        def postOperators(nb: P[NonBinding]): P[NonBinding] = {
          val ops =
            maybeSpace.with1.soft *> ((!bindOp).with1 *> Operators.infixOps1(
              nb
            ))
          nb.maybeAp(ops)
        }

        // here is if/ternary operator
        // we still recurse in subexpressions so parenthesized ternaries are allowed,
        // but reject bare composed ternaries to avoid ambiguous chaining.
        val ternary: P[NonBinding => NonBinding] = {
          val ifElsePart = (((spaces *> P.string(
            "if"
          ) *> spaces).backtrack *> ternaryCondP) ~ (spaces *> keySpace(
            "else"
          ) *> ternaryElseP))

          val checked = ifElsePart.map { case (cond, falseCase) =>
            def isBareTernary(nb: NonBinding): Boolean =
              nb match {
                case Ternary(_, _, _) => true
                case _                => false
              }

            if (isBareTernary(cond) || isBareTernary(falseCase))
              Left(())
            else
              Right { (trueCase: NonBinding) =>
                Ternary(trueCase, cond, falseCase)
              }
          }
          val repair: P[Unit => (NonBinding => NonBinding)] =
            P.failWith("composed ternary expressions require parentheses")

          // Using select is more efficient than flatMap
          P.select(checked)(repair)
        }

        val guardedMatchesElse: NonBinding => P0[NonBinding] = {
          case m @ Matches(_, _, Some(_)) if pm.allowGuardedMatchesElse =>
            ((spaces *> keySpace("else")).backtrack *> ternaryElseP).?.map {
              case Some(falseCase) =>
                val trueCase =
                  Var(PredefNames.True)(using m.region)
                Ternary(trueCase, m, falseCase)
              case None =>
                m
            }
          case other =>
            P.pure(other)
        }

        if (!pm.isComprehensionSource)
          for {
            nb <- postOperators(matched)
            nb1 <- guardedMatchesElse(nb)
            tern <- ternary.?
          } yield tern.fold(nb1)(_(nb1))
        else postOperators(matched)
    }

  private val declParserCache: String => P[Declaration] =
    Memoize.memoizeDagHashedConcurrent[String, P[Declaration]] {
      case (indent, rec) =>
        val recIndy: Indy[Declaration] = Indy(rec)
        val recNBIndy: Indy[NonBinding] =
          Indy(i => nonBindingParserCache((ParseMode.NB, i)))

        val finalBind: P[Declaration] = P.defer(
          P.oneOf(
            // these have keywords which need to be parsed before var (def, match, if)
            defP(recIndy)(indent) ::
              // these are not ambiguous with patterns
              commentP(recIndy)(indent) ::
              /*
               * challenge is that not all Declarations are Patterns, and not
               * all Patterns are Declarations. So, bindings, which are: pattern = declaration
               * is a bit hard. This also makes cuts a bit dangerous, since this ambiguity
               * between pattern and declaration means if we use cuts too aggressively, we
               * will fail.
               *
               * If we parse a declaration first, if we see = we need to convert
               * to pattern. If we parse a pattern, but it was actually a declaration, we need
               * to convert there. This code tries to parse as a declaration first, then converts
               * it to pattern if we see an =
               */
              patternBind(recNBIndy, recIndy)(indent) ::
              Nil
          )
        )

        // we have to parse non-binds last
        finalBind.orElse(nonBindingParserCache((ParseMode.NB, indent)))
    }

  val parser: Indy[Declaration] =
    Indy(i => declParserCache(i))
  val nonBindingParser: Indy[NonBinding] =
    Indy(i => nonBindingParserCache((ParseMode.NB, i)))
  val nonBindingParserNoTern: Indy[NonBinding] =
    Indy(i => nonBindingParserCache((ParseMode.ComprehensionSource, i)))
  val nonBindingParserNoAnn: Indy[NonBinding] =
    Indy(i => nonBindingParserCache((ParseMode.BranchArg, i)))
}
