package dev.bosatsu.matchless

import cats.Eval
import cats.data.NonEmptyList
import cats.syntax.all.*
import dev.bosatsu.{Identifier, Lit, PackageName}
import dev.bosatsu.edn.Edn
import dev.bosatsu.Identifier.Bindable

private[matchless] object MatchlessEncoder {
  import Edn.*

  // A call of a local with one of these names needs an explicit app head.
  val reserved: Set[String] = Set(
    "with-origins",
    "at",
    "name",
    "backtick",
    "operator",
    "synthetic",
    "global",
    "char",
    "i64",
    "f64-bits",
    "make-struct",
    "make-enum",
    "enum",
    "nat/prev",
    "str/slice",
    "app",
    "fn",
    "let",
    "let-mut",
    "if",
    "when",
    "when-not",
    "cond",
    "case",
    "tag",
    "get-struct",
    "get-enum",
    "do",
    "set!",
    "assert",
    "while"
  )

  val relations: Map[CompareRel, String] = Map(
    CompareRel.Eq -> "=",
    CompareRel.Ne -> "not=",
    CompareRel.Lt -> "<",
    CompareRel.Lte -> "<=",
    CompareRel.Gt -> ">",
    CompareRel.Gte -> ">="
  )

  def bare(s: String): Option[Bindable] =
    if (s == "nil" || s == "true" || s == "false" || s == "_" || s.isEmpty) None
    else if (
      s.forall(c =>
        c == '_' || (c >= 'a' && c <= 'z') ||
          (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')
      )
    )
      Identifier.bindableWithSynthetic.parseAll(s).toOption
    else if (s.forall(c => "+-*!?$%&=<>".contains(c)))
      Identifier.rawOperator.parseAll(s).toOption
    else None

  def form(name: String, args: Edn*): Edn = EList(ESymbol(name) :: args.toList)
  def number(i: Long): Edn = ESymbol(i.toString)
  def numbers(is: List[Int]): Edn = EVector(is.map(i => number(i)))

  // Preserve an explicit size only when the family cannot reproduce the
  // original node, e.g. a tag-only check of a nonempty variant.
  def enumForm(
      name: String,
      size: Int,
      family: List[Int],
      inferred: Option[Int]
  )(args: Edn*): Edn = {
    val layout = numbers(family)
    if (inferred.contains(size)) form(name, (args :+ layout)*)
    else form(name, (args :+ number(size) :+ layout)*)
  }

  def cell(m: LocalAnonMut): Edn = ESymbol("!" + m.ident)

  private def spelling(b: Bindable): (String, String) =
    b match {
      case Identifier.Name(n)       => ("name", n)
      case Identifier.Backticked(n) => ("backtick", n)
      case Identifier.Synthetic(n)  => ("synthetic", n)
      case Identifier.Operator(n)   => ("operator", n)
    }

  def bindable(b: Bindable): Edn = {
    // Identifier equality can identify a backticked name with a plain name.
    val original @ (tag, s) = spelling(b)
    if (bare(s).exists(parsed => spelling(parsed) == original)) ESymbol(s)
    else form(tag, EString(s))
  }

  def binder(b: Either[LocalAnon, Bindable]): Edn =
    b.fold(a => ESymbol("%" + a.ident), bindable)

  def literal(l: Lit): Edn = l match {
    case Lit.Int64(n)   => form("i64", number(n))
    case Lit.Integer(n) =>
      ESymbol(n.toString + (if (n.bitLength > 63) "N" else ""))
    case Lit.Str(s) => EString(s)
    case c: Lit.Chr =>
      val cp = c.toCodePoint
      if (cp > 0xffff) form("char", EString(c.asStr))
      else {
        val token = cp.toChar match {
          case ' '                                  => "space"
          case '\t'                                 => "tab"
          case '\n'                                 => "newline"
          case '\r'                                 => "return"
          case ch if ch.isLetterOrDigit && cp < 128 => c.asStr
          case _                                    => "u" + hex(cp.toLong, 4)
        }
        ESymbol("\\" + token)
      }
    case f: Lit.Float64 =>
      val text = Lit.Float64.toLiteralString(f)
      if (f.toDouble.isFinite && Lit.float64Parser.parseAll(text).contains(f))
        ESymbol(text)
      else form("f64-bits", EString(hex(f.toRawLongBits, 16)))
  }

  private def hex(bits: Long, width: Int): String = {
    val h = java.lang.Long.toHexString(bits)
    "0" * (width - h.length) + h
  }

  def global(pack: PackageName, b: Bindable): Edn =
    bindable(b) match {
      case ESymbol(s) => ESymbol(pack.asString.replace('/', '.') + "/" + s)
      case long       => form("global", EString(pack.asString), long)
    }

  def bindings(kind: String, items: List[Edn], body: Edn): Edn =
    body match {
      case EList(ESymbol(`kind`) :: EVector(more) :: tail) =>
        EList(ESymbol(kind) :: EVector(items ::: more) :: tail)
      case _ => form(kind, EVector(items), body)
    }

  def call(fn: Edn, args: List[Edn]): Edn = fn match {
    case ESymbol(s) if reserved(s) => EList(ESymbol("app") :: fn :: args)
    case _                         => EList(fn :: args)
  }
}

final private[matchless] class MatchlessEncoder[A](origin: A => Int) {
  import Edn.*
  import MatchlessEncoder.*

  // Keep origin numbering in field order. In particular, defer visits to
  // globals until the previous sibling has finished.
  def expr(e: Expr[A]): Eval[Edn] = Eval.defer {
    e match {
      case Global(a, pack, name) =>
        val g = global(pack, name)
        Eval.now(origin(a) match {
          case 0 => g
          case n => form("at", number(n), g)
        })
      case Local(b)        => Eval.now(bindable(b))
      case LocalAnon(id)   => Eval.now(ESymbol("%" + id))
      case m: LocalAnonMut => Eval.now(cell(m))
      case ClosureSlot(i)  => Eval.now(ESymbol("slot-" + i))
      case Literal(l)      => Eval.now(literal(l))
      case MakeStruct(0)   => Eval.now(ENil)
      case MakeStruct(n)   => Eval.now(form("make-struct", number(n)))
      case MakeEnum(v @ (0 | 1), 0, 0 :: 0 :: Nil) => Eval.now(EBool(v == 1))
      case MakeEnum(v, 0, fam) if fam.lift(v).contains(0) =>
        Eval.now(form("enum", number(v), numbers(fam)))
      case MakeEnum(v, n, fam) =>
        Eval.now(enumForm("make-enum", n, fam, fam.lift(v))(number(v)))
      case CursorZero             => Eval.now(ESymbol("str/zero"))
      case ZeroNat                => Eval.now(ESymbol("nat/zero"))
      case SuccNat                => Eval.now(ESymbol("nat/succ"))
      case StringSlice(s, i, end) =>
        (expr(s), expr(i), end.traverse(expr)).mapN((a, b, c) =>
          form("str/slice", a, b, c.getOrElse(ENil))
        )
      case PrevNat(of)                    => expr(of).map(form("nat/prev", _))
      case GetStructElement(c, idx, size) =>
        expr(c).map(form("get-struct", _, number(idx), number(size)))
      case GetEnumElement(c, tag, idx, size, fam) =>
        expr(c).map(
          enumForm("get-enum", size, fam, fam.lift(tag))(
            _,
            number(tag),
            number(idx)
          )
        )
      case App(MakeStruct(n), args) if n >= 2 && n == args.length =>
        args.toList.traverse(expr).map(EVector(_))
      case App(MakeEnum(v, n, fam), args)
          if n == args.length && fam.lift(v).contains(n) =>
        args.toList.traverse(expr).map { fields =>
          EList(ESymbol("enum") :: number(v) :: numbers(fam) :: fields)
        }
      case App(fn, args) => (expr(fn), args.toList.traverse(expr)).mapN(call)
      case Lambda(caps, rec, args, body) =>
        (caps.traverse(expr), expr(body)).mapN { (cs, result) =>
          val opts =
            if (cs.isEmpty) Nil
            else EMap(List(EKeyword("captures") -> EVector(cs))) :: Nil
          val params = EVector(args.toList.map(bindable))
          EList(
            ESymbol("fn") :: (rec.toList.map(
              bindable
            ) ::: params :: (opts :+ result))
          )
        }
      case Let(arg, v, in) =>
        (expr(v), expr(in)).mapN((x, b) =>
          bindings("let", List(binder(arg), x), b)
        )
      case LetMut(m, in) => expr(in).map(bindings("let-mut", List(cell(m)), _))
      case i @ If(_, _, _) =>
        val (branches, last) = i.flatten
        val pairs = branches.toList.traverse { case (b, yes) =>
          (bool(b), expr(yes)).tupled
        }
        (pairs, expr(last)).mapN { (ps, no) =>
          ps match {
            case (b, yes) :: Nil =>
              if (no.equals(ENil)) form("when", b, yes)
              else if (yes.equals(ENil)) form("when-not", b, no)
              else form("if", b, yes, no)
            case _ =>
              EList(
                ESymbol("cond") :: (ps.flatMap((b, y) =>
                  List(b, y)
                ) ::: EKeyword("else") :: no :: Nil)
              )
          }
        }
      case SwitchVariant(c, fam, cases, default) =>
        val arms = cases.toList.traverse { case (tag, body) =>
          expr(body).map(v => List(number(tag), v))
        }
        (expr(c), arms, default.traverse(expr)).mapN { (arg, pairs, d) =>
          EList(
            ESymbol("case") :: form(
              "tag",
              arg,
              numbers(fam)
            ) :: (pairs.flatten ::: d.toList)
          )
        }
      case Always(b, in) =>
        (bool(b), expr(in)).mapN { (pred, body) =>
          val step = b match {
            case SetMut(_, _) => pred
            case _            => form("assert", pred)
          }
          body match {
            case EList(ESymbol("do") :: more) =>
              EList(ESymbol("do") :: step :: more)
            case _ => form("do", step, body)
          }
        }
      case WhileExpr(cond, effect, result) =>
        (bool(cond), expr(effect)).mapN((b, eff) =>
          form("do", form("while", b, eff), cell(result))
        )
    }
  }

  private def compare(
      ns: String,
      l: CheapExpr[A],
      rel: CompareRel,
      r: CheapExpr[A]
  ): Eval[Edn] =
    (expr(l), expr(r)).mapN((x, y) => form(ns + "/" + relations(rel), x, y))

  private def output(dest: Option[LocalAnonMut]): Edn =
    dest.fold[Edn](ENil)(cell)

  def bool(b: BoolExpr[A]): Eval[Edn] = Eval.defer {
    b match {
      case TrueConst => Eval.now(EBool(true))
      case Compare(domain, c, rel, Literal(l))
          if BuiltinCompareDomain.ofLiteral(l) == domain =>
        expr(c).map(form(relations(rel), _, literal(l)))
      case Compare(domain, l, rel, r) => compare(domain.namespace, l, rel, r)
      case EqualsNat(c, nat)          =>
        expr(c).map(form(if (nat.isZero) "nat/zero?" else "nat/succ?", _))
      case CheckVariantSet(
            c,
            NonEmptyList(tag @ (0 | 1), Nil),
            None,
            0 :: 0 :: Nil
          ) =>
        expr(c).map { value =>
          // Only references may stand alone as a predicate. Some constants
          // (including str/zero) are also EDN symbols.
          (tag, c, value) match {
            case (
                  1,
                  (_: Capture) | LocalAnonMut(_) | Global(_, _, _),
                  ref: ESymbol
                ) =>
              ref
            case _ => form(if (tag == 1) "true?" else "false?", value)
          }
        }
      case CheckVariantSet(c, tags, size, fam) =>
        expr(c).map { value =>
          val layout = size.toList.map(s => number(s)) :+ numbers(fam)
          tags.tail match {
            case Nil =>
              form("variant?", (value :: number(tags.head) :: layout)*)
            case _ =>
              form("variant-set?", (value :: numbers(tags.toList) :: layout)*)
          }
        }
      case And(l, r) =>
        (bool(l), bool(r)).mapN { (x, y) =>
          y match {
            case EList(ESymbol("and") :: tail) =>
              EList(ESymbol("and") :: x :: tail)
            case _ => form("and", x, y)
          }
        }
      case StringFind(mode, s, i, limit, lit, start, end) =>
        val anchor = mode match {
          case StringFindMode.Prefix   => EKeyword("prefix")
          case StringFindMode.Suffix   => EKeyword("suffix")
          case StringFindMode.Anywhere => EKeyword("anywhere")
        }
        (expr(s), expr(i), limit.traverse(expr)).mapN((a, b, c) =>
          form(
            "str/find?",
            anchor,
            a,
            b,
            c.getOrElse(ENil),
            EString(lit),
            output(start),
            output(end)
          )
        )
      case StringNext(mode, s, i, ch, end) =>
        val step = mode match {
          case StringNextMode.Advance    => EKeyword("advance")
          case StringNextMode.RequireEnd => EKeyword("require-end")
        }
        (expr(s), expr(i)).mapN(
          form("str/next?", step, _, _, output(ch), output(end))
        )
      case SetMut(m, v)        => expr(v).map(form("set!", cell(m), _))
      case LetBool(arg, v, in) =>
        (expr(v), bool(in)).mapN((x, b) =>
          bindings("let", List(binder(arg), x), b)
        )
      case LetMutBool(m, in) =>
        bool(in).map(bindings("let-mut", List(cell(m)), _))
    }
  }
}
