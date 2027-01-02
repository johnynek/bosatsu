package dev.bosatsu.matchless

import cats.Eval
import cats.data.NonEmptyList
import cats.syntax.all.*
import dev.bosatsu.{Identifier, Lit, PackageName}
import dev.bosatsu.edn.Edn
import dev.bosatsu.rankn.DataRepr

private[matchless] object MatchlessDecoder {
  type Splice[A] = Expr[A] | BoolExpr[A]
  type BuildLambda[A] =
    (List[Expr[A]], Option[Name], NonEmptyList[Name], Expr[A]) => Expr[A]

  // Short-circuit validation inside the Eval trampoline. Only our own
  // validation failures become Left.
  final private case class Invalid(message: String)
      extends RuntimeException(message)
      with scala.util.control.NoStackTrace

  def run[A, T](origins: Vector[A], indexed: Boolean, edn: Edn)(
      read: (MatchlessDecoder[A], Edn) => Eval[T]
  ): Either[String, T] =
    run(origins, indexed, edn, Map.empty[String, Splice[A]], Lambda.withCaptures[A])(read)

  // Only the Scala interpolators supply splices. Ordinary EDN has no hole syntax.
  def run[A, T](
      origins: Vector[A],
      indexed: Boolean,
      edn: Edn,
      splices: Map[String, Splice[A]],
      buildLambda: BuildLambda[A]
  )(read: (MatchlessDecoder[A], Edn) => Eval[T]): Either[String, T] =
    try
      Right(
        read(new MatchlessDecoder(origins, indexed, splices, buildLambda, false, Nil), edn).value
      )
    catch { case Invalid(message) => Left(message) }

  private val relations = MatchlessEncoder.relations.map(_.swap)
  private val integer = "[+-]?(?:0|[1-9][0-9]*)".r
  private val decimal =
    "[+-]?(?:0|[1-9][0-9]*)(?:[.][0-9]+(?:[eE][+-]?[0-9]+)?|[eE][+-]?[0-9]+)".r
  private val hex = "[0-9a-fA-F]+".r
  private val charNames =
    Map("tab" -> 9, "space" -> 32, "return" -> 13, "newline" -> 10)
}

final private[matchless] class MatchlessDecoder[A] private (
    origins: Vector[A],
    indexed: Boolean,
    splices: Map[String, MatchlessDecoder.Splice[A]],
    buildLambda: MatchlessDecoder.BuildLambda[A],
    literalNames: Boolean,
    path: List[String]
) {
  import Edn.*
  import Expr.{FalseExpr, TrueExpr, UnitExpr, isTrueExpr}
  import MatchlessDecoder.*

  // Standalone fragments accept source spellings. A bundle must use literal
  // keys even in a nested binder, and every table entry must be known.
  def bundleExpr(e: Edn, known: A => Boolean): Eval[Expr[A]] = {
    if (!origins.forall(known)) fail("a known origin for every table entry", e)
    new MatchlessDecoder(origins, indexed, splices, buildLambda, true, path).expr(e)
  }

  private def at(label: String): MatchlessDecoder[A] =
    new MatchlessDecoder(origins, indexed, splices, buildLambda, literalNames, label :: path)

  private def fail(what: String, found: Edn): Nothing = {
    val where = ("root" :: path.reverse).mkString(".")
    val actual = Edn.toDoc(found).render(80).take(180)
    throw Invalid(s"$where: expected $what, found $actual")
  }

  private def nonEmpty[T](items: List[T], e: Edn): NonEmptyList[T] =
    NonEmptyList.fromList(items).getOrElse(fail("a nonempty list", e))

  private def int(e: Edn): Int = e match {
    case ESymbol(s) if integer.matches(s) =>
      s.toIntOption.getOrElse(fail("an Int", e))
    case _ => fail("an Int", e)
  }

  private def long(e: Edn): Long = e match {
    case ESymbol(s) if integer.matches(s) =>
      s.toLongOption.getOrElse(fail("a Long", e))
    case _ => fail("a Long", e)
  }

  private def ints(e: Edn): List[Int] = e match {
    case EVector(items) => items.map(int)
    case _              => fail("a vector of integers", e)
  }

  private def enumLayout(rest: List[Edn], form: Edn)(
      infer: List[Int] => Option[Int]
  ): (Int, List[Int]) = rest match {
    case f :: Nil =>
      val family = ints(f)
      val size =
        infer(family).getOrElse(fail("variant tags within the family", form))
      (size, family)
    // Also accept the original explicit size for raw trees where it differs.
    case n :: f :: Nil => (int(n), ints(f))
    case _ => fail("an enum family, optionally preceded by a size", form)
  }

  // Bare keys are already encoded. Normalize explicit source spellings
  // and raw operators from older standalone Matchless expressions.
  private[matchless] def nameKey(e: Edn): Name = e match {
    case ESymbol(s) if literalNames =>
      Name.parse(s).getOrElse(fail("a literal Matchless name", e))
    case _ if literalNames => fail("a literal Matchless name", e)
    case ESymbol(s) =>
      Name.parse(s).orElse {
        Option.when(s.nonEmpty && s.forall(c => "+-*!?$%&=<>".contains(c)))(s)
          .flatMap(Identifier.rawOperator.parseAll(_).toOption)
          .map(Name.fromBindable)
      }.getOrElse(fail("a Matchless name", e))
    case EList(ESymbol("name" | "backtick") :: EString(s) :: Nil) =>
      Name.fromBindable(Identifier.Backticked(s))
    case EList(ESymbol("operator") :: EString(s) :: Nil) =>
      Name.fromBindable(Identifier.Operator(s))
    case EList(ESymbol("synthetic") :: EString(s) :: Nil) =>
      Name.fromBindable(Identifier.Synthetic(s))
    case _ => fail("a Matchless name", e)
  }

  private def binder(e: Edn): Either[LocalAnon, Name] = e match {
    case ESymbol(s) if s.startsWith("%") && integer.matches(s.tail) =>
      Left(LocalAnon(long(ESymbol(s.tail))))
    case _ => Right(nameKey(e))
  }

  private def cell(e: Edn): LocalAnonMut = e match {
    case ESymbol(s) if s.startsWith("!") && s.length > 1 =>
      LocalAnonMut(long(ESymbol(s.tail)))
    case _ => fail("a mutable cell", e)
  }

  private def global(e: Edn, index: Int): Global[A] = {
    val from =
      origins.lift(index).getOrElse(fail(s"an origin for index $index", e))
    val (pack, name) = e match {
      case ESymbol(s) if s.contains('/') =>
        val pos = s.indexOf('/')
        (s.take(pos).replace('.', '/'), nameKey(ESymbol(s.drop(pos + 1))))
      case EList(ESymbol("global") :: EString(pkg) :: b :: Nil) if !literalNames =>
        (pkg, nameKey(b))
      case _ => fail("a global", e)
    }
    Global(
      from,
      PackageName.parse(pack).getOrElse(fail("a package path", e)),
      name
    )
  }

  private def chr(cp: Int, e: Edn): Lit =
    if (cp >= 0xd800 && cp <= 0xdfff) fail("a Unicode scalar", e)
    else Lit.Chr.fromCodePoint(cp)

  private def literal(e: Edn): Lit = e match {
    case EList(ESymbol("i64") :: n :: Nil)                  => Lit.Int64(long(n))
    case EString(s)                                        => Lit.Str(s)
    case ESymbol(s) if integer.matches(s.stripSuffix("N")) =>
      Lit.Integer(new java.math.BigInteger(s.stripSuffix("N")))
    case ESymbol(s) if decimal.matches(s) =>
      Lit.float64Parser
        .parseAll(s)
        .toOption
        .filter(_.toDouble.isFinite)
        .getOrElse(fail("a finite Float64", e))
    case ESymbol(s) if s.startsWith("\\") =>
      val token = s.tail
      val cp =
        if (token.length == 1 && token.head.isLetterOrDigit) token.head.toInt
        else if (
          token.length == 5 && token.head == 'u' && hex.matches(token.tail)
        )
          Integer.parseInt(token.tail, 16)
        else charNames.getOrElse(token, fail("an EDN character", e))
      chr(cp, e)
    case EList(ESymbol("char") :: EString(s) :: Nil)
        if s.codePointCount(0, s.length) == 1 =>
      chr(s.codePointAt(0), e)
    case EList(ESymbol("f64-bits") :: EString(s) :: Nil)
        if s.length == 16 && hex.matches(s) =>
      Lit.Float64.fromRawLongBits(java.lang.Long.parseUnsignedLong(s, 16))
    case _ => fail("a literal", e)
  }

  private def reference(e: Edn, s: String): CheapExpr[A] =
    if (s.contains('/')) global(e, 0)
    // Keep reading slot$N from earlier fixtures. A dollar followed by a
    // digit fails in Scala interpolated strings before the macro can run.
    else if (s.startsWith("slot-") || s.startsWith("slot$"))
      ClosureSlot(int(ESymbol(s.drop(5))))
    else if (s.startsWith("!") && integer.matches(s.tail)) cell(e)
    else binder(e).fold(identity, Local(_))

  private def cheap(e: Edn): Eval[CheapExpr[A]] =
    expr(e).map {
      case c: CheapExpr[A] => c
      case _               => fail("a cheap expression", e)
    }

  private def args(es: List[Edn]): Eval[List[Expr[A]]] =
    es.zipWithIndex.traverse { case (e, idx) => at(s"arg[$idx]").expr(e) }

  private def pairs(items: List[Edn], e: Edn): List[(Edn, Edn)] =
    if (items.isEmpty || items.length % 2 != 0) fail("nonempty pairs", e)
    else items.grouped(2).collect { case a :: b :: Nil => (a, b) }.toList

  // Only the continuation changes kind. Even a LetBool initializer is Expr.
  private def lets[T](bindings: Edn, body: Eval[T])(
      build: (Either[LocalAnon, Name], Expr[A], T) => T
  ): Eval[T] = bindings match {
    case EVector(items) =>
      val values = pairs(items, bindings).zipWithIndex.traverse {
        case ((b, v), i) =>
          val arg = binder(b)
          at(s"let[$i]").expr(v).map(arg -> _)
      }
      (values, body).mapN { (vs, end) =>
        vs.reverse.foldLeft(end) { case (rest, (b, v)) => build(b, v, rest) }
      }
    case _ => fail("a binding vector", bindings)
  }

  private def cells[T](bindings: Edn, body: Eval[T])(
      build: (LocalAnonMut, T) => T
  ): Eval[T] =
    bindings match {
      case EVector(items) if items.nonEmpty =>
        val ms = items.reverse.map(cell)
        body.map(end => ms.foldLeft(end)((rest, m) => build(m, rest)))
      case _ => fail("a nonempty vector of cells", bindings)
    }

  private def lambda(items: List[Edn], e: Edn): Eval[Expr[A]] = {
    val (rec, rest) = items match {
      case (v: EVector) :: tail => (None, v :: tail)
      case name :: tail         => (Some(nameKey(name)), tail)
      case Nil                  => fail("fn parameters and body", e)
    }
    rest match {
      case EVector(params) :: tail =>
        val names = nonEmpty(params.map(nameKey), e)
        val (caps, body) = tail match {
          case body :: Nil => (Nil, body)
          case EMap(
                (EKeyword("captures"), EVector(cs)) :: Nil
              ) :: body :: Nil =>
            (cs, body)
          case _ => fail("an optional {:captures [...]} and one body", e)
        }
        (at("fn.captures").args(caps), at("fn.body").expr(body))
          .mapN((cs, b) => buildLambda(cs, rec, names, b))
      case _ => fail("a parameter vector", e)
    }
  }

  private def cond(items: List[Edn], e: Edn): Eval[Expr[A]] =
    items.reverse match {
      case last :: EKeyword("else") :: rev =>
        val tests = pairs(rev.reverse, e).traverse { case (b, yes) =>
          (at("cond.test").bool(b), at("cond.then").expr(yes)).tupled
        }
        (tests, at("cond.else").expr(last)).mapN { (arms, end) =>
          arms.reverse.foldLeft(end) { case (rest, (b, yes)) =>
            If(b, yes, rest)
          }
        }
      case _ => fail("cond pairs followed by :else and an expression", e)
    }

  private def switch(
      c: Edn,
      fam: Edn,
      arms: List[Edn],
      e: Edn
  ): Eval[Expr[A]] = {
    val family = ints(fam)
    val familySize = family.length
    val (entries, default) =
      if (arms.length % 2 == 0) (arms, None) else (arms.init, arms.lastOption)
    val tags = pairs(entries, e).map((k, v) => (int(k), v))
    val keys = tags.map(_._1)
    if (
      keys.length < 2 || keys.distinct.length != keys.length ||
      keys.exists(k => k < 0 || k >= familySize)
    )
      fail("at least two distinct in-range case tags", e)
    val cases = tags.traverse { case (k, v) =>
      at(s"case[$k]").expr(v).map(k -> _)
    }
    (at("case.tag").cheap(c), cases, default.traverse(at("case.default").expr))
      .mapN((x, cs, d) => SwitchVariant(x, family, nonEmpty(cs, e), d))
  }

  private def effects(items: List[Edn], e: Edn): Eval[Expr[A]] = {
    val (steps, result) = items.reverse match {
      case m :: EList(ESymbol("while") :: b :: effect :: Nil) :: rest =>
        val loop = (at("while.test").bool(b), at("while.effect").expr(effect))
          .mapN((test, body) => WhileExpr(test, body, cell(m)))
        (rest, loop)
      case end :: rest if rest.nonEmpty => (rest, at("do.result").expr(end))
      case _                            => fail("a do step and result", e)
    }
    val checks = steps.traverse {
      case EList(ESymbol("assert") :: b :: Nil) => at("assert").bool(b)
      case step @ EList(ESymbol("set!") :: _)   => at("do").bool(step)
      case other                                => fail("set! or assert", other)
    }
    (checks, result).mapN((bs, end) =>
      bs.foldLeft(end)((rest, b) => Always(b, rest))
    )
  }

  private def call(f: Edn, xs: List[Edn], e: Edn): Eval[Expr[A]] =
    (at("callee").expr(f), args(xs)).mapN((fn, vs) => App(fn, nonEmpty(vs, e)))

  private def cursor(e: Edn): Eval[CheapExpr[A]] =
    cheap(e).map { value =>
      if (StringCursor.isOperand(value)) value
      else fail("str/zero or a cursor reference", e)
    }

  private def limit(e: Edn): Eval[Option[CheapExpr[A]]] = e match {
    case _: ENil.type => Eval.now(None)
    case _ => at("str.limit").cursor(e).map(Some(_))
  }

  private def output(e: Edn): Option[LocalAnonMut] = e match {
    case _: ENil.type => None
    case _ => Some(cell(e))
  }

  private def outputs(e: Edn, x: Edn, y: Edn): (Option[LocalAnonMut], Option[LocalAnonMut]) = {
    val a = output(x)
    val b = output(y)
    if (a.isDefined && a == b) fail("distinct string output cells", e)
    (a, b)
  }

  def expr(e: Edn): Eval[Expr[A]] = Eval.defer {
    e match {
      case ESymbol(s) if splices.contains(s) =>
        splices(s) match {
          case x: Expr[A]     => Eval.now(x)
          case _: BoolExpr[A] => fail("an Expr splice", e)
        }
      case _: ENil.type        => Eval.now(UnitExpr)
      case EBool(v)            => Eval.now(if (v) TrueExpr else FalseExpr)
      case ESymbol("str/zero") => Eval.now(CursorZero)
      case ESymbol("nat/zero") => Eval.now(ZeroNat)
      case ESymbol("nat/succ") => Eval.now(SuccNat)
      case ESymbol(s)
          if s.startsWith("\\") || s.headOption.exists(_.isDigit) ||
            ((s.startsWith("+") || s
              .startsWith("-")) && s.lift(1).exists(_.isDigit)) =>
        Eval.now(Literal(literal(e)))
      case ESymbol(s) => Eval.now(reference(e, s))
      case _: EString | EList(ESymbol("char" | "f64-bits" | "i64") :: _) =>
        Eval.now(Literal(literal(e)))
      case EList(
            ESymbol("name" | "operator" | "synthetic" | "backtick") :: _
          ) =>
        Eval.now(Local(nameKey(e)))
      case EList(ESymbol("global") :: _) => Eval.now(global(e, 0))
      case EList(ESymbol("at") :: idx :: g :: Nil) if indexed =>
        Eval.now(global(g, int(idx)))
      case EList(ESymbol("str/slice") :: s :: i :: end :: Nil) =>
        (at("str/slice.str").cheap(s), at("str/slice.start").cursor(i), limit(end))
          .mapN(StringSlice(_, _, _))
      case EList(ESymbol("nat/prev") :: x :: Nil) =>
        at("nat/prev").expr(x).map(PrevNat(_))
      case EList(ESymbol("make-struct") :: n :: Nil) =>
        val arity = int(n)
        if (arity == 1) fail("a non-unary struct", e)
        Eval.now(MakeStruct(arity))
      case EVector(xs @ (_ :: _ :: _)) =>
        args(xs).map(vs => App(MakeStruct(vs.length), nonEmpty(vs, e)))
      case EList(ESymbol("make-enum") :: t :: rest) =>
        val tag = int(t)
        val (arity, fam) = enumLayout(rest, e)(_.lift(tag))
        Eval.now(MakeEnum(tag, arity, fam))
      case EList(ESymbol("enum") :: t :: f :: xs) =>
        val fam = ints(f)
        val tag = int(t)
        if (!fam.lift(tag).contains(xs.length))
          fail("fields matching the variant arity", e)
        val ctor = MakeEnum(tag, xs.length, fam)
        if (xs.isEmpty) Eval.now(ctor)
        else args(xs).map(vs => App(ctor, nonEmpty(vs, e)))
      case EList(ESymbol("get-struct") :: c :: i :: n :: Nil) =>
        val size = int(n)
        if (size == 1) fail("a non-unary struct", e)
        at("get-struct").cheap(c).map(GetStructElement(_, int(i), size))
      case EList(ESymbol("get-enum") :: c :: t :: i :: rest) =>
        val tag = int(t)
        val (size, fam) = enumLayout(rest, e)(_.lift(tag))
        at("get-enum").cheap(c).map(GetEnumElement(_, tag, int(i), size, fam))
      case EList(ESymbol("fn") :: items)              => lambda(items, e)
      case EList(ESymbol("let") :: bs :: body :: Nil) =>
        lets(bs, at("let.body").expr(body))((b, v, x) => Let(b, v, x))
      case EList(ESymbol("let-mut") :: ms :: body :: Nil) =>
        cells(ms, at("let-mut.body").expr(body))(LetMut(_, _))
      case EList(ESymbol("if") :: b :: y :: n :: Nil) =>
        (
          at("if.condition").bool(b),
          at("if.then").expr(y),
          at("if.else").expr(n)
        ).mapN(If(_, _, _))
      case EList(ESymbol("when") :: b :: y :: Nil) =>
        (at("when.condition").bool(b), at("when.body").expr(y))
          .mapN(If(_, _, UnitExpr))
      case EList(ESymbol("when-not") :: b :: n :: Nil) =>
        (at("when-not.condition").bool(b), at("when-not.body").expr(n))
          .mapN(If(_, UnitExpr, _))
      case EList(ESymbol("cond") :: arms) => cond(arms, e)
      case EList(
            ESymbol("case") :: EList(ESymbol("tag") :: c :: f :: Nil) :: arms
          ) =>
        switch(c, f, arms, e)
      case EList(ESymbol("do") :: items)     => effects(items, e)
      case EList(ESymbol("app") :: fn :: xs) => call(fn, xs, e)
      case EList(ESymbol(s) :: _) if MatchlessEncoder.reserved(s) =>
        fail(s"a valid $s form", e)
      case EList(fn :: xs) => call(fn, xs, e)
      case _               => fail("an expression", e)
    }
  }

  private def variantTest(
      c: Edn,
      tags: NonEmptyList[Int],
      rest: List[Edn],
      form: Edn
  ): Eval[BoolExpr[A]] =
    at("variant?").cheap(c).map { arg =>
      rest match {
        case f :: Nil =>
          val family = ints(f)
          val count = family.length
          if (!tags.forall(t => t >= 0 && t < count))
            fail("variant tags within the family", form)
          CheckVariantSet(arg, tags, None, family)
        case n :: f :: Nil =>
          CheckVariantSet.withSize(arg, tags, int(n), ints(f))
        case _ => fail("an enum family, optionally preceded by a size", form)
      }
    }

  def bool(e: Edn): Eval[BoolExpr[A]] = Eval.defer {
    e match {
      case ESymbol(s) if splices.contains(s) =>
        splices(s) match {
          case b: BoolExpr[A] => Eval.now(b)
          case _: Expr[A]     => fail("a BoolExpr splice", e)
        }
      case ESymbol("str/zero") => fail("a predicate", e)
      case EBool(true) => Eval.now(TrueConst)
      case ESymbol(s)  => Eval.now(isTrueExpr(reference(e, s)))
      case EList(ESymbol("let") :: bs :: body :: Nil) =>
        lets(bs, at("let.body").bool(body))(LetBool(_, _, _))
      case EList(ESymbol("let-mut") :: ms :: body :: Nil) =>
        cells(ms, at("let-mut.body").bool(body))(LetMutBool(_, _))
      case EList(ESymbol("and") :: (xs @ (_ :: _ :: _))) =>
        xs.reverse
          .traverse(at("and").bool)
          .map(_.reduceLeft((r, l) => And(l, r)))
      case EList(ESymbol("true?") :: c :: Nil) =>
        at("true?").cheap(c).map(isTrueExpr(_))
      case EList(ESymbol("false?") :: c :: Nil) =>
        at("false?").cheap(c).map(CheckVariantSet.one(_, 0, List(0, 0)))
      case EList(ESymbol("variant?") :: c :: t :: rest) =>
        val tag = int(t)
        variantTest(c, NonEmptyList.one(tag), rest, e)
      case EList(ESymbol("variant-set?") :: c :: ts :: rest) =>
        variantTest(c, nonEmpty(ints(ts), ts), rest, e)
      case EList(ESymbol("nat/zero?") :: c :: Nil) =>
        at("nat/zero?").cheap(c).map(EqualsNat(_, DataRepr.ZeroNat))
      case EList(ESymbol("nat/succ?") :: c :: Nil) =>
        at("nat/succ?").cheap(c).map(EqualsNat(_, DataRepr.SuccNat))
      case EList(ESymbol("str/find?") :: anchor :: s :: i :: stop :: EString(lit) :: a :: b :: Nil) =>
        val mode = anchor match {
          case EKeyword("prefix")   => StringFindMode.Prefix
          case EKeyword("suffix")   => StringFindMode.Suffix
          case EKeyword("anywhere") => StringFindMode.Anywhere
          case _ => fail(":prefix, :suffix or :anywhere", anchor)
        }
        val (start, end) = outputs(e, a, b)
        (at("str/find?.str").cheap(s), at("str/find?.start").cursor(i), limit(stop))
          .mapN(StringFind(mode, _, _, _, lit, start, end))
      case EList(ESymbol("str/next?") :: step :: s :: i :: a :: b :: Nil) =>
        val mode = step match {
          case EKeyword("advance")     => StringNextMode.Advance
          case EKeyword("require-end") => StringNextMode.RequireEnd
          case _ => fail(":advance or :require-end", step)
        }
        val (ch, end) = outputs(e, a, b)
        (at("str/next?.str").cheap(s), at("str/next?.start").cursor(i))
          .mapN(StringNext(mode, _, _, ch, end))
      case EList(ESymbol("set!") :: m :: x :: Nil) =>
        at("set!.value").expr(x).map(SetMut(cell(m), _))
      case EList(ESymbol(op) :: x :: y :: Nil) if relations.contains(op) =>
        at(s"$op.left")
          .cheap(x)
          .map(Compare.literal(_, relations(op), at(s"$op.right").literal(y)))
      case EList(ESymbol(op) :: x :: y :: Nil) if op.contains('/') =>
        val pos = op.indexOf('/')
        val rel = relations.getOrElse(
          op.drop(pos + 1),
          fail("a comparison relation", e)
        )
        (at(s"$op.left").cheap(x), at(s"$op.right").cheap(y)).mapN { (l, r) =>
          val domain = BuiltinCompareDomain.byNamespace.getOrElse(
            op.take(pos),
            fail("int, i64, f64, str or char comparison", e)
          )
          Compare(domain, l, rel, r)
        }
      case _ => fail("a predicate", e)
    }
  }
}
