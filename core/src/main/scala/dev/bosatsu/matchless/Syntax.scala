package dev.bosatsu.matchless

import cats.data.NonEmptyList
import dev.bosatsu.edn.{Edn, EdnCodec}
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.rankn.DataRepr
import dev.bosatsu.{Identifier, Lit, PackageName, library}
import scala.collection.mutable
import scala.quoted.{Expr as Q, Quotes, Type, Varargs}
import scala.util.Try

/** Build Matchless trees from constant EDN strings in Scala 3.
  *
  * Import `dev.bosatsu.matchless.Syntax.*` to use `ml"(f x)"` for expressions
  * and `mlBool"(= x 0)"` for predicates. Parsing happens at compile time. For
  * runtime strings use [[tryMl]] or [[tryMlBool]].
  */
object Syntax {

  /** The origin of a global in library `show --ir matchless` output. */
  type LibraryScope = (library.Name, library.Version)

  private def attempt[T](parsed: => Either[String, T]): Try[T] =
    Try {
      parsed.fold(
        message => throw new IllegalArgumentException(message),
        identity
      )
    }

  /** Parse an expression at runtime, preserving the EDN reader's error. */
  def tryMl(str: String): Try[Expr[Unit]] =
    attempt(MatchlessEdn.parseExpr[Unit](str))

  /** Parse a predicate at runtime, preserving the EDN reader's error. */
  def tryMlBool(str: String): Try[BoolExpr[Unit]] =
    attempt(MatchlessEdn.parseBool[Unit](str))

  /** Build an expression with `from` as the origin of every global. Scala
    * evaluates `from` once, even when the expression contains no globals.
    */
  inline def matchless[A](from: A)(inline str: String): Expr[A] =
    ${ exprImpl[A]('from, 'str) }

  /** Build a predicate with the same origin semantics as [[matchless]]. */
  inline def matchlessBool[A](from: A)(inline str: String): BoolExpr[A] =
    ${ boolImpl[A]('from, 'str) }

  /** Build an expression with `()` as the origin of every global. */
  inline def ml(inline str: String): Expr[Unit] =
    ${ exprImpl[Unit]('{ () }, 'str) }

  /** Build a predicate with `()` as the origin of every global. */
  inline def mlBool(inline str: String): BoolExpr[Unit] =
    ${ boolImpl[Unit]('{ () }, 'str) }

  extension (inline sc: StringContext)
    /** Insert whole nodes into an expression, retaining the CheapExpr type when
      * the result can itself be used as a comparison operand.
      */
    transparent inline def ml(
        inline args: (Expr[Unit] | BoolExpr[Unit])*
    ): Expr[Unit] =
      ${ interpolateExpr('sc, 'args) }

    /** Insert whole expression and predicate nodes into a predicate. */
    inline def mlBool(
        inline args: (Expr[Unit] | BoolExpr[Unit])*
    ): BoolExpr[Unit] =
      ${ interpolateBool('sc, 'args) }

  /** Build an expression preserving each global's library and version from the
    * `with-origins` table.
    */
  inline def mlLibrary(inline str: String): Expr[LibraryScope] =
    ${ libraryExprImpl('str) }

  /** Build a predicate preserving the library origins as in [[mlLibrary]]. */
  inline def mlLibraryBool(inline str: String): BoolExpr[LibraryScope] =
    ${ libraryBoolImpl('str) }

  private def checked[T](
      str: Q[String],
      codec: EdnCodec[T],
      runtime: String,
      libraryReader: Option[String] = None
  )(using quotes: Quotes): T = {
    import quotes.reflect.report
    val text = str.value.getOrElse {
      report.errorAndAbort(
        s"Expected a constant Matchless string. Use $runtime for runtime input.",
        str
      )
    }
    val data = Edn
      .parseAll(text)
      .fold(err => report.errorAndAbort(err.toString, str), identity)
    codec
      .decode(data)
      .fold(
        { reason =>
          val hint = (data, libraryReader) match {
            case (Edn.EList(Edn.ESymbol("with-origins") :: _), Some(reader)) =>
              s". Use $reader for a library origin table."
            case _ => ""
          }
          report.errorAndAbort(reason + hint, str)
        },
        identity
      )
  }

  private def exprImpl[A: Type](from: Q[A], str: Q[String])(using
      Quotes
  ): Q[Expr[A]] = {
    val tree =
      checked(
        str,
        MatchlessEdn.exprCodec[Unit],
        "tryMl or MatchlessEdn.parseExpr",
        Some("mlLibrary")
      )
    new Lift[Unit, A](_ => from, _ => None, identity).expression(tree)
  }

  private def boolImpl[A: Type](from: Q[A], str: Q[String])(using
      Quotes
  ): Q[BoolExpr[A]] = {
    val tree = checked(
      str,
      MatchlessEdn.boolCodec[Unit],
      "tryMlBool or MatchlessEdn.parseBool",
      Some("mlLibraryBool")
    )
    new Lift[Unit, A](_ => from, _ => None, identity).predicate(tree)
  }

  private def libraryExprImpl(
      str: Q[String]
  )(using Quotes): Q[Expr[LibraryScope]] =
    new Lift[LibraryScope, LibraryScope](scope, _ => None, identity).expression(
      checked(
        str,
        MatchlessEdn.exprCodec[LibraryScope],
        "MatchlessEdn.parseExpr"
      )
    )

  private def libraryBoolImpl(
      str: Q[String]
  )(using Quotes): Q[BoolExpr[LibraryScope]] =
    new Lift[LibraryScope, LibraryScope](scope, _ => None, identity).predicate(
      checked(
        str,
        MatchlessEdn.boolCodec[LibraryScope],
        "MatchlessEdn.parseBool"
      )
    )

  private type Node = Expr[Unit] | BoolExpr[Unit]

  private def interpolateExpr(sc: Q[StringContext], args: Q[Seq[Node]])(using
      Quotes
  ): Q[Expr[Unit]] = {
    val result =
      interpolate(sc, args)((d, e) => d.expr(e))((l, x) => l.expression(x))
    // Expose only the distinction the grammar needs, not concrete node types.
    if (result.isExprOf[CheapExpr[Unit]])
      '{ ${ result.asExprOf[CheapExpr[Unit]] }: CheapExpr[Unit] }
    else '{ $result: Expr[Unit] }
  }

  private def interpolateBool(sc: Q[StringContext], args: Q[Seq[Node]])(using
      Quotes
  ): Q[BoolExpr[Unit]] =
    interpolate(sc, args)((d, e) => d.bool(e))((l, x) => l.predicate(x))

  // An explicitly spelled global cannot forge a splice. Keep computed
  // captures in the template until all splices are available, so a snapshot
  // cannot shadow a spliced local or run ahead of an earlier operand.
  private enum Slot {
    case Ordinary
    case Hole(index: Int)
  }

  private def placeholder(slot: Slot): Global[Slot] =
    Global(slot, PackageName.PredefName, Identifier.Name("splice"))

  private def interpolate[B, T: Type](sc: Q[StringContext], args: Q[Seq[Node]])(
      read: (MatchlessDecoder[Slot], Edn) => cats.Eval[B]
  )(build: (Lift[Slot, Unit], B) => Q[T])(using quotes: Quotes): Q[T] = {
    import quotes.reflect.{Symbol, ValDef, asTerm, report}
    val parts = sc match {
      case '{ StringContext(${ Varargs(ps) }*) } => ps.map(_.valueOrAbort)
      case _ => report.errorAndAbort("Expected a literal StringContext", sc)
    }
    val values = args match {
      case Varargs(xs) if parts.length == xs.length + 1 => xs.toList
      case _                                            =>
        report.errorAndAbort("Expected individual Matchless splices", args)
    }

    // A marker must be a complete EDN symbol. Use raw parts so EDN owns
    // backslash escapes, and choose a prefix absent from every literal part.
    var prefix = "#ml"
    while (parts.exists(_.contains(prefix))) prefix += "#"
    val keys = values.indices.map(i => s"$prefix$i#")
    val text = parts.head + keys.iterator.zip(parts.tail).map(_ + _).mkString
    val edn = Edn
      .parseAll(text)
      .fold(err => report.errorAndAbort(err.toString, sc), identity)

    // Carry indices through the ordinary decoder using globals for expression
    // holes and a truth test on a global for predicate holes. Lift replaces
    // each with the argument itself and checks any CheapExpr requirement.
    val holes = keys.iterator
      .zip(values)
      .zipWithIndex
      .map { case ((key, arg), i) =>
        val ref = placeholder(Slot.Hole(i))
        val node: MatchlessDecoder.Splice[Slot] =
          if (arg.isExprOf[BoolExpr[Unit]]) Expr.isTrueExpr(ref)
          else if (arg.isExprOf[Expr[Unit]]) ref
          else report.errorAndAbort("Expected an Expr or BoolExpr splice", arg)
        key -> node
      }
      .toMap
    // Keep locals directly. Use slot indices for the operands that must
    // wait until after splicing. A user-written slot goes in the table
    // too, so it cannot be confused with a template index.
    val operands = mutable.ArrayBuffer.empty[Expr[Slot]]
    val templateLambda: MatchlessDecoder.BuildLambda[Slot] =
      (values, rec, params, body) => {
        val captures = values.map {
          case c @ (Local(_) | LocalAnon(_)) => c
          case value                         =>
            val idx = operands.length
            operands += value
            ClosureSlot(idx)
        }
        Lambda(captures, rec, params, body)
      }
    val tree = MatchlessDecoder
      .run(Vector(Slot.Ordinary), false, edn, holes, templateLambda)(read)
      .fold(
        message => {
          val readable = keys.zipWithIndex.foldLeft(message) {
            case (msg, (key, i)) => msg.replace(key, s"argument ${i + 1}")
          }
          report.errorAndAbort(readable, sc)
        },
        identity
      )

    // The decoder visits some forms in reverse and the lifter can defer
    // deep subtrees. Bind the arguments first, once, left to right.
    ValDef
      .let(Symbol.spliceOwner, values.map(_.asTerm)) { refs =>
        val nodes = refs.map(_.asExprOf[Node]).toVector
        val used = mutable.BitSet.empty
        val lift = new Lift[Slot, Unit](
          _ => '{ () },
          {
            case Slot.Hole(i) =>
              used += i
              Some(nodes(i))
            case _ => None
          },
          {
            case ClosureSlot(i) => operands(i)
            case other          => other
          }
        )
        val result = build(lift, tree)
        values.zipWithIndex.foreach { case (arg, i) =>
          if (!used(i))
            report.errorAndAbort(
              "A splice must occupy a whole Matchless node",
              arg
            )
        }
        result.asTerm
      }
      .asExprOf[T]
  }

  private def option[A: Type](value: Option[Q[A]])(using Quotes): Q[Option[A]] =
    value match {
      case None    => '{ None }
      case Some(a) => '{ Some($a) }
    }

  private def nel[A: Type](values: NonEmptyList[Q[A]])(using
      Quotes
  ): Q[NonEmptyList[A]] =
    '{ NonEmptyList(${ values.head }, ${ Q.ofList(values.tail) }) }

  private def scope(s: LibraryScope)(using Quotes): Q[LibraryScope] = {
    import library.{Name, Version}
    val (name, version) = s
    val pre = option(
      version.preRelease.map(p => '{ Version.PreRelease(${ Q(p.asString) }) })
    )
    val build = option(
      version.build.map(b => '{ Version.Build(${ Q(b.asString) }) })
    )
    '{
      (
        Name(${ Q(name.name) }),
        Version(
          ${ Q(version.major) },
          ${ Q(version.minor) },
          ${ Q(version.patch) },
          $pre,
          $build
        )
      )
    }
  }

  private def name(b: Bindable)(using Quotes): Q[Bindable] = b match {
    case Identifier.Name(s)       => '{ Identifier.Name(${ Q(s) }) }
    case Identifier.Operator(s)   => '{ Identifier.Operator(${ Q(s) }) }
    case Identifier.Backticked(s) => '{ Identifier.Backticked(${ Q(s) }) }
    case Identifier.Synthetic(s)  => '{ Identifier.Synthetic(${ Q(s) }) }
  }

  private def binder(
      b: Either[LocalAnon, Bindable]
  )(using Quotes): Q[Either[LocalAnon, Bindable]] =
    b match {
      case Left(LocalAnon(id)) => '{ Left(LocalAnon(${ Q(id) })) }
      case Right(b)            => '{ Right(${ name(b) }) }
    }

  private def literal(l: Lit)(using Quotes): Q[Lit] = l match {
    case Lit.Int64(n)                        => '{ Lit.Int64(${ Q(n) }) }
    case Lit.Integer(n) if n.bitLength <= 63 =>
      '{ Lit.Integer(${ Q(n.longValue) }) }
    case Lit.Integer(n) => '{ Lit.Integer(${ Q(BigInt(n)) }.bigInteger) }
    case Lit.Str(s)     => '{ Lit.Str(${ Q(s) }) }
    case c: Lit.Chr     => '{ Lit.Chr.fromCodePoint(${ Q(c.toCodePoint) }) }
    case f: Lit.Float64 =>
      '{ Lit.Float64.fromRawLongBits(${ Q(f.toRawLongBits) }) }
  }

  private def domain(
      d: BuiltinCompareDomain
  )(using Quotes): Q[BuiltinCompareDomain] =
    d match {
      case BuiltinCompareDomain.IntDomain => '{ BuiltinCompareDomain.IntDomain }
      case BuiltinCompareDomain.Int64Domain =>
        '{ BuiltinCompareDomain.Int64Domain }
      case BuiltinCompareDomain.Float64Domain =>
        '{ BuiltinCompareDomain.Float64Domain }
      case BuiltinCompareDomain.StringDomain =>
        '{ BuiltinCompareDomain.StringDomain }
      case BuiltinCompareDomain.CharDomain =>
        '{ BuiltinCompareDomain.CharDomain }
    }

  private def rel(r: CompareRel)(using Quotes): Q[CompareRel] = r match {
    case CompareRel.Eq  => '{ CompareRel.Eq }
    case CompareRel.Ne  => '{ CompareRel.Ne }
    case CompareRel.Lt  => '{ CompareRel.Lt }
    case CompareRel.Lte => '{ CompareRel.Lte }
    case CompareRel.Gt  => '{ CompareRel.Gt }
    case CompareRel.Gte => '{ CompareRel.Gte }
  }

  // In is the decoder's origin type. A is the type at the call site.
  final private class Lift[In, A: Type](
      origin: In => Q[A],
      splice: In => Option[Q[Expr[A] | BoolExpr[A]]],
      expandCapture: Capture => Expr[In]
  )(using quotes: Quotes) {
    import quotes.reflect.{Block, Flags, Ref, Symbol, TypeRepr, ValDef, asTerm}

    // A flat EDN let or and can expand to hundreds of nested constructors.
    // Bound both the quotation stack and the depth of the generated Scala.
    // Each deferred subtree is a fresh local. A job can only refer to locals
    // scheduled by that job, so reversing discovery order puts children first.
    private val jobs = scala.collection.mutable.Queue.empty[() => ValDef]
    private var depth = 0

    private def bounded[T: Type](build: => Q[T]): Q[T] =
      if (depth < 16) {
        depth += 1
        val result = build
        depth -= 1
        result
      } else {
        val sym = Symbol.newVal(
          Symbol.spliceOwner,
          "matchlessPart",
          TypeRepr.of[T],
          Flags.EmptyFlags,
          Symbol.noSymbol
        )
        jobs.enqueue(() => ValDef(sym, Some(build.asTerm.changeOwner(sym))))
        Ref(sym).asExprOf[T]
      }

    private def complete[T: Type](root: Q[T]): Q[T] =
      if (jobs.isEmpty) root
      else {
        var bindings = List.empty[ValDef]
        while (jobs.nonEmpty) bindings = jobs.dequeue()() :: bindings
        Block(bindings, root.asTerm).asExprOf[T]
      }

    def expression(e: Expr[In]): Q[Expr[A]] = complete(expr(e))
    def predicate(b: BoolExpr[In]): Q[BoolExpr[A]] = complete(bool(b))

    private def cell(m: LocalAnonMut): Q[LocalAnonMut] =
      '{ LocalAnonMut(${ Q(m.ident) }) }

    private object Spliced {
      def unapply(from: In): Option[Q[Expr[A] | BoolExpr[A]]] = splice(from)
    }

    private def cheap(c: CheapExpr[In]): Q[CheapExpr[A]] = bounded(cheapNode(c))

    private def cheapNode(c: CheapExpr[In]): Q[CheapExpr[A]] = c match {
      case Global(Spliced(arg), _, _) =>
        if (arg.isExprOf[CheapExpr[A]]) arg.asExprOf[CheapExpr[A]]
        else
          quotes.reflect.report
            .errorAndAbort("Expected a CheapExpr splice", arg)
      case Global(from, pack, b) =>
        val parts = nel(pack.parts.map(s => Q(s)))
        '{ Global(${ origin(from) }, PackageName($parts), ${ name(b) }) }
      case Local(b)                     => '{ Local(${ name(b) }) }
      case LocalAnon(id)                => '{ LocalAnon(${ Q(id) }) }
      case m: LocalAnonMut              => cell(m)
      case ClosureSlot(i)               => '{ ClosureSlot(${ Q(i) }) }
      case Literal(l)                   => '{ Literal(${ literal(l) }) }
      case CursorZero                   => '{ CursorZero }
      case GetStructElement(x, i, size) =>
        '{ GetStructElement(${ cheap(x) }, ${ Q(i) }, ${ Q(size) }) }
      case GetEnumElement(x, tag, i, size, fam) =>
        '{
          GetEnumElement(
            ${ cheap(x) },
            ${ Q(tag) },
            ${ Q(i) },
            ${ Q(size) },
            ${ Q(fam) }
          )
        }
    }

    private def expr(e: Expr[In]): Q[Expr[A]] = bounded(exprNode(e))

    private def exprNode(e: Expr[In]): Q[Expr[A]] = e match {
      case Global(Spliced(arg), _, _) => arg.asExprOf[Expr[A]]
      case c: CheapExpr[In]           => cheap(c)
      case MakeStruct(n)              => '{ MakeStruct(${ Q(n) }) }
      case MakeEnum(tag, n, fam)      =>
        '{ MakeEnum(${ Q(tag) }, ${ Q(n) }, ${ Q(fam) }) }
      case ZeroNat                => '{ ZeroNat }
      case SuccNat                => '{ SuccNat }
      case StringSlice(s, i, end) =>
        '{
          StringSlice(${ cheap(s) }, ${ cheap(i) }, ${ option(end.map(cheap)) })
        }
      case PrevNat(x)   => '{ PrevNat(${ expr(x) }) }
      case App(f, args) => '{ App(${ expr(f) }, ${ nel(args.map(expr)) }) }
      case Lambda(captures, rec, params, body) =>
        val cs = Q.ofList(captures.map(c => expr(expandCapture(c))))
        '{
          Lambda.withCaptures(
            $cs,
            ${ option(rec.map(name)) },
            ${ nel(params.map(name)) },
            ${ expr(body) }
          )
        }
      case Let(b, value, body) =>
        '{ Let(${ binder(b) }, ${ expr(value) }, ${ expr(body) }) }
      case LetMut(m, body) => '{ LetMut(${ cell(m) }, ${ expr(body) }) }
      case If(b, y, n)     => '{ If(${ bool(b) }, ${ expr(y) }, ${ expr(n) }) }
      case SwitchVariant(x, fam, cases, default) =>
        val arms = nel(cases.map { case (tag, body) =>
          '{ (${ Q(tag) }, ${ expr(body) }) }
        })
        '{
          SwitchVariant(
            ${ cheap(x) },
            ${ Q(fam) },
            $arms,
            ${ option(default.map(expr)) }
          )
        }
      case Always(b, body) => '{ Always(${ bool(b) }, ${ expr(body) }) }
      case WhileExpr(b, effect, result) =>
        '{ WhileExpr(${ bool(b) }, ${ expr(effect) }, ${ cell(result) }) }
    }

    private def bool(b: BoolExpr[In]): Q[BoolExpr[A]] = bounded(boolNode(b))

    private def boolNode(b: BoolExpr[In]): Q[BoolExpr[A]] = b match {
      // A real (true? $x) also has this shape. Only a predicate splice
      // replaces the entire check, while an expression replaces its operand.
      case CheckVariantSet(
            Global(Spliced(arg), _, _),
            NonEmptyList(1, Nil),
            None,
            List(0, 0)
          ) if arg.isExprOf[BoolExpr[A]] =>
        arg.asExprOf[BoolExpr[A]]
      case TrueConst           => '{ TrueConst }
      case Compare(d, x, r, y) =>
        '{ Compare(${ domain(d) }, ${ cheap(x) }, ${ rel(r) }, ${ cheap(y) }) }
      case EqualsNat(x, nat) =>
        val n = nat match {
          case DataRepr.ZeroNat => '{ DataRepr.ZeroNat }
          case DataRepr.SuccNat => '{ DataRepr.SuccNat }
        }
        '{ EqualsNat(${ cheap(x) }, $n) }
      case CheckVariantSet(x, tags, size, fam) =>
        '{
          CheckVariantSet(
            ${ cheap(x) },
            ${ nel(tags.map(t => Q(t))) },
            ${ Q(size) },
            ${ Q(fam) }
          )
        }
      case And(l, r) => '{ And(${ bool(l) }, ${ bool(r) }) }
      case StringNext(mode, s, i, ch, end) =>
        val step = mode match {
          case StringNextMode.Advance    => '{ StringNextMode.Advance }
          case StringNextMode.RequireEnd => '{ StringNextMode.RequireEnd }
        }
        '{
          StringNext(
            $step,
            ${ cheap(s) },
            ${ cheap(i) },
            ${ option(ch.map(cell)) },
            ${ option(end.map(cell)) }
          )
        }
      case StringFind(mode, s, i, limit, lit, start, end) =>
        val anchor = mode match {
          case StringFindMode.Prefix   => '{ StringFindMode.Prefix }
          case StringFindMode.Suffix   => '{ StringFindMode.Suffix }
          case StringFindMode.Anywhere => '{ StringFindMode.Anywhere }
        }
        '{
          StringFind(
            $anchor,
            ${ cheap(s) },
            ${ cheap(i) },
            ${ option(limit.map(cheap)) },
            ${ Q(lit) },
            ${ option(start.map(cell)) },
            ${ option(end.map(cell)) }
          )
        }
      case SetMut(m, x)            => '{ SetMut(${ cell(m) }, ${ expr(x) }) }
      case LetBool(b, value, body) =>
        '{ LetBool(${ binder(b) }, ${ expr(value) }, ${ bool(body) }) }
      case LetMutBool(m, body) => '{ LetMutBool(${ cell(m) }, ${ bool(body) }) }
    }
  }
}
