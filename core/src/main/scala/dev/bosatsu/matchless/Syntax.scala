package dev.bosatsu.matchless

import cats.data.NonEmptyList
import dev.bosatsu.edn.{Edn, EdnCodec, MatchlessEdn}
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.rankn.DataRepr
import dev.bosatsu.{Identifier, Lit, PackageName, library}
import scala.quoted.{Expr as Q, Quotes, Type}

/** Build Matchless trees from constant EDN strings in Scala 3.
  *
  * Import `dev.bosatsu.matchless.Syntax.*` to use `ml("(f x)")` for expressions
  * and `mlBool("(= x 0)")` for predicates. Parsing happens at compile time.
  * For runtime strings use [[dev.bosatsu.edn.MatchlessEdn]].
  */
object Syntax {
  /** The origin of a global in library `show --ir matchless` output. */
  type LibraryScope = (library.Name, library.Version)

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

  /** Build an expression preserving each global's library and version from
    * the `with-origins` table.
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
        s"Expected a constant Matchless string. Use MatchlessEdn.$runtime for runtime input.",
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
      checked(str, MatchlessEdn.exprCodec[Unit], "parseExpr", Some("mlLibrary"))
    new Lift[Unit, A](_ => from).expression(tree)
  }

  private def boolImpl[A: Type](from: Q[A], str: Q[String])(using
      Quotes
  ): Q[BoolExpr[A]] = {
    val tree = checked(
      str,
      MatchlessEdn.boolCodec[Unit],
      "parseBool",
      Some("mlLibraryBool")
    )
    new Lift[Unit, A](_ => from).predicate(tree)
  }

  private def libraryExprImpl(
      str: Q[String]
  )(using Quotes): Q[Expr[LibraryScope]] =
    new Lift[LibraryScope, LibraryScope](scope).expression(
      checked(str, MatchlessEdn.exprCodec[LibraryScope], "parseExpr")
    )

  private def libraryBoolImpl(
      str: Q[String]
  )(using Quotes): Q[BoolExpr[LibraryScope]] =
    new Lift[LibraryScope, LibraryScope](scope).predicate(
      checked(str, MatchlessEdn.boolCodec[LibraryScope], "parseBool")
    )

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
    case Lit.Integer(n) if n.bitLength <= 63 =>
      '{ Lit.Integer(${ Q(n.longValue) }) }
    case Lit.Integer(n) => '{ Lit.Integer(${ Q(BigInt(n)) }.bigInteger) }
    case Lit.Str(s)     => '{ Lit.Str(${ Q(s) }) }
    case c: Lit.Chr     => '{ Lit.Chr.fromCodePoint(${ Q(c.toCodePoint) }) }
    case f: Lit.Float64 =>
      '{ Lit.Float64.fromRawLongBits(${ Q(f.toRawLongBits) }) }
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
  final private class Lift[In, A: Type](origin: In => Q[A])(using quotes: Quotes) {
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

    private def cheap(c: CheapExpr[In]): Q[CheapExpr[A]] = bounded(cheapNode(c))

    private def cheapNode(c: CheapExpr[In]): Q[CheapExpr[A]] = c match {
      case Global(from, pack, b) =>
        val parts = nel(pack.parts.map(s => Q(s)))
        '{ Global(${ origin(from) }, PackageName($parts), ${ name(b) }) }
      case Local(b)                     => '{ Local(${ name(b) }) }
      case LocalAnon(id)                => '{ LocalAnon(${ Q(id) }) }
      case m: LocalAnonMut              => cell(m)
      case ClosureSlot(i)               => '{ ClosureSlot(${ Q(i) }) }
      case Literal(l)                   => '{ Literal(${ literal(l) }) }
      case LitInt64(n)                  => '{ LitInt64(${ Q(n) }) }
      case GetStructElement(x, i, size) =>
        '{ GetStructElement(${ cheap(x) }, ${ Q(i) }, ${ Q(size) }) }
      case GetEnumElement(x, tag, i, size, fam) =>
        '{ GetEnumElement(${ cheap(x) }, ${ Q(tag) }, ${ Q(i) }, ${ Q(size) }, ${ Q(fam) }) }
    }

    private def expr(e: Expr[In]): Q[Expr[A]] = bounded(exprNode(e))

    private def exprNode(e: Expr[In]): Q[Expr[A]] = e match {
      case c: CheapExpr[In]      => cheap(c)
      case MakeStruct(n)         => '{ MakeStruct(${ Q(n) }) }
      case MakeEnum(tag, n, fam) =>
        '{ MakeEnum(${ Q(tag) }, ${ Q(n) }, ${ Q(fam) }) }
      case ZeroNat      => '{ ZeroNat }
      case SuccNat      => '{ SuccNat }
      case PrevNat(x)   => '{ PrevNat(${ expr(x) }) }
      case App(f, args) => '{ App(${ expr(f) }, ${ nel(args.map(expr)) }) }
      case Lambda(captures, rec, params, body) =>
        val cs = Q.ofList(captures.map(expr))
        '{
          Lambda(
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
      case TrueConst           => '{ TrueConst }
      case CompareLit(x, r, l) =>
        '{ CompareLit(${ cheap(x) }, ${ rel(r) }, ${ literal(l) }) }
      case CompareInt(x, r, y) =>
        '{ CompareInt(${ cheap(x) }, ${ rel(r) }, ${ cheap(y) }) }
      case CompareInt64(x, r, y) =>
        '{ CompareInt64(${ cheap(x) }, ${ rel(r) }, ${ cheap(y) }) }
      case CompareFloat64(x, r, y) =>
        '{ CompareFloat64(${ cheap(x) }, ${ rel(r) }, ${ cheap(y) }) }
      case EqualsNat(x, nat) =>
        val n = nat match {
          case DataRepr.ZeroNat => '{ DataRepr.ZeroNat }
          case DataRepr.SuccNat => '{ DataRepr.SuccNat }
        }
        '{ EqualsNat(${ cheap(x) }, $n) }
      case CheckVariant(x, tag, size, fam) =>
        '{ CheckVariant(${ cheap(x) }, ${ Q(tag) }, ${ Q(size) }, ${ Q(fam) }) }
      case CheckVariantSet(x, tags, size, fam) =>
        '{
          CheckVariantSet(
            ${ cheap(x) },
            ${ nel(tags.map(t => Q(t))) },
            ${ Q(size) },
            ${ Q(fam) }
          )
        }
      case And(l, r)               => '{ And(${ bool(l) }, ${ bool(r) }) }
      case SetMut(m, x)            => '{ SetMut(${ cell(m) }, ${ expr(x) }) }
      case LetBool(b, value, body) =>
        '{ LetBool(${ binder(b) }, ${ expr(value) }, ${ bool(body) }) }
      case LetMutBool(m, body) => '{ LetMutBool(${ cell(m) }, ${ bool(body) }) }
    }
  }
}
