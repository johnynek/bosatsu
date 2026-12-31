package dev.bosatsu

import _root_.bosatsu.{TypedAst => proto}
import cats.{Eval, Foldable, Monad, MonadError}
import cats.data.{NonEmptyList, ReaderT}
import cats.parse.{Parser => P}
//import cats.effect.IO
import dev.bosatsu.graph.{Memoize, Toposort}
import dev.bosatsu.hashing.{Algo, HashValue}
import dev.bosatsu.rankn.{
  ConstructorParam,
  DefinedType,
  Type,
  TypeAlias,
  TypeEnv
}
import dev.bosatsu.tool.{CliException, PackageBindings}
import scala.util.{Failure, Success, Try}
import scala.reflect.ClassTag
import scala.collection.immutable.{SortedMap, SortedSet}
import scala.collection.mutable
import scala.annotation.unused

import Identifier.{Bindable, Constructor}

import cats.implicits._

/** convert TypedExpr to and from Protobuf representation
  */
object ProtoConverter {
  @unused private given canEqualTypeValue
      : CanEqual[proto.Type.Value, proto.Type.Value] =
    CanEqual.derived
  @unused private given canEqualPatternValue
      : CanEqual[proto.Pattern.Value, proto.Pattern.Value] =
    CanEqual.derived
  @unused private given canEqualListPartValue
      : CanEqual[proto.ListPart.Value, proto.ListPart.Value] =
    CanEqual.derived
  @unused private given canEqualStrPartValue
      : CanEqual[proto.StrPart.Value, proto.StrPart.Value] =
    CanEqual.derived
  @unused private given canEqualRecursionKind
      : CanEqual[proto.RecursionKind, proto.RecursionKind] =
    CanEqual.derived
  @unused private given canEqualTypedExprValue
      : CanEqual[proto.TypedExpr.Value, proto.TypedExpr.Value] =
    CanEqual.derived
  @unused private given canEqualLiteralValue
      : CanEqual[proto.Literal.Value, proto.Literal.Value] =
    CanEqual.derived
  @unused private given canEqualVariance
      : CanEqual[proto.Variance, proto.Variance] =
    CanEqual.derived
  @unused private given canEqualKindValue
      : CanEqual[proto.Kind.Value, proto.Kind.Value] =
    CanEqual.derived
  @unused private given canEqualDefinedTypeRefValue: CanEqual[
    proto.DefinedTypeReference.Value,
    proto.DefinedTypeReference.Value
  ] =
    CanEqual.derived
  @unused private given canEqualTypeAliasRefValue: CanEqual[
    proto.TypeAliasReference.Value,
    proto.TypeAliasReference.Value
  ] =
    CanEqual.derived
  @unused private given canEqualConstructorRefValue: CanEqual[
    proto.ConstructorReference.Value,
    proto.ConstructorReference.Value
  ] =
    CanEqual.derived
  @unused private given canEqualReferantValue
      : CanEqual[proto.Referant.Referant, proto.Referant.Referant] =
    CanEqual.derived
  @unused private given canEqualExportKind
      : CanEqual[proto.ExportKind, proto.ExportKind] =
    CanEqual.derived
  case class NameParseError(name: String, message: String, error: P.Error)
      extends Exception(message)

  case class IdAssignment[A1, A2](mapping: Map[A1, Int], inOrder: Vector[A2]) {
    inline def get(
        a1: A1,
        inline a2: => A2
    ): Either[(IdAssignment[A1, A2], Int), Int] =
      mapping.get(a1) match {
        case Some(id) => Right(id)
        case None     =>
          val id = inOrder.size
          val next =
            copy(mapping = mapping.updated(a1, id), inOrder = inOrder :+ a2)
          Left((next, id))
      }

    def indexOf(a1: A1): Option[Int] =
      mapping.get(a1)
  }

  object IdAssignment {
    def empty[A1, A2]: IdAssignment[A1, A2] =
      IdAssignment(Map.empty, Vector.empty)
  }

  case class SerState(
      strings: IdAssignment[String, String],
      types: IdAssignment[Type, proto.Type],
      patterns: IdAssignment[
        Pattern[(PackageName, Constructor), Type],
        proto.Pattern
      ],
      expressions: IdAssignment[TypedExpr[Any], proto.TypedExpr]
  ) {

    inline def stringId(s: String): Either[(SerState, Int), Int] =
      strings.get(s, s) match {
        case Right(id)        => Right(id)
        case Left((next, id)) => Left((copy(strings = next), id))
      }

    inline def typeId(
        t: Type,
        inline protoType: => proto.Type
    ): Either[(SerState, Int), Int] =
      types.get(t, protoType) match {
        case Right(id)        => Right(id)
        case Left((next, id)) => Left((copy(types = next), id))
      }
  }

  object SerState {
    val empty: SerState =
      SerState(
        IdAssignment.empty,
        IdAssignment.empty,
        IdAssignment.empty,
        IdAssignment.empty
      )
  }

  trait ProtoState[+A] {
    self =>
    def run(s: SerState): Eval[Try[(SerState, A)]]

    final def map[B](fn: A => B): ProtoState[B] =
      ProtoState { s =>
        Eval.defer(run(s)).map {
          case Success((ss, a)) => Success((ss, fn(a)))
          case Failure(err)     => Failure(err)
        }
      }

    final def flatMap[B](fn: A => ProtoState[B]): ProtoState[B] =
      ProtoState { s =>
        Eval.defer(run(s)).flatMap {
          case Success((ss, a)) => Eval.defer(fn(a).run(ss))
          case Failure(err)     => Eval.now(Failure(err))
        }
      }
  }

  object ProtoState {
    def apply[A](fn: SerState => Eval[Try[(SerState, A)]]): ProtoState[A] =
      new ProtoState[A] {
        def run(s: SerState): Eval[Try[(SerState, A)]] = fn(s)
      }

    def pure[A](a: A): ProtoState[A] =
      ProtoState(s => Eval.now(Success((s, a))))

    def fail[A](e: Throwable): ProtoState[A] =
      ProtoState(_ => Eval.now(Failure(e)))

    val get: ProtoState[SerState] =
      ProtoState(s => Eval.now(Success((s, s))))

    def set(s: SerState): ProtoState[Unit] =
      ProtoState(_ => Eval.now(Success((s, ()))))

    given MonadError[ProtoState, Throwable] with
      def pure[A](a: A): ProtoState[A] =
        ProtoState.pure(a)

      override def map[A, B](fa: ProtoState[A])(f: A => B): ProtoState[B] =
        fa.map(f)

      def flatMap[A, B](fa: ProtoState[A])(
          f: A => ProtoState[B]
      ): ProtoState[B] =
        fa.flatMap(f)

      def tailRecM[A, B](a: A)(
          fn: A => ProtoState[Either[A, B]]
      ): ProtoState[B] =
        ProtoState { s0 =>
          def loop(s: SerState, a: A): Eval[Try[(SerState, B)]] =
            Eval.defer(fn(a).run(s)).flatMap {
              case Success((nextS, Right(b))) => Eval.now(Success((nextS, b)))
              case Success((nextS, Left(a1))) => loop(nextS, a1)
              case Failure(err)               => Eval.now(Failure(err))
            }

          loop(s0, a)
        }

      def raiseError[A](e: Throwable): ProtoState[A] =
        ProtoState.fail(e)

      def handleErrorWith[A](
          fa: ProtoState[A]
      )(f: Throwable => ProtoState[A]): ProtoState[A] =
        ProtoState { s =>
          Eval.defer(fa.run(s)).flatMap {
            case success @ Success(_) => Eval.now(success)
            case Failure(err)         => Eval.defer(f(err).run(s))
          }
        }
  }

  type Tab[A] = ProtoState[A]

  implicit class TabMethods[A](val self: Tab[A]) extends AnyVal {
    inline def withFailureContext(inline message: => String): Tab[A] =
      ProtoState { state =>
        Eval.defer(self.run(state)).map {
          case success @ Success(_) => success
          case Failure(cause)       =>
            Failure(new IllegalArgumentException(message, cause))
        }
      }
  }

  private def tabFail[S, A](ex: Exception): Tab[A] =
    MonadError[Tab, Throwable].raiseError(ex)
  private def tabPure[S, A](a: A): Tab[A] =
    Monad[Tab].pure(a)

  private[bosatsu] def getId(s: String): Tab[Int] =
    ProtoState { ss =>
      Eval.now {
        ss.stringId(s) match {
          case Right(idx) =>
            Success((ss, idx + 1))
          case Left((next, idx)) =>
            Success((next, idx + 1))
        }
      }
    }

  private inline def getTypeId(t: Type, inline pt: => proto.Type): Tab[Int] =
    ProtoState { ss =>
      Eval.now {
        ss.typeId(t, pt) match {
          case Right(idx) =>
            Success((ss, idx + 1))
          case Left((next, idx)) =>
            Success((next, idx + 1))
        }
      }
    }

  private def getProtoTypeTab(t: Type): Tab[Option[Int]] =
    ProtoState.get
      .map(_.types.indexOf(t).map(_ + 1))

  private def writePattern(
      p: Pattern[(PackageName, Constructor), Type],
      pp: proto.Pattern
  ): Tab[Int] =
    ProtoState.get
      .flatMap { s =>
        s.patterns.get(p, pp) match {
          case Right(_) =>
            // this is a programming error in this code, if this is hit
            tabFail(new Exception(s"expected $p to be absent"))
          case Left((next, id)) =>
            ProtoState.set(s.copy(patterns = next)).as(id + 1)
        }
      }

  private def writeExpr(te: TypedExpr[Any], pte: proto.TypedExpr): Tab[Int] =
    ProtoState.get
      .flatMap { s =>
        s.expressions.get(te, pte) match {
          case Right(_) =>
            // this is a programming error in this code, if this is hit
            tabFail(new Exception(s"expected $te to be absent"))
          case Left((next, id)) =>
            ProtoState.set(s.copy(expressions = next)).as(id + 1)
        }
      }

  def runTab[A](t: Tab[A]): Try[(SerState, A)] =
    t.run(SerState.empty).value

  class DecodeState private (
      strings: Array[String],
      types: Array[Type],
      dts: Array[DefinedType[Kind.Arg]],
      tas: Array[TypeAlias[Kind.Arg]],
      patterns: Array[Pattern[(PackageName, Constructor), Type]],
      expr: Array[TypedExpr[Region]]
  ) {
    def getString(idx: Int): Option[String] =
      if ((0 <= idx) && (idx < strings.length)) Some(strings(idx))
      else None

    inline def tryString(idx: Int, inline msg: => String): Try[String] =
      if ((0 <= idx) && (idx < strings.length)) Success(strings(idx))
      else Failure(new Exception(msg))

    def getType(idx: Int): Option[Type] =
      if ((0 <= idx) && (idx < types.length)) Some(types(idx))
      else None

    inline def tryType(idx: Int, inline msg: => String): Try[Type] =
      if ((0 <= idx) && (idx < types.length)) Success(types(idx))
      else Failure(new Exception(msg))

    inline def tryPattern(
        idx: Int,
        inline msg: => String
    ): Try[Pattern[(PackageName, Constructor), Type]] =
      if ((0 <= idx) && (idx < patterns.length)) Success(patterns(idx))
      else Failure(new Exception(msg))

    def getDt(idx: Int): Option[DefinedType[Kind.Arg]] =
      if ((0 <= idx) && (idx < dts.length)) Some(dts(idx))
      else None

    def getDefinedTypes: List[DefinedType[Kind.Arg]] =
      dts.toList

    def getTypeAlias(idx: Int): Option[TypeAlias[Kind.Arg]] =
      if ((0 <= idx) && (idx < tas.length)) Some(tas(idx))
      else None

    def getTypeAliases: List[TypeAlias[Kind.Arg]] =
      tas.toList

    def getExpr(idx: Int): Option[TypedExpr[Region]] =
      if ((0 <= idx) && (idx < expr.length)) Some(expr(idx))
      else None

    def withDefinedTypes(vdts: Seq[DefinedType[Kind.Arg]]): DecodeState =
      new DecodeState(strings, types, vdts.toArray, tas, patterns, expr)

    def withTypeAliases(vtas: Seq[TypeAlias[Kind.Arg]]): DecodeState =
      new DecodeState(strings, types, dts, vtas.toArray, patterns, expr)

    def withTypes(ary: Array[Type]): DecodeState =
      new DecodeState(strings, ary, dts, tas, patterns, expr)

    def withPatterns(
        ary: Array[Pattern[(PackageName, Constructor), Type]]
    ): DecodeState =
      new DecodeState(strings, types, dts, tas, ary, expr)

    def withExprs(ary: Array[TypedExpr[Region]]): DecodeState =
      new DecodeState(strings, types, dts, tas, patterns, ary)
  }

  object DecodeState {
    def init(strings: Seq[String]): DecodeState =
      new DecodeState(
        strings.toArray,
        Array.empty,
        Array.empty,
        Array.empty,
        Array.empty,
        Array.empty
      )
  }

  type DTab[A] = ReaderT[Try, DecodeState, A]

  private[bosatsu] inline def lookup(
      idx: Int,
      inline context: => String
  ): DTab[String] =
    def run(decodeState: DecodeState): Try[String] =
      decodeState.getString(idx - 1) match {
        case Some(s) => Success(s)
        case None => Failure(new Exception(s"invalid index: $idx in $context"))
      }

    ReaderT[Try, DecodeState, String](run)

  private inline def lookupType(
      idx: Int,
      inline context: => String
  ): DTab[Type] =
    def run(decodeState: DecodeState): Try[Type] =
      decodeState.getType(idx - 1) match {
        case Some(t) => Success(t)
        case None => Failure(new Exception(s"invalid index: $idx in $context"))
      }

    ReaderT[Try, DecodeState, Type](run)

  private inline def lookupDts(
      idx: Int,
      inline context: => String
  ): DTab[DefinedType[Kind.Arg]] =
    def run(decodeState: DecodeState): Try[DefinedType[Kind.Arg]] =
      decodeState.getDt(idx - 1) match {
        case Some(dt) => Success(dt)
        case None => Failure(new Exception(s"invalid index: $idx in $context"))
      }

    ReaderT[Try, DecodeState, DefinedType[Kind.Arg]](run)

  private inline def lookupTypeAlias(
      idx: Int,
      inline context: => String
  ): DTab[TypeAlias[Kind.Arg]] =
    def run(decodeState: DecodeState): Try[TypeAlias[Kind.Arg]] =
      decodeState.getTypeAlias(idx - 1) match {
        case Some(ta) => Success(ta)
        case None => Failure(new Exception(s"invalid index: $idx in $context"))
      }

    ReaderT[Try, DecodeState, TypeAlias[Kind.Arg]](run)

  private inline def lookupExpr(
      idx: Int,
      inline context: => String
  ): DTab[TypedExpr[Region]] =
    def run(decodeState: DecodeState): Try[TypedExpr[Region]] =
      decodeState.getExpr(idx - 1) match {
        case Some(exp) => Success(exp)
        case None => Failure(new Exception(s"invalid index: $idx in $context"))
      }

    ReaderT[Try, DecodeState, TypedExpr[Region]](run)

  /** this is code to build tables of serialized dags. We use this for types,
    * patterns, expressions
    */
  private def buildTable[A, B: ClassTag](
      ary: Array[A]
  )(fn: (A, Int => Try[B]) => Try[B]): Try[Array[B]] = {
    val result = new Array[B](ary.length)
    def lookup(a: A, max: Int): Int => Try[B] = { idx =>
      if (idx > 0 && idx <= max) Success(result(idx - 1))
      else
        Failure(
          new Exception(s"while decoding $a, invalid index $idx, max: $max")
        )
    }

    var idx = 0
    var res: Failure[Array[B]] | Null = null
    while ((idx < ary.length) && (res eq null)) {
      val a = ary(idx)
      val lookupFn = lookup(a, idx)
      fn(a, lookupFn) match {
        case Success(b)   => result(idx) = b
        case Failure(err) => res = Failure(err)
      }
      idx = idx + 1
    }
    if (res eq null) Success(result)
    else res
  }

  def buildTypes(types: Seq[proto.Type]): DTab[Array[Type]] =
    ReaderT[Try, DecodeState, Array[Type]] { ds =>
      def typeFromProto(p: proto.Type, tpe: Int => Try[Type]): Try[Type] = {
        import proto.Type.Value
        import bosatsu.TypedAst.{Type => _, _}

        def str(i: Int): Try[String] =
          ds.tryString(i - 1, s"invalid string idx: $i in $p")

        def varKindFromProto(vk: proto.VarKind) =
          (str(vk.varName), kindFromProto(vk.kind))
            .mapN((n, k) => (Type.Var.Bound(n), k))

        p.value match {
          case Value.Empty => Failure(new Exception(s"empty type found in $p"))
          case Value.TypeConst(tc) =>
            val proto.TypeConst(packidx, tidx, _) = tc
            str(packidx)
              .product(str(tidx))
              .flatMap { case (pack, t) =>
                typeConstFromStr(pack, t, p.toString)
                  .map(Type.TyConst(_))
              }
          case Value.TypeVar(tv) =>
            str(tv.varName).map(n => Type.TyVar(Type.Var.Bound(n)))
          case Value.TypeForAll(TypeForAll(varKinds, in, _)) =>
            for {
              inT <- tpe(in)
              args <- varKinds.toList.traverse(varKindFromProto)
            } yield Type.forAll(args, inT)

          case Value.TypeExists(TypeExists(varKinds, in, _)) =>
            for {
              inT <- tpe(in)
              args <- varKinds.toList.traverse(varKindFromProto)
            } yield Type.exists(args, inT)

          case Value.TypeApply(TypeApply(left, right, _)) =>
            (tpe(left), tpe(right)).mapN(Type.apply1(_, _))
        }
      }

      buildTable(types.toArray)(typeFromProto)
    }

  def buildPatterns(
      pats: Seq[proto.Pattern]
  ): DTab[Array[Pattern[(PackageName, Constructor), Type]]] =
    ReaderT[
      Try,
      DecodeState,
      Array[Pattern[(PackageName, Constructor), Type]]
    ] { ds =>
      def patternFromProto(
          p: proto.Pattern,
          pat: Int => Try[Pattern[(PackageName, Constructor), Type]]
      ): Try[Pattern[(PackageName, Constructor), Type]] = {
        import proto.Pattern.Value

        def str(i: Int): Try[String] =
          ds.tryString(i - 1, s"invalid string idx: $i in $p")

        def bindable(i: Int): Try[Bindable] =
          str(i).flatMap(toBindable)

        p.value match {
          case Value.Empty => Failure(new Exception("invalid unset pattern"))
          case Value.WildPat(_) => Success(Pattern.WildCard)
          case Value.LitPat(l)  =>
            litFromProto(l).map(Pattern.Literal(_))
          case Value.VarNamePat(sidx) => bindable(sidx).map(Pattern.Var(_))
          case Value.NamedPat(proto.NamedPat(nidx, pidx, _)) =>
            (bindable(nidx), pat(pidx)).mapN(Pattern.Named(_, _))
          case Value.ListPat(proto.ListPat(lp, _)) =>
            def decodePart(part: proto.ListPart): Try[
              Pattern.ListPart[Pattern[(PackageName, Constructor), Type]]
            ] =
              part.value match {
                case proto.ListPart.Value.Empty =>
                  Failure(new Exception(s"invalid empty list pattern in $p"))
                case proto.ListPart.Value.ItemPattern(p) =>
                  pat(p).map(Pattern.ListPart.Item(_))
                case proto.ListPart.Value.UnnamedList(_) =>
                  Success(Pattern.ListPart.WildList)
                case proto.ListPart.Value.NamedList(idx) =>
                  bindable(idx).map(n => Pattern.ListPart.NamedList(n))
              }

            lp.toList.traverse(decodePart).map(Pattern.ListPat(_))
          case Value.StrPat(proto.StrPat(items, _)) =>
            def decodePart(part: proto.StrPart): Try[Pattern.StrPart] =
              part.value match {
                case proto.StrPart.Value.Empty =>
                  Failure(new Exception(s"invalid empty list pattern in $p"))
                case proto.StrPart.Value.LiteralStr(idx) =>
                  str(idx).map(Pattern.StrPart.LitStr(_))
                case proto.StrPart.Value.UnnamedStr(_) =>
                  Success(Pattern.StrPart.WildStr)
                case proto.StrPart.Value.NamedStr(idx) =>
                  bindable(idx).map(n => Pattern.StrPart.NamedStr(n))
                case proto.StrPart.Value.UnnamedChar(_) =>
                  Success(Pattern.StrPart.WildChar)
                case proto.StrPart.Value.NamedChar(idx) =>
                  bindable(idx).map(n => Pattern.StrPart.NamedChar(n))
              }

            items.toList match {
              case Nil =>
                // this is invalid
                Failure(new Exception(s"empty string pattern found in $p"))
              case h :: tail =>
                NonEmptyList(h, tail)
                  .traverse(decodePart)
                  .map(Pattern.StrPat(_))
            }
          case Value.AnnotationPat(proto.AnnotationPat(pidx, tidx, _)) =>
            (
              pat(pidx),
              ds.tryType(tidx - 1, s"invalid type index $tidx in: $p")
            )
              .mapN(Pattern.Annotation(_, _))
          case Value.StructPat(proto.StructPattern(packIdx, cidx, args, _)) =>
            str(packIdx)
              .product(str(cidx))
              .flatMap { case (p, c) =>
                fullNameFromStr(p, c, s"invalid structpat names: $p, $c")
              }
              .flatMap { pc =>
                args.toList.traverse(pat).map(Pattern.PositionalStruct(pc, _))
              }
          case Value.UnionPat(proto.UnionPattern(pats, _)) =>
            pats.toList match {
              case p0 :: p1 :: prest =>
                (pat(p0), pat(p1), prest.traverse(pat))
                  .mapN { (p0, p1, prest) =>
                    Pattern.Union(p0, NonEmptyList(p1, prest))
                  }

              case notTwo =>
                Failure(
                  new Exception(
                    s"invalid union found size: ${notTwo.size}, expected 2 or more"
                  )
                )
            }
        }
      }

      buildTable(pats.toArray)(patternFromProto)
    }

  inline def recursionKindFromProto(
      rec: proto.RecursionKind,
      inline context: => String
  ): Try[RecursionKind] =
    rec match {
      case proto.RecursionKind.NotRec => Success(RecursionKind.NonRecursive)
      case proto.RecursionKind.IsRec  => Success(RecursionKind.Recursive)
      case other                      =>
        Failure(new Exception(s"invalid recursion kind: $other, in $context"))
    }

  inline def matchKindFromProto(
      kind: proto.MatchKind,
      inline context: => String
  ): Try[Declaration.MatchKind] =
    kind.value match {
      case 0     => Success(Declaration.MatchKind.Match)
      case 1     => Success(Declaration.MatchKind.Recur)
      case 2     => Success(Declaration.MatchKind.Loop)
      case other =>
        Failure(new Exception(s"invalid match kind: $other, in $context"))
    }

  def matchKindToProto(kind: Declaration.MatchKind): proto.MatchKind =
    kind match {
      case Declaration.MatchKind.Match => proto.MatchKind.Match
      case Declaration.MatchKind.Recur => proto.MatchKind.Recur
      case Declaration.MatchKind.Loop  => proto.MatchKind.Loop
    }

  /** A package stores the type an annotation widens to and never the proof that
    * it may. Only TypeValidator wants the proof, and it can find one again from
    * the two types, so a tree that has been written and read has every
    * annotation's evidence unrecorded.
    */
  private[bosatsu] def buildExprs(
      exprs: Seq[proto.TypedExpr]
  ): DTab[Array[TypedExpr[Region]]] =
    ReaderT[Try, DecodeState, Array[TypedExpr[Region]]] { ds =>
      def expressionFromProto(
          ex: proto.TypedExpr,
          exprOf: Int => Try[TypedExpr[Region]]
      ): Try[TypedExpr[Region]] = {
        import proto.TypedExpr.Value

        def str(i: Int): Try[String] =
          ds.tryString(i - 1, s"invalid string idx: $i in $ex")

        def bindable(i: Int): Try[Bindable] =
          str(i).flatMap(toBindable)

        def ident(i: Int): Try[Identifier] =
          str(i).flatMap(toIdent)

        def typeOf(i: Int): Try[Type] =
          ds.tryType(i - 1, s"invalid type id in $ex")

        def exprRegion: Try[Region] =
          regionFromProto(ex.region)

        ex.value match {
          case Value.Empty => Failure(new Exception("invalid empty TypedExpr"))
          case Value.GenericExpr(proto.GenericExpr(forAlls, exists, expr, _)) =>
            val faList = forAlls.traverse { varKind =>
              (str(varKind.varName), kindFromProto(varKind.kind))
                .mapN((n, k) => (Type.Var.Bound(n), k))
            }

            val exList = exists.traverse { varKind =>
              (str(varKind.varName), kindFromProto(varKind.kind))
                .mapN((n, k) => (Type.Var.Bound(n), k))
            }

            // A GenericExpr with both lists, which older compilers wrote, is
            // a forall over an exists: one Generic node for each.
            (faList, exList, exprOf(expr))
              .mapN((fa, ex, e) => TypedExpr.quantVars(fa.toList, ex.toList, e))
          case Value.AnnotationExpr(ann) =>
            (exprOf(ann.expr), typeOf(ann.typeOf))
              .mapN(
                TypedExpr.Annotation(_, _, TypedExpr.SubtypeEvidence.Unrecorded)
              )
          case Value.LambdaExpr(proto.LambdaExpr(varsName, varsTpe, expr, _)) =>
            (
              varsName.traverse(bindable(_)),
              varsTpe.traverse(typeOf(_)),
              exprOf(expr),
              exprRegion
            )
              .flatMapN { (vs, ts, e, region) =>
                val vsLen = vs.length
                if (vsLen <= 0) {
                  Failure(new Exception(s"no bind names in this lambda: $ex"))
                } else if (vsLen == ts.length) {
                  // we know length > 0 and they match
                  val args = NonEmptyList.fromListUnsafe(
                    vs.iterator.zip(ts.iterator).toList
                  )
                  Success(TypedExpr.AnnotatedLambda(args, e, region))
                } else {
                  Failure(
                    new Exception(
                      s"type list length didn't match bind name length in $ex"
                    )
                  )
                }
              }
          case Value.VarExpr(proto.VarExpr(pack, varname, tpe, _)) =>
            val tryPack =
              if (pack == 0) Success(None)
              else
                for {
                  ps <- str(pack)
                  pack <- parsePack(ps, s"expression: $ex")
                } yield Some(pack)

            (tryPack, typeOf(tpe), exprRegion).tupled
              .flatMap {
                case (None, tpe, region) =>
                  bindable(varname).map(TypedExpr.Local(_, tpe, region))
                case (Some(p), tpe, region) =>
                  ident(varname).map(TypedExpr.Global(p, _, tpe, region))
              }
          case Value.AppExpr(proto.AppExpr(fn, args, resTpe, _)) =>
            (exprOf(fn), args.traverse(exprOf(_)), typeOf(resTpe), exprRegion)
              .flatMapN { case (fn, args, res, region) =>
                NonEmptyList.fromList(args.toList) match {
                  case Some(args) =>
                    Success(TypedExpr.App(fn, args, res, region))
                  case None =>
                    Failure(new Exception(s"no arguments to apply: $ex"))
                }
              }
          case Value.LetExpr(proto.LetExpr(nm, nmexpr, inexpr, rec, _)) =>
            val tryRec = recursionKindFromProto(rec, ex.toString)
            (bindable(nm), exprOf(nmexpr), exprOf(inexpr), tryRec, exprRegion)
              .mapN(TypedExpr.Let(_, _, _, _, _))
          case Value.LoopExpr(proto.LoopExpr(args, bodyExpr, _)) =>
            def decodeArg(
                arg: proto.LoopArg
            ): Try[(Bindable, TypedExpr[Region])] =
              (bindable(arg.varName), exprOf(arg.initExpr)).tupled

            NonEmptyList.fromList(args.toList) match {
              case Some(nel) =>
                (nel.traverse(decodeArg), exprOf(bodyExpr), exprRegion)
                  .mapN(TypedExpr.Loop(_, _, _))
              case None =>
                Failure(new Exception(s"invalid empty loop args in $ex"))
            }
          case Value.RecurExpr(proto.RecurExpr(args, tpe, _)) =>
            (args.toList.traverse(exprOf), typeOf(tpe), exprRegion)
              .flatMapN { (as, tpe, region) =>
                NonEmptyList.fromList(as) match {
                  case Some(nel) =>
                    Success(TypedExpr.Recur(nel, tpe, region))
                  case None =>
                    Failure(new Exception(s"invalid empty recur args in $ex"))
                }
              }
          case Value.LiteralExpr(proto.LiteralExpr(lit, tpe, _)) =>
            lit match {
              case None =>
                Failure(new Exception(s"invalid missing literal in $ex"))
              case Some(lit) =>
                (litFromProto(lit), typeOf(tpe), exprRegion)
                  .mapN(TypedExpr.Literal(_, _, _))
            }
          case Value.MatchExpr(
                proto.MatchExpr(argId, branches, matchKind0, _)
              ) =>
            def decodeGuard(
                b: proto.Branch
            ): Try[Option[TypedExpr.BranchGuard[Region]]] = {
              val boolGuard = Option.when(b.guardExpr != 0)(b.guardExpr)
              (boolGuard, b.matchGuard) match {
                case (None, None)         => Success(None)
                case (Some(exprId), None) =>
                  exprOf(exprId).map(expr => Some(TypedExpr.BoolGuard(expr)))
                case (None, Some(protoMatchGuard)) =>
                  val innerGuard =
                    Option.when(protoMatchGuard.guardExpr != 0)(
                      protoMatchGuard.guardExpr
                    )
                  (
                    exprOf(protoMatchGuard.argExpr),
                    ds.tryPattern(
                      protoMatchGuard.pattern - 1,
                      s"invalid guard pattern in $ex"
                    ),
                    innerGuard.traverse(exprOf),
                    regionFromProto(protoMatchGuard.patternRegion)
                  ).mapN { (argExpr, pattern, guardExpr, patternRegion) =>
                    Some(
                      TypedExpr.MatchGuard(argExpr, pattern, guardExpr)(using
                        patternRegion
                      )
                    )
                  }
                case (Some(_), Some(_)) =>
                  Failure(
                    new Exception(
                      s"invalid branch with both guardExpr and matchGuard set in $ex"
                    )
                  )
              }
            }

            def buildBranch(b: proto.Branch): Try[
              TypedExpr.Branch[Region]
            ] =
              (
                ds.tryPattern(b.pattern - 1, s"invalid pattern in $ex"),
                decodeGuard(b),
                exprOf(b.resultExpr),
                regionFromProto(b.patternRegion)
              ).mapN((pattern, guardNode, expr, patternRegion) =>
                TypedExpr.Branch.fromGuardNode(pattern, guardNode, expr)(using
                  patternRegion
                )
              )

            NonEmptyList.fromList(branches.toList) match {
              case Some(nel) =>
                (
                  exprOf(argId),
                  nel.traverse(buildBranch),
                  exprRegion,
                  matchKindFromProto(matchKind0, ex.toString)
                ).mapN { (arg, builtBranches, region, matchKind) =>
                  TypedExpr.Match(matchKind, arg, builtBranches, region)
                }
              case None =>
                Failure(new Exception(s"invalid empty branches in $ex"))
            }
        }
      }

      buildTable(exprs.toArray)(expressionFromProto)
    }

  private inline def parsePack(
      pstr: String,
      inline context: => String
  ): Try[PackageName] =
    PackageName.parse(pstr) match {
      case None =>
        Failure(new Exception(s"invalid package name: $pstr, in $context"))
      case Some(pack) => Success(pack)
    }

  private inline def fullNameFromStr(
      pstr: String,
      tstr: String,
      inline context: => String
  ): Try[(PackageName, Constructor)] =
    parsePack(pstr, context) match {
      case Success(pack) =>
        toConstructor(tstr) match {
          case Success(cons)       => Success((pack, cons))
          case failure: Failure[?] =>
            failure.asInstanceOf[Try[(PackageName, Constructor)]]
        }
      case failure: Failure[?] =>
        failure.asInstanceOf[Try[(PackageName, Constructor)]]
    }

  inline def typeConstFromStr(
      pstr: String,
      tstr: String,
      inline context: => String
  ): Try[Type.Const.Defined] =
    fullNameFromStr(pstr, tstr, context) match {
      case Success((p, c))     => Success(Type.Const.Defined(p, TypeName(c)))
      case failure: Failure[?] =>
        failure.asInstanceOf[Try[Type.Const.Defined]]
    }

  def typeConstFromProto(p: proto.TypeConst): DTab[Type.Const.Defined] = {
    val proto.TypeConst(packidx, tidx, _) = p
    lookup(packidx, s"package in: $p")
      .product(lookup(tidx, s"type in: $p"))
      .flatMapF { case (pack, t) => typeConstFromStr(pack, t, p.toString) }
  }

  def typeConstToProto(tc: Type.Const): Tab[proto.TypeConst] =
    tc match {
      case Type.Const.Defined(p, n) =>
        for {
          pidx <- getId(p.asString)
          nidx <- getId(n.ident.sourceCodeRepr)
        } yield proto.TypeConst(pidx, nidx)
    }

  def typeVarBoundToProto(tvb: Type.Var.Bound): Tab[proto.TypeVar] =
    getId(tvb.name).map(proto.TypeVar(_))

  def typeVarBoundFromProto(tv: proto.TypeVar): DTab[Type.Var.Bound] =
    lookup(tv.varName, s"typevar: $tv").map(Type.Var.Bound(_))

  def typeToProto(p: Type): Tab[Int] = {
    import proto.Type.Value
    import bosatsu.TypedAst.{Type => _, _}

    getProtoTypeTab(p)
      .flatMap {
        case Some(p) => tabPure(p)
        case None    =>
          p match {
            case Type.ForAll(vars, in) =>
              (
                vars.toList.traverse { case (b, k) => varKindToProto(b, k) },
                typeToProto(in)
              )
                .flatMapN { (faids, idx) =>
                  getTypeId(
                    p,
                    proto.Type(Value.TypeForAll(TypeForAll(faids, idx)))
                  )
                }
            case Type.Exists(vars, in) =>
              (
                vars.toList.traverse { case (b, k) => varKindToProto(b, k) },
                typeToProto(in)
              )
                .flatMapN { (exids, idx) =>
                  getTypeId(
                    p,
                    proto.Type(Value.TypeExists(TypeExists(exids, idx)))
                  )
                }
            case Type.TyApply(on, arg) =>
              typeToProto(on)
                .product(typeToProto(arg))
                .flatMap { case (li, ri) =>
                  getTypeId(p, proto.Type(Value.TypeApply(TypeApply(li, ri))))
                }
            case Type.TyConst(tcd) =>
              typeConstToProto(tcd)
                .flatMap { pt =>
                  getTypeId(p, proto.Type(Value.TypeConst(pt)))
                }
            case Type.TyVar(Type.Var.Bound(n)) =>
              getId(n).flatMap { id =>
                getTypeId(p, proto.Type(Value.TypeVar(TypeVar(id))))
              }
            case Type.TyVar(Type.Var.Skolem(_, _, _, _)) | Type.TyMeta(_) =>
              tabFail(new Exception(s"invalid type to serialize: $p"))
          }
      }
  }

  def litToProto(l: Lit): proto.Literal = {
    val protoLit = l match {
      case Lit.Int64(i)   => proto.Literal.Value.Int64Value(i)
      case Lit.Integer(i) =>
        try {
          proto.Literal.Value.IntValueAs64(i.longValueExact)
        } catch {
          case _: ArithmeticException =>
            proto.Literal.Value.IntValueAsString(i.toString)
        }
      case c @ Lit.Chr(_) =>
        proto.Literal.Value.CharValue(c.toCodePoint)
      case Lit.Str(str) =>
        proto.Literal.Value.StringValue(str)
      case f: Lit.Float64 =>
        proto.Literal.Value.Float64ValueAsBits(f.toRawLongBits)
    }
    proto.Literal(protoLit)
  }

  def litFromProto(l: proto.Literal): Try[Lit] =
    l.value match {
      case proto.Literal.Value.Empty =>
        Failure(new Exception("unexpected unset Literal value in pattern"))
      case proto.Literal.Value.StringValue(s) =>
        Success(Lit.Str(s))
      case proto.Literal.Value.CharValue(cp) =>
        Success(Lit.Chr.fromCodePoint(cp))
      case proto.Literal.Value.Int64Value(l) =>
        Success(Lit.Int64(l))
      case proto.Literal.Value.IntValueAs64(l) =>
        Success(Lit(l))
      case proto.Literal.Value.IntValueAsString(s) =>
        Success(Lit.Integer(new java.math.BigInteger(s)))
      case proto.Literal.Value.Float64ValueAsBits(bits) =>
        Success(Lit.Float64.fromRawLongBits(bits))
    }

  private def regionToProto(region: Region): proto.Region =
    proto.Region(start = region.start, end = region.end)

  private def regionFromProto(
      region: Option[proto.Region]
  ): Try[Region] =
    region match {
      case Some(proto.Region(start, end, _)) => Success(Region(start, end))
      case None                              =>
        // Older serialized package artifacts did not persist regions.
        // The compile cache is versioned separately, so it will miss and
        // rebuild under the regionful schema instead of decoding these empties.
        Success(Region.empty)
    }

  def patternToProto(p: Pattern[(PackageName, Constructor), Type]): Tab[Int] =
    ProtoState.get
      .map(_.patterns.indexOf(p))
      .flatMap {
        case Some(idx) => tabPure(idx + 1)
        case None      =>
          p match {
            case Pattern.WildCard =>
              writePattern(
                p,
                proto.Pattern(proto.Pattern.Value.WildPat(proto.WildCardPat()))
              )
            case Pattern.Literal(lit) =>
              val litP = litToProto(lit)
              writePattern(p, proto.Pattern(proto.Pattern.Value.LitPat(litP)))
            case Pattern.Var(n) =>
              getId(n.sourceCodeRepr)
                .flatMap { idx =>
                  writePattern(
                    p,
                    proto.Pattern(proto.Pattern.Value.VarNamePat(idx))
                  )
                }
            case named @ Pattern.Named(n, p) =>
              getId(n.sourceCodeRepr)
                .product(patternToProto(p))
                .flatMap { case (idx, pidx) =>
                  writePattern(
                    named,
                    proto.Pattern(
                      proto.Pattern.Value.NamedPat(proto.NamedPat(idx, pidx))
                    )
                  )
                }
            case Pattern.StrPat(parts) =>
              parts
                .traverse {
                  case Pattern.StrPart.WildStr =>
                    tabPure(
                      proto.StrPart(
                        proto.StrPart.Value.UnnamedStr(proto.WildCardPat())
                      )
                    )
                  case Pattern.StrPart.WildChar =>
                    tabPure(
                      proto.StrPart(
                        proto.StrPart.Value.UnnamedChar(proto.WildCardPat())
                      )
                    )
                  case Pattern.StrPart.NamedStr(n) =>
                    getId(n.sourceCodeRepr).map { idx =>
                      proto.StrPart(proto.StrPart.Value.NamedStr(idx))
                    }
                  case Pattern.StrPart.NamedChar(n) =>
                    getId(n.sourceCodeRepr).map { idx =>
                      proto.StrPart(proto.StrPart.Value.NamedChar(idx))
                    }
                  case Pattern.StrPart.LitStr(s) =>
                    getId(s).map { idx =>
                      proto.StrPart(proto.StrPart.Value.LiteralStr(idx))
                    }
                }
                .flatMap { parts =>
                  writePattern(
                    p,
                    proto.Pattern(
                      proto.Pattern.Value.StrPat(proto.StrPat(parts.toList))
                    )
                  )
                }
            case Pattern.ListPat(items) =>
              items
                .traverse {
                  case Pattern.ListPart.Item(itemPat) =>
                    patternToProto(itemPat).map { pidx =>
                      proto.ListPart(proto.ListPart.Value.ItemPattern(pidx))
                    }
                  case Pattern.ListPart.WildList =>
                    tabPure(
                      proto.ListPart(
                        proto.ListPart.Value.UnnamedList(proto.WildCardPat())
                      )
                    )
                  case Pattern.ListPart.NamedList(bindable) =>
                    getId(bindable.sourceCodeRepr).map { idx =>
                      proto.ListPart(proto.ListPart.Value.NamedList(idx))
                    }
                }
                .flatMap { parts =>
                  writePattern(
                    p,
                    proto.Pattern(
                      proto.Pattern.Value.ListPat(proto.ListPat(parts))
                    )
                  )
                }
            case ann @ Pattern.Annotation(p, tpe) =>
              patternToProto(p)
                .product(typeToProto(tpe))
                .flatMap { case (pidx, tidx) =>
                  writePattern(
                    ann,
                    proto.Pattern(
                      proto.Pattern.Value
                        .AnnotationPat(proto.AnnotationPat(pidx, tidx))
                    )
                  )
                }
            case pos @ Pattern.PositionalStruct((packName, consName), params) =>
              typeConstToProto(Type.Const.Defined(packName, TypeName(consName)))
                .flatMap { ptc =>
                  params
                    .traverse(patternToProto)
                    .flatMap { parts =>
                      writePattern(
                        pos,
                        proto.Pattern(
                          proto.Pattern.Value.StructPat(
                            proto.StructPattern(
                              packageName = ptc.packageName,
                              constructorName = ptc.typeName,
                              params = parts
                            )
                          )
                        )
                      )
                    }
                }

            case Pattern.Union(h, t) =>
              (h :: t.toList)
                .traverse(patternToProto)
                .flatMap { us =>
                  writePattern(
                    p,
                    proto.Pattern(
                      proto.Pattern.Value.UnionPat(proto.UnionPattern(us))
                    )
                  )
                }
          }
      }

  def varKindToProto(v: Type.Var.Bound, k: Kind): Tab[proto.VarKind] =
    getId(v.name).map { id =>
      proto.VarKind(id, Some(kindToProto(k)))
    }

  def typedExprToProto[A: HasRegion](te: TypedExpr[A]): Tab[Int] =
    ProtoState.get
      .map(_.expressions.indexOf(te))
      .flatMap {
        case Some(idx) => tabPure(idx + 1)
        case None      =>
          import TypedExpr._

          def recurse(expr: TypedExpr[A]): Tab[Int] =
            typedExprToProto(expr)

          def writeTypedExpr(
              expr: TypedExpr[A],
              value: proto.TypedExpr.Value
          ): Tab[Int] =
            writeExpr(
              expr,
              proto.TypedExpr(
                value = value,
                region = Some(regionToProto(HasRegion.region(expr.tag)))
              )
            )

          te match {
            case g @ Generic(quant, expr) =>
              val exprA: TypedExpr[A] = expr
              val fas = quant.forallList.traverse { case (v, k) =>
                varKindToProto(v, k)
              }
              val exs = quant.existList.traverse { case (v, k) =>
                varKindToProto(v, k)
              }
              (fas, exs, recurse(exprA))
                .flatMapN { (fas, exs, exid) =>
                  val ex =
                    proto.GenericExpr(forAlls = fas, exists = exs, expr = exid)
                  writeTypedExpr(g, proto.TypedExpr.Value.GenericExpr(ex))
                }
            case a @ Annotation(term, tpe, _) =>
              // the evidence is not written (see buildExprs)
              val termA: TypedExpr[A] = term
              (recurse(termA), typeToProto(tpe)).flatMapN { (term, tpe) =>
                val ex = proto.AnnotationExpr(
                  expr = term,
                  typeOf = tpe,
                  quantifierEvidence = None
                )
                writeTypedExpr(a, proto.TypedExpr.Value.AnnotationExpr(ex))
              }
            case al @ AnnotatedLambda(args, res, _) =>
              args.toList
                .traverse { case (n, tpe) =>
                  getId(n.sourceCodeRepr).product(typeToProto(tpe))
                }
                .product(recurse(res))
                .flatMap { case (args, resid) =>
                  val ex =
                    proto.LambdaExpr(args.map(_._1), args.map(_._2), resid)
                  writeTypedExpr(al, proto.TypedExpr.Value.LambdaExpr(ex))
                }
            case l @ Local(nm, tpe, _) =>
              getId(nm.sourceCodeRepr)
                .product(typeToProto(tpe))
                .flatMap { case (varId, tpeId) =>
                  val ex = proto.VarExpr(0, varId, tpeId)
                  writeTypedExpr(l, proto.TypedExpr.Value.VarExpr(ex))
                }
            case g @ Global(pack, nm, tpe, _) =>
              (
                getId(pack.asString),
                getId(nm.sourceCodeRepr),
                typeToProto(tpe)
              ).tupled
                .flatMap { case (packId, varId, tpeId) =>
                  val ex = proto.VarExpr(packId, varId, tpeId)
                  writeTypedExpr(g, proto.TypedExpr.Value.VarExpr(ex))
                }
            case a @ App(fn, args, resTpe, _) =>
              recurse(fn)
                .product(args.traverse(recurse))
                .product(typeToProto(resTpe))
                .flatMap { case ((fn, args), resTpe) =>
                  val ex = proto.AppExpr(fn, args.toList, resTpe)
                  writeTypedExpr(a, proto.TypedExpr.Value.AppExpr(ex))
                }
            case let @ Let(nm, nmexpr, inexpr, rec, _) =>
              val prec = rec match {
                case RecursionKind.Recursive    => proto.RecursionKind.IsRec
                case RecursionKind.NonRecursive => proto.RecursionKind.NotRec
              }
              getId(nm.sourceCodeRepr)
                .product(recurse(nmexpr))
                .product(recurse(inexpr))
                .flatMap { case ((nm, nmexpr), inexpr) =>
                  val ex = proto.LetExpr(nm, nmexpr, inexpr, prec)
                  writeTypedExpr(let, proto.TypedExpr.Value.LetExpr(ex))
                }
            case loop @ Loop(args, bodyExpr, _) =>
              args.toList
                .traverse { case (nm, initExpr) =>
                  (getId(nm.sourceCodeRepr), recurse(initExpr))
                    .mapN(proto.LoopArg(_, _))
                }
                .product(recurse(bodyExpr))
                .flatMap { case (pargs, bodyId) =>
                  val ex = proto.LoopExpr(pargs, bodyId)
                  writeTypedExpr(loop, proto.TypedExpr.Value.LoopExpr(ex))
                }
            case recur @ Recur(args, tpe0, _) =>
              args.toList
                .traverse(recurse)
                .product(typeToProto(tpe0))
                .flatMap { case (pargs, tpe) =>
                  val ex = proto.RecurExpr(pargs, tpe)
                  writeTypedExpr(recur, proto.TypedExpr.Value.RecurExpr(ex))
                }
            case lit @ Literal(l, tpe, _) =>
              typeToProto(tpe)
                .flatMap { tpe =>
                  val ex = proto.LiteralExpr(Some(litToProto(l)), tpe)
                  writeTypedExpr(lit, proto.TypedExpr.Value.LiteralExpr(ex))
                }
            case m @ Match(argE, branches, _) =>
              def encodeGuard(
                  guard: TypedExpr.BranchGuard[A]
              ): Tab[(Int, Option[proto.MatchGuard])] =
                guard match {
                  case TypedExpr.BoolGuard(guardExpr) =>
                    recurse(guardExpr).map(exprId => (exprId, None))
                  case guard @ TypedExpr.MatchGuard(
                        argExpr,
                        pattern,
                        guardExpr
                      ) =>
                    (
                      recurse(argExpr),
                      patternToProto(pattern),
                      guardExpr.traverse(recurse)
                    ).mapN { (argExprId, patternId, guardExprId) =>
                      (
                        0,
                        Some(
                          proto.MatchGuard(
                            argExpr = argExprId,
                            pattern = patternId,
                            guardExpr = guardExprId.getOrElse(0),
                            patternRegion =
                              Some(regionToProto(guard.patternRegion))
                          )
                        )
                      )
                    }
                }

              def encodeBranch(
                  p: TypedExpr.Branch[A]
              ): Tab[proto.Branch] =
                (
                  patternToProto(p.pattern),
                  p.guardNode.traverse(encodeGuard),
                  recurse(p.expr)
                )
                  .mapN { (pat, guard, expr) =>
                    val (guardExpr, matchGuard) = guard.getOrElse((0, None))
                    proto.Branch(
                      pattern = pat,
                      resultExpr = expr,
                      guardExpr = guardExpr,
                      patternRegion = Some(regionToProto(p.patternRegion)),
                      matchGuard = matchGuard
                    )
                  }

              recurse(argE)
                .product(branches.toList.traverse(encodeBranch))
                .flatMap { case (argId, branches) =>
                  val ex = proto.MatchExpr(
                    argId,
                    branches,
                    matchKindToProto(m.matchKind)
                  )
                  writeTypedExpr(m, proto.TypedExpr.Value.MatchExpr(ex))
                }
          }
      }
      .withFailureContext(s"in typedExprToProto: $te")

  def varianceToProto(v: Variance): proto.Variance =
    v match {
      case Variance.Phantom       => proto.Variance.Phantom
      case Variance.Covariant     => proto.Variance.Covariant
      case Variance.Contravariant => proto.Variance.Contravariant
      case Variance.Invariant     => proto.Variance.Invariant
    }

  def varianceFromProto(p: proto.Variance): Try[Variance] =
    p match {
      case proto.Variance.Phantom             => Success(Variance.Phantom)
      case proto.Variance.Covariant           => Success(Variance.Covariant)
      case proto.Variance.Contravariant       => Success(Variance.Contravariant)
      case proto.Variance.Invariant           => Success(Variance.Invariant)
      case proto.Variance.Unrecognized(value) =>
        Failure(new Exception(s"unrecognized value for variance: $value"))
    }

  def kindToProto(kind: Kind): proto.Kind =
    Kind.kindToLong(kind) match {
      case Some(idx) =>
        proto.Kind(proto.Kind.Value.Encoded(idx))
      case None =>
        kind match {
          case Kind.Type => proto.Kind(proto.Kind.Value.Type(proto.TypeKind()))
          case Kind.Cons(Kind.Arg(v, i), o) =>
            val vp = varianceToProto(v)
            val ip = kindToProto(i)
            val op = kindToProto(o)
            proto.Kind(
              proto.Kind.Value.Cons(proto.ConsKind(vp, Some(ip), Some(op)))
            )
        }
    }
  def kindFromProto(kp: Option[proto.Kind]): Try[Kind] =
    kp match {
      case Some(proto.Kind(proto.Kind.Value.Encoded(idx), _)) =>
        Kind.longToKind(idx) match {
          case Some(k) => Success(k)
          case None    =>
            Failure(new Exception(s"could not decode $idx into Kind"))
        }
      case Some(proto.Kind(proto.Kind.Value.Type(proto.TypeKind(_)), _)) =>
        Success(Kind.Type)
      case Some(
            proto.Kind(proto.Kind.Value.Cons(proto.ConsKind(v, i, o, _)), _)
          ) =>
        for {
          variance <- varianceFromProto(v)
          kindI <- kindFromProto(i)
          kindO <- kindFromProto(o)
        } yield Kind.Cons(Kind.Arg(variance, kindI), kindO)
      case None | Some(proto.Kind(proto.Kind.Value.Empty, _)) =>
        Failure(new Exception("missing Kind"))
    }

  private def typeParamToProto(
      tv: (Type.Var.Bound, Kind.Arg)
  ): Tab[proto.TypeParam] =
    typeVarBoundToProto(tv._1)
      .map { tvb =>
        val Kind.Arg(variance, kind) = tv._2
        proto.TypeParam(
          Some(tvb),
          varianceToProto(variance),
          Some(kindToProto(kind))
        )
      }

  private def typeParamFromProto(
      tp: proto.TypeParam
  ): DTab[(Type.Var.Bound, Kind.Arg)] =
    tp.typeVar match {
      case None =>
        ReaderT.liftF(
          Failure(new Exception(s"expected type variable in $tp"))
        )
      case Some(tv) =>
        val ka = for {
          v <- varianceFromProto(tp.variance)
          k <- kindFromProto(tp.kind)
        } yield Kind.Arg(v, k)

        typeVarBoundFromProto(tv)
          .product(ReaderT.liftF(ka))
    }

  def definedTypeToProto(d: DefinedType[Kind.Arg]): Tab[proto.DefinedType] =
    typeConstToProto(d.toTypeConst).flatMap { tc =>
      val protoTypeParams: Tab[List[proto.TypeParam]] =
        d.annotatedTypeParams.traverse(typeParamToProto)

      val constructors: Tab[List[proto.ConstructorFn]] =
        d.constructors.traverse { cf =>
          (
            cf.args
              .traverse { param =>
                for {
                  tidx <- typeToProto(param.tpe)
                  nameIdx <- getId(param.name.sourceCodeRepr)
                  defaultNameIdx <- param.defaultBinding match {
                    case Some(defaultName) =>
                      getId(defaultName.sourceCodeRepr)
                    case None =>
                      tabPure(0)
                  }
                  defaultTypeIdx <- param.defaultType match {
                    case Some(defaultType) =>
                      typeToProto(defaultType)
                    case None =>
                      tabPure(0)
                  }
                } yield proto.FnParam(
                  name = nameIdx,
                  typeOf = tidx,
                  defaultBindingName = defaultNameIdx,
                  defaultTypeOf = defaultTypeIdx
                )
              },
            cf.exists.traverse(typeParamToProto)
          ).flatMapN { (params, exists) =>
            getId(cf.name.asString)
              .map { id =>
                proto.ConstructorFn(id, params, exists)
              }
          }
        }

      (protoTypeParams, constructors)
        .mapN(proto.DefinedType(Some(tc), _, _))
    }

  def definedTypeFromProto(
      pdt: proto.DefinedType
  ): DTab[DefinedType[Kind.Arg]] = {
    def fnParamFromProto(p: proto.FnParam): DTab[ConstructorParam] =
      for {
        name <- lookup(p.name, p.toString)
        bn <- ReaderT.liftF(toBindable(name))
        tpe <- lookupType(p.typeOf, s"invalid type id: $p")
        default <- {
          val idx = p.defaultBindingName
          if (idx == 0) ReaderT.pure[Try, DecodeState, Option[Bindable]](None)
          else
            lookup(idx, p.toString)
              .flatMap { defaultName =>
                ReaderT
                  .liftF(toBindable(defaultName))
                  .map(Some(_))
              }
        }
        defaultType <- {
          val idx = p.defaultTypeOf
          if (idx == 0) ReaderT.pure[Try, DecodeState, Option[Type]](None)
          else lookupType(idx, s"invalid default type id: $p").map(Some(_))
        }
      } yield ConstructorParam(bn, tpe, default, defaultType)

    def consFromProto(
        c: proto.ConstructorFn
    ): DTab[rankn.ConstructorFn[Kind.Arg]] =
      lookup(c.name, c.toString)
        .flatMap { cname =>
          ReaderT
            .liftF(toConstructor(cname))
            .flatMap { cname =>
              (
                c.params.toList.traverse(fnParamFromProto),
                c.exists.toList.traverse(typeParamFromProto)
              ).mapN { (fnParams, exists) =>
                rankn.ConstructorFn(cname, fnParams, exists)
              }
            }
        }

    pdt.typeConst match {
      case None =>
        ReaderT.liftF(Failure(new Exception(s"missing typeConst: $pdt")))
      case Some(tc) =>
        for {
          tconst <- typeConstFromProto(tc)
          tparams <- pdt.typeParams.toList.traverse(typeParamFromProto)
          cons <- pdt.constructors.toList.traverse(consFromProto)
        } yield DefinedType(tconst.packageName, tconst.name, tparams, cons)
    }
  }

  def typeAliasToProto(ta: TypeAlias[Kind.Arg]): Tab[proto.TypeAlias] =
    (
      typeConstToProto(ta.toTypeConst),
      ta.annotatedTypeParams.traverse(typeParamToProto),
      typeToProto(ta.rhs)
    ).mapN { (tc, params, rhs) =>
      proto.TypeAlias(Some(tc), params, rhs)
    }

  def typeAliasFromProto(
      pta: proto.TypeAlias
  ): DTab[TypeAlias[Kind.Arg]] =
    pta.typeConst match {
      case None =>
        ReaderT.liftF(Failure(new Exception(s"missing typeConst: $pta")))
      case Some(tc) =>
        for {
          tconst <- typeConstFromProto(tc)
          tparams <- pta.typeParams.toList.traverse(typeParamFromProto)
          rhs <- lookupType(pta.rhs, s"invalid type alias rhs in $pta")
        } yield TypeAlias(tconst.packageName, tconst.name, tparams, rhs)
    }

  def referantToProto[V](
      allDts: Map[(PackageName, TypeName), (DefinedType[Any], Int)],
      allAliases: Map[(PackageName, TypeName), (TypeAlias[Any], Int)],
      r: Referant[V]
  ): Tab[proto.Referant] =
    r match {
      case Referant.Value(t) =>
        typeToProto(t).map { tpeId =>
          proto.Referant(proto.Referant.Referant.Value(tpeId))
        }
      case Referant.DefinedT(dt) =>
        val key = (dt.packageName, dt.name)
        allDts.get(key) match {
          case Some((_, idx)) =>
            tabPure(
              proto.Referant(
                proto.Referant.Referant.DefinedType(
                  proto.DefinedTypeReference(
                    proto.DefinedTypeReference.Value.LocalDefinedTypePtr(
                      idx + 1
                    )
                  )
                )
              )
            )
          case None =>
            // this is a non-local defined type:
            typeConstToProto(dt.toTypeConst).map { case tc =>
              proto.Referant(
                proto.Referant.Referant.DefinedType(
                  proto.DefinedTypeReference(
                    proto.DefinedTypeReference.Value.ImportedDefinedType(tc)
                  )
                )
              )
            }
        }
      case Referant.TypeAliasT(ta) =>
        val key = (ta.packageName, ta.name)
        allAliases.get(key) match {
          case Some((_, idx)) =>
            tabPure(
              proto.Referant(
                proto.Referant.Referant.TypeAlias(
                  proto.TypeAliasReference(
                    proto.TypeAliasReference.Value.LocalTypeAliasPtr(idx + 1)
                  )
                )
              )
            )
          case None =>
            typeConstToProto(ta.toTypeConst).map { tc =>
              proto.Referant(
                proto.Referant.Referant.TypeAlias(
                  proto.TypeAliasReference(
                    proto.TypeAliasReference.Value.ImportedTypeAlias(tc)
                  )
                )
              )
            }
        }
      case Referant.Constructor(dt, cf) =>
        val key = (dt.packageName, dt.name)
        allDts.get(key) match {
          case Some((dtV, dtIdx)) =>
            val cIdx = dtV.constructors.indexWhere(_.name == cf.name)
            if (cIdx >= 0) {
              tabPure(
                proto.Referant(
                  proto.Referant.Referant.Constructor(
                    proto.ConstructorReference(
                      proto.ConstructorReference.Value.LocalConstructor(
                        proto.ConstructorPtr(dtIdx + 1, cIdx + 1)
                      )
                    )
                  )
                )
              )
            } else
              tabFail(
                new Exception(
                  s"missing contructor for type $key, ${cf.name}, with local: $dt"
                )
              )
          case None =>
            (
              getId(dt.packageName.asString),
              getId(dt.name.ident.sourceCodeRepr),
              getId(cf.name.sourceCodeRepr)
            ).mapN { (pid, tid, cid) =>
              proto.Referant(
                proto.Referant.Referant.Constructor(
                  proto.ConstructorReference(
                    proto.ConstructorReference.Value.ImportedConstructor(
                      proto.ImportedConstructor(pid, tid, cid)
                    )
                  )
                )
              )
            }
        }
    }

  def expNameToProto[V](
      allDts: Map[(PackageName, TypeName), (DefinedType[Any], Int)],
      allAliases: Map[(PackageName, TypeName), (TypeAlias[Any], Int)],
      e: ExportedName[Referant[V]]
  ): Tab[proto.ExportedName] = {
    val protoRef: Tab[proto.Referant] =
      referantToProto(allDts, allAliases, e.tag)
    val exKind: Tab[(Int, proto.ExportKind)] = e match {
      case ExportedName.Binding(b, _) =>
        getId(b.sourceCodeRepr).map((_, proto.ExportKind.Binding))
      case ExportedName.TypeName(n, _) =>
        getId(n.asString).map((_, proto.ExportKind.TypeName))
      case ExportedName.Constructor(n, _) =>
        getId(n.asString).map((_, proto.ExportKind.ConstructorName))
    }

    (protoRef, exKind).mapN { case (ref, (idx, k)) =>
      proto.ExportedName(k, idx, Some(ref))
    }
  }

  private def packageDeps(
      strings: Array[String],
      dt: proto.DefinedType
  ): List[String] =
    dt.typeConst match {
      case Some(tc) =>
        strings(tc.packageName - 1) :: Nil
      case None => Nil
    }

  // what package names does this interface depend on?
  private def ifaceDeps(iface: proto.Interface): List[String] = {
    val ary = iface.strings.toArray
    val thisPack = ary(iface.packageName - 1)
    val tableDeps = iface.definedTypes.toList.flatMap(packageDeps(ary, _))
    val exportDeps = PackageSignatures.foreignOwners(iface)
    (tableDeps ::: exportDeps).filterNot(_ == thisPack).distinct.sorted
  }

  // what package names does this full package depend on?
  private def packageDeps(pack: proto.Package): List[String] = {
    val ary = pack.strings.toArray
    val thisPack = ary(pack.packageName - 1)
    val dts = pack.definedTypes.toList.flatMap(packageDeps(ary, _))
    def getImp(imp: proto.Imports): String =
      ary(imp.packageName - 1)
    val imps: List[String] = pack.imports.map(getImp).toList
    (dts ::: imps).distinct.sorted.filterNot(_ == thisPack)
  }

  def interfaceToProto(iface: Package.Interface): Try[proto.Interface] =
    encodeInterface(iface, includeForeignDefinitions = false)

  // A cache also accepts decoded interfaces from library/in-memory callers.
  // Hash the actual types consumed by inference, including re-exported facts.
  private[bosatsu] def encodeInterface(
      iface: Package.Interface,
      includeForeignDefinitions: Boolean
  ): Try[proto.Interface] = {
    val allDts = DefinedType
      .listToMap(iface.exports.flatMap { ex =>
        ex.tag.definedType.filter(dt =>
          includeForeignDefinitions || dt.packageName == iface.name
        )
      })
      .mapWithIndex((dt, idx) => (dt, idx))
    val allAliases = TypeAlias
      .listToMap(iface.exports.flatMap { ex =>
        ex.tag.typeAlias.filter(ta =>
          includeForeignDefinitions || ta.packageName == iface.name
        )
      })
      .mapWithIndex((ta, idx) => (ta, idx))

    val tryProtoDts = allDts
      .traverse { case (dt, _) => definedTypeToProto(dt) }
      .map(_.iterator.map(_._2).toList)
    val tryProtoAliases = allAliases
      .traverse { case (ta, _) => typeAliasToProto(ta) }
      .map(_.iterator.map(_._2).toList)

    val tryExports = iface.exports.traverse { exp =>
      // A table has one row per nominal identity. If a typed caller supplied
      // conflicting copies, that row cannot fingerprint both inference inputs.
      val conflict = includeForeignDefinitions && (exp.tag match {
        case Referant.DefinedT(dt) =>
          !allDts.get((dt.packageName, dt.name)).map(_._1).contains(dt)
        case Referant.TypeAliasT(ta) =>
          !allAliases.get((ta.packageName, ta.name)).map(_._1).contains(ta)
        case Referant.Constructor(dt, cf) =>
          !allDts.get((dt.packageName, dt.name)).map(_._1).contains(dt) ||
          !dt.constructors.find(_.name == cf.name).contains(cf)
        case Referant.Value(_) => false
      })
      if (conflict)
        tabFail(
          CliException.Basic(
            show"conflicting definition in ${iface.name} export ${exp.name}"
          )
        )
      else expNameToProto(allDts, allAliases, exp)
    }

    val packageId = getId(iface.name.asString)

    val last = packageId
      .product(tryProtoDts)
      .product(tryProtoAliases)
      .product(tryExports)

    runTab(last).map { case (serstate, (((nm, dts), tas), exps)) =>
      proto.Interface(
        serstate.strings.inOrder,
        serstate.types.inOrder,
        dts,
        nm,
        exps,
        tas
      )
    }
  }

  private def referantFromProto(
      loadDT: Type.Const => Try[DefinedType[Kind.Arg]],
      loadTA: Type.Const => Try[TypeAlias[Kind.Arg]],
      ref: proto.Referant
  ): DTab[Referant[Kind.Arg]] =
    ref.referant match {
      case proto.Referant.Referant.Value(t) =>
        lookupType(t, s"invalid type in $ref").map(Referant.Value(_))
      case proto.Referant.Referant
            .DefinedType(proto.DefinedTypeReference(dt, _)) =>
        dt match {
          case proto.DefinedTypeReference.Value.LocalDefinedTypePtr(idx) =>
            lookupDts(idx, s"invalid defined type in $ref")
              .map(Referant.DefinedT(_))
          case proto.DefinedTypeReference.Value.ImportedDefinedType(tc) =>
            typeConstFromProto(tc)
              .flatMapF(loadDT)
              .map(Referant.DefinedT(_))
          case proto.DefinedTypeReference.Value.Empty =>
            ReaderT.liftF(Failure(new Exception(s"empty referant found: $ref")))
        }
      case proto.Referant.Referant
            .Constructor(proto.ConstructorReference(consRef, _)) =>
        consRef match {
          case proto.ConstructorReference.Value
                .LocalConstructor(proto.ConstructorPtr(dtIdx, cIdx, _)) =>
            lookupDts(dtIdx, s"invalid defined type in $ref").flatMap { dt =>
              // cIdx is 1 based:
              val fixedIdx = cIdx - 1
              ReaderT.liftF(dt.constructors.get(fixedIdx.toLong) match {
                case None =>
                  Failure(
                    new Exception(s"invalid constructor index: $cIdx in: $dt")
                  )
                case Some(cf) =>
                  Success(Referant.Constructor(dt, cf))
              })
            }
          case proto.ConstructorReference.Value.ImportedConstructor(
                proto.ImportedConstructor(packId, typeId, consId, _)
              ) =>
            (
              lookup(packId, s"imported constructor package in $ref"),
              lookup(typeId, s"imported constructor typename in $ref"),
              lookup(consId, s"imported constructor name in $ref")
            ).tupled
              .flatMapF { case (p, t, c) =>
                for {
                  tc <- typeConstFromStr(p, t, s"in $ref decoding ($p, $t)")
                  dt <- loadDT(tc)
                  cons <- toConstructor(c)
                  idx = dt.constructors.indexWhere(_.name == cons)
                  _ <-
                    if (idx < 0)
                      Failure(
                        new Exception(s"invalid constuctor name: $cons for $dt")
                      )
                    else Success(())
                } yield Referant.Constructor(dt, dt.constructors(idx))
              }
          case proto.ConstructorReference.Value.Empty =>
            ReaderT.liftF(Failure(new Exception(s"empty referant found: $ref")))
        }
      case proto.Referant.Referant
            .TypeAlias(proto.TypeAliasReference(aliasRef, _)) =>
        aliasRef match {
          case proto.TypeAliasReference.Value.LocalTypeAliasPtr(idx) =>
            lookupTypeAlias(idx, s"invalid type alias in $ref")
              .map(Referant.TypeAliasT(_))
          case proto.TypeAliasReference.Value.ImportedTypeAlias(tc) =>
            typeConstFromProto(tc)
              .flatMapF(loadTA)
              .map(Referant.TypeAliasT(_))
          case proto.TypeAliasReference.Value.Empty =>
            ReaderT.liftF(Failure(new Exception(s"empty referant found: $ref")))
        }
      case proto.Referant.Referant.Empty =>
        ReaderT.liftF(Failure(new Exception(s"empty referant found: $ref")))
    }

  private def exportedNameFromProto(
      loadDT: Type.Const => Try[DefinedType[Kind.Arg]],
      loadTA: Type.Const => Try[TypeAlias[Kind.Arg]],
      en: proto.ExportedName
  ): DTab[ExportedName[Referant[Kind.Arg]]] = {
    val tryRef: DTab[Referant[Kind.Arg]] = en.referant match {
      case Some(r) => referantFromProto(loadDT, loadTA, r)
      case None    =>
        ReaderT.liftF(Failure(new Exception(s"missing referant in $en")))
    }

    tryRef
      .product(lookup(en.name, en.toString))
      .flatMapF { case (ref, n) =>
        en.exportKind match {
          case proto.ExportKind.Binding =>
            toBindable(n).map { n =>
              ExportedName.Binding(n, ref)
            }
          case proto.ExportKind.TypeName =>
            toConstructor(n).map { c =>
              ExportedName.TypeName(c, ref)
            }
          case proto.ExportKind.ConstructorName =>
            toConstructor(n).map { c =>
              ExportedName.Constructor(c, ref)
            }
          case proto.ExportKind.Unrecognized(idx) =>
            Failure(new Exception(s"unknown export kind: $idx in $en"))
        }
      }
  }

  /*
   * Builds up a nested scope of DTabs
   */
  sealed private trait Scoped {
    def finish[A](dtab: DTab[A]): DTab[A] =
      this match {
        case Scoped.Prep(d, fn) =>
          d.flatMap(b => dtab.local[DecodeState](ds => fn(ds, b)))
      }
  }
  private object Scoped {
    case class Prep[A](dtab: DTab[A], fn: (DecodeState, A) => DecodeState)
        extends Scoped

    def apply[A](dtab: DTab[A])(fn: (DecodeState, A) => DecodeState): Scoped =
      Prep(dtab, fn)
    def run[A](s: Scoped*)(dtab: DTab[A]): DTab[A] =
      s.foldRight(dtab)(_.finish(_))
  }

  // Every interface and package decoded from an artifact passes through
  // interfaceFromProto0 or packagesFromProto. Lowering rewrites the
  // Bosatsu/Num/Int64 intrinsics by name, so reject a decoded package or
  // interface with that name that differs from the core declarations.
  private def checkInt64Intrinsics[A](
      decoded: A,
      mismatch: Option[Int64Intrinsics.Mismatch]
  ): Try[A] =
    mismatch match {
      case None    => Success(decoded)
      case Some(m) => Failure(CliException.Basic(m.message))
    }

  private[bosatsu] def interfaceFromProto0(
      loadDT: Type.Const => Try[DefinedType[Kind.Arg]],
      loadTA: Type.Const => Try[TypeAlias[Kind.Arg]],
      protoIface: proto.Interface
  ): Try[Package.Interface] = {
    val tab: DTab[Package.Interface] =
      for {
        packageName <- lookup(protoIface.packageName, protoIface.toString)
        pn <- ReaderT.liftF(parsePack(packageName, s"interface: $protoIface"))
        exports <- protoIface.exports.toList.traverse(
          exportedNameFromProto(loadDT, loadTA, _)
        )
        iface = Package(pn, Nil, exports, ())
        view <- ReaderT.liftF(PackageSignatures.checkedView(protoIface, iface))
        checked <- ReaderT.liftF(
          checkInt64Intrinsics(view, Int64Intrinsics.checkInterface(view))
        )
      } yield checked

    // build up the decoding state by decoding the tables in order
    Scoped
      .run(
        Scoped(buildTypes(protoIface.types))(_.withTypes(_)),
        Scoped(protoIface.definedTypes.toVector.traverse(definedTypeFromProto))(
          _.withDefinedTypes(_)
        ),
        Scoped(protoIface.typeAliases.toVector.traverse(typeAliasFromProto))(
          _.withTypeAliases(_)
        )
      )(tab)
      .run(DecodeState.init(protoIface.strings))
  }

  def interfaceFromProto(protoIface: proto.Interface): Try[Package.Interface] =
    interfacesFromProto(proto.Interfaces(protoIface :: Nil)).map(_.head)

  def interfacesToProto[F[_]: Foldable](
      ps: F[Package.Interface]
  ): Try[proto.Interfaces] =
    ps.toList.traverse(interfaceToProto).map { ifs =>
      // sort so we are deterministic
      proto.Interfaces(ifs.sortBy { iface =>
        iface.strings(iface.packageName - 1)
      })
    }

  def interfacesFromProto(ps: proto.Interfaces): Try[List[Package.Interface]] =
    // packagesFromProto can handle just interfaces as well
    packagesFromProto(ps.interfaces, Nil).map(_._1)

  def importedNameToProto(
      allDts: Map[(PackageName, TypeName), (DefinedType[Any], Int)],
      allAliases: Map[(PackageName, TypeName), (TypeAlias[Any], Int)],
      in: ImportedName[NonEmptyList[Referant[Kind.Arg]]]
  ): Tab[proto.ImportedName] = {

    val locName =
      in match {
        case ImportedName.OriginalName(_, _) => None
        case ImportedName.Renamed(_, l, _)   => Some(l)
      }
    for {
      orig <- getId(in.originalName.sourceCodeRepr)
      local <- locName.traverse(ln => getId(ln.sourceCodeRepr))
      refs <- in.tag.toList.traverse(referantToProto(allDts, allAliases, _))
    } yield proto.ImportedName(orig, local.getOrElse(0), refs)
  }

  def importToProto(
      allDts: Map[(PackageName, TypeName), (DefinedType[Any], Int)],
      allAliases: Map[(PackageName, TypeName), (TypeAlias[Any], Int)],
      i: Import[Package.Interface, NonEmptyList[Referant[Kind.Arg]]]
  ): Tab[proto.Imports] =
    for {
      nm <- getId(i.pack.name.asString)
      imps <- i.items.toList.traverse(
        importedNameToProto(allDts, allAliases, _)
      )
    } yield proto.Imports(nm, imps, PackageSignatures.isCanonical(i.pack))

  def letToProto[A: HasRegion](
      l: (Bindable, RecursionKind, TypedExpr[A])
  ): Tab[proto.Let] =
    for {
      nm <- getId(l._1.sourceCodeRepr)
      rec =
        if (l._2.isRecursive) proto.RecursionKind.IsRec
        else proto.RecursionKind.NotRec
      tex <- typedExprToProto(l._3)
    } yield proto.Let(nm, rec, tex)

  def extDefToProto(nm: Bindable, opt: Option[Type]): Tab[proto.ExternalDef] =
    opt match {
      case None => tabFail(new Exception(s"external def: $nm has missing type"))
      case Some(t) =>
        (getId(nm.sourceCodeRepr), typeToProto(t)).mapN(proto.ExternalDef(_, _))
    }

  def packageToProto[A: HasRegion](
      cpack: Package.Typed[A]
  ): Try[proto.Package] = {
    // the Int is in index in the list of definedTypes:
    val allDts
        : SortedMap[(PackageName, TypeName), (DefinedType[Kind.Arg], Int)] =
      cpack.types.definedTypes.mapWithIndex((dt, idx) => (dt, idx))
    val allAliases
        : SortedMap[(PackageName, TypeName), (TypeAlias[Kind.Arg], Int)] =
      cpack.types.typeAliases.mapWithIndex((ta, idx) => (ta, idx))
    val dtVect: Vector[DefinedType[Kind.Arg]] =
      allDts.values.iterator.map(_._1).toVector
    val taVect: Vector[TypeAlias[Kind.Arg]] =
      allAliases.values.iterator.map(_._1).toVector
    val tab =
      for {
        nmId <- getId(cpack.name.asString)
        imps <- cpack.imports.traverse(importToProto(allDts, allAliases, _))
        exps <- cpack.exports.traverse(expNameToProto(allDts, allAliases, _))
        lets <- cpack.lets.traverse(letToProto)
        exdefs <- cpack.externalDefs.traverse { nm =>
          extDefToProto(nm, cpack.types.getValue(cpack.name, nm))
        }
        dts <- dtVect.traverse(definedTypeToProto)
        tas <- taVect.traverse(typeAliasToProto)
      } yield { (ss: SerState) =>
        proto.Package(
          strings = ss.strings.inOrder,
          types = ss.types.inOrder,
          definedTypes = dts,
          patterns = ss.patterns.inOrder,
          expressions = ss.expressions.inOrder,
          packageName = nmId,
          imports = imps,
          exports = exps,
          lets = lets,
          externalDefs = exdefs,
          typeAliases = tas
        )
      }

    runTab(tab).map { case (ss, fn) => fn(ss) }
  }

  def packagesToProto[F[_]: Foldable, A: HasRegion](
      ps: F[Package.Typed[A]]
  ): Try[proto.Packages] =
    // sort so we are deterministic
    ps.toList
      .sortBy(_.name)
      .traverse(packageToProto(_))
      .map { packs =>
        proto.Packages(packs)
      }

  /** Encode one exact source origin for every package, in package order. */
  def sourceOriginsToProto(
      packageNames: List[PackageName],
      origins: SortedMap[PackageName, HashValue[Algo.Sha256]]
  ): Try[List[proto.SourceOrigin]] = Try {
    val members = packageNames.toSet
    if (members.size != packageNames.size)
      throw CliException.Basic(
        "duplicate package member while writing source origins"
      )
    if (members != origins.keySet)
      throw CliException.Basic(
        "source origins do not match implementation package members"
      )
    packageNames.sorted.map { name =>
      proto.SourceOrigin(
        packageName = name.asString,
        sha256 = origins(name).hex
      )
    }
  }

  /** Read optional source origins while checking their syntax and membership.
    * Historical bundles without these records remain valid and return empty.
    */
  def sourceOriginsFromProto(
      bundle: proto.Packages
  ): Try[SortedMap[PackageName, HashValue[Algo.Sha256]]] = Try {
    val members = bundle.packages.iterator.map { pack =>
      val rawName = pname(pack)
      PackageName
        .parse(rawName)
        .getOrElse(
          throw CliException.Basic(
            s"invalid package name '$rawName' in source-origin bundle"
          )
        )
    }.toSet
    val seen = mutable.HashSet.empty[PackageName]
    val origins = bundle.sourceOrigins.iterator.map { origin =>
      val name = PackageName
        .parse(origin.packageName)
        .getOrElse(
          throw CliException.Basic(
            s"invalid source-origin package name '${origin.packageName}'"
          )
        )
      if (!seen.add(name))
        throw CliException.Basic(
          s"duplicate source origin for ${name.asString}"
        )
      if (!members(name))
        throw CliException.Basic(
          s"source origin names nonmember package ${name.asString}"
        )
      val digest = Algo
        .parseHashHex(Algo.sha256Algo)
        .parseAll(origin.sha256)
        .getOrElse(
          throw CliException.Basic(
            s"invalid SHA-256 source origin for ${name.asString}"
          )
        )
      name -> digest
    }.toList
    SortedMap.from(origins)
  }

  private def tryParse[A](p: P[A], str: String): Try[A] =
    p.parseAll(str) match {
      case Right(a)  => Success(a)
      case Left(err) =>
        val message = show"$err"
        Failure(NameParseError(str, message, err))
    }

  def toBindable(str: String): Try[Bindable] =
    tryParse(Identifier.bindableWithSynthetic, str)

  def toIdent(str: String): Try[Identifier] =
    tryParse(Identifier.parserWithSynthetic, str)

  def toConstructor(str: String): Try[Identifier.Constructor] =
    tryParse(Identifier.consParser, str)

  inline def lookupBindable(
      idx: Int,
      inline context: => String
  ): DTab[Bindable] =
    def run(decodeState: DecodeState): Try[Bindable] =
      decodeState.getString(idx - 1) match {
        case Some(value) => toBindable(value)
        case None => Failure(new Exception(s"invalid index: $idx in $context"))
      }

    ReaderT[Try, DecodeState, Bindable](run)

  inline def lookupIdentifier(
      idx: Int,
      inline context: => String
  ): DTab[Identifier] =
    def run(decodeState: DecodeState): Try[Identifier] =
      decodeState.getString(idx - 1) match {
        case Some(value) => toIdent(value)
        case None => Failure(new Exception(s"invalid index: $idx in $context"))
      }

    ReaderT[Try, DecodeState, Identifier](run)

  def importedNameFromProto(
      loadDT: Type.Const => Try[DefinedType[Kind.Arg]],
      loadTA: Type.Const => Try[TypeAlias[Kind.Arg]],
      iname: proto.ImportedName
  ): DTab[ImportedName[NonEmptyList[Referant[Kind.Arg]]]] = {
    def build[A](orig: Identifier, ref: A): DTab[ImportedName[A]] =
      if (iname.localName == 0) {
        ReaderT.pure(ImportedName.OriginalName(originalName = orig, ref))
      } else {
        lookupIdentifier(iname.localName, iname.toString)
          .map(ImportedName.Renamed(originalName = orig, _, ref))
      }

    NonEmptyList.fromList(iname.referant.toList) match {
      case None =>
        ReaderT.liftF(
          Failure(new Exception(s"expected at least one imported name: $iname"))
        )
      case Some(refs) =>
        for {
          orig <- lookupIdentifier(iname.originalName, iname.toString)
          rs <- refs.traverse(referantFromProto(loadDT, loadTA, _))
          in <- build(orig, rs)
        } yield in
    }
  }

  def importsFromProto(
      imp: proto.Imports,
      lookupIface: PackageName => Try[Package.Interface],
      loadDT: Type.Const => Try[DefinedType[Kind.Arg]],
      loadTA: Type.Const => Try[TypeAlias[Kind.Arg]]
  ): DTab[Import[Package.Interface, NonEmptyList[Referant[Kind.Arg]]]] =
    NonEmptyList.fromList(imp.names.toList) match {
      case None =>
        ReaderT.liftF(
          Failure(new Exception(s"expected non-empty import names in: $imp"))
        )
      case Some(nei) =>
        for {
          pnameStr <- lookup(imp.packageName, imp.toString)
          pname <- ReaderT.liftF(parsePack(pnameStr, imp.toString))
          iface <- ReaderT.liftF(lookupIface(pname))
          inames <- nei.traverse(importedNameFromProto(loadDT, loadTA, _))
        } yield Import(iface, inames)
    }

  def letsFromProto(
      let: proto.Let
  ): DTab[(Bindable, RecursionKind, TypedExpr[Region])] =
    (
      lookupBindable(let.name, let.toString),
      ReaderT.liftF(recursionKindFromProto(let.rec, let.toString)): DTab[
        RecursionKind
      ],
      lookupExpr(let.expr, let.toString)
    ).tupled

  def externalDefsFromProto(ed: proto.ExternalDef): DTab[(Bindable, Type)] =
    (
      lookupBindable(ed.name, ed.toString),
      lookupType(ed.typeOf, ed.toString)
    ).tupled

  def buildProgram(
      pack: PackageName,
      lets: List[(Bindable, RecursionKind, TypedExpr[Region])],
      exts: List[(Bindable, Type)]
  ): DTab[Program[TypeEnv[Kind.Arg], TypedExpr[Region], Unit]] =
    ReaderT
      .ask[Try, DecodeState]
      .map { ds =>
        // this adds all the types and contructors
        // from the given defined types
        val te0: TypeEnv[Kind.Arg] =
          TypeEnv.fromDefinitionsAndAliases(
            ds.getDefinedTypes,
            ds.getTypeAliases
          )
        // we need to also add all the external defs
        val te = exts.foldLeft(te0) { case (te, (b, t)) =>
          te.addExternalValue(pack, b, t)
        }
        Program(te, lets, exts.map(_._1), ())
      }

  def iname(p: proto.Interface): String =
    p.strings
      .lift(p.packageName - 1)
      .getOrElse("_unknown_" + p.packageName.toString)

  def pname(p: proto.Package): String =
    p.strings
      .lift(p.packageName - 1)
      .getOrElse("_unknown_" + p.packageName.toString)

  def packagesFromProto(
      ifaces: Iterable[proto.Interface],
      packs: Iterable[proto.Package],
      dependencyIfaces: Iterable[Package.Interface] = Nil
  ): Try[(List[Package.Interface], List[Package.Compiled])] = {

    type Node = Either[proto.Interface, proto.Package]
    type Loaded =
      Either[(Package.Interface, TypeEnv[Kind.Arg]), Package.Compiled]
    def nodeName(n: Node): String =
      n match {
        case Left(i)  => iname(i)
        case Right(p) => pname(p)
      }

    implicit val ordNode: Ordering[Node] =
      new Ordering[Node] {
        def compare(l: Node, r: Node) =
          (l, r) match {
            case (Left(_), Right(_)) => -1
            case (Right(_), Left(_)) => 1
            case (nl, nr)            => nodeName(nl).compareTo(nodeName(nr))
          }
      }

    val ifaceNodes: List[Node] = ifaces.iterator
      .map(i => Left(PackageSignatures.symbolicReferences(i)))
      .toList
    val packNodes: List[Node] = packs.map(Right(_)).toList
    val nodesByName: Map[String, List[Node]] =
      (ifaceNodes ::: packNodes).groupBy(nodeName)

    val dupNames: List[String] =
      nodesByName.iterator
        .collect {
          case (name, ns)
              if ns.count(_.isLeft) > 1 || ns.count(_.isRight) > 1 =>
            name
        }
        .toList
        .sorted

    val ifacePackMap
        : Map[String, (Option[proto.Interface], Option[proto.Package])] =
      nodesByName.iterator.map { case (name, ns) =>
        val pack = ns.collectFirst { case Right(p) => p }
        val iface = ns.collectFirst { case Left(i) => i }
        (name, (iface, pack))
      }.toMap

    val nodeMap: Map[String, Node] =
      ifacePackMap.iterator.map { case (name, (iface, pack)) =>
        val node = pack.map(Right(_)).orElse(iface.map(Left(_))).get
        (name, node)
      }.toMap
    val nodes: List[Node] = nodeMap.values.toList
    val depIfaceMap: Map[String, List[Package.Interface]] =
      dependencyIfaces.toList.groupBy(_.name.asString)
    val depIfaceDupNames: List[String] =
      depIfaceMap.iterator
        .collect { case (name, _ :: _ :: _) => name }
        .toList
        .sorted
    val depIfaceByName: Map[String, Package.Interface] =
      depIfaceMap.iterator.map { case (name, ifaces) =>
        (name, ifaces.head)
      }.toMap

    def getNodes(n: String, parent: Node): List[Node] =
      nodeMap.get(n) match {
        case Some(node)                                   => node :: Nil
        case None if n == PackageName.PredefName.asString =>
          // we can load the predef below
          Nil
        case None if depIfaceByName.contains(n) =>
          // dependencies can point to external packages not included in this proto blob
          Nil
        case None =>
          throw CliException.Basic(
            s"missing package $n required by ${nodeName(parent)}"
          )
      }

    // we only call this when we have done validation
    // so, the unsafe calls inside are checked before we call
    def dependsOn(n: Node): List[Node] =
      n match {
        case Left(i)  => ifaceDeps(i).flatMap(dep => getNodes(dep, n))
        case Right(p) =>
          // When both artifacts exist, loading the node also checks its interface.
          val paired = ifacePackMap(pname(p))._1.toList.flatMap(ifaceDeps)
          (packageDeps(p) ::: paired).distinct.flatMap(dep => getNodes(dep, n))
      }

    if (dupNames.nonEmpty) {
      Failure(
        CliException.Basic(
          "duplicate package names: " + dupNames.mkString(", ")
        )
      )
    } else if (depIfaceDupNames.nonEmpty) {
      Failure(
        CliException.Basic(
          "duplicate dependency interface package names: " +
            depIfaceDupNames.mkString(", ")
        )
      )
    } else {
      Try(graph.Toposort.sort(nodes)(dependsOn)).flatMap { sorted =>
        if (sorted.isFailure) {
          val loopStr =
            sorted.loopNodes
              .map {
                case Left(i)  => "interface: " + iname(i)
                case Right(p) => "compiled: " + pname(p)
              }
              .mkString(", ")
          Failure(new Exception(s"circular dependencies in packages: $loopStr"))
        } else {
          def makeLoadDT(
              load: String => Try[Loaded]
          ): Type.Const => Try[DefinedType[Kind.Arg]] = {
            case tc @ Type.Const.Defined(p, _) =>
              val res = load(p.asString).map {
                case Left((_, dt)) =>
                  dt.toDefinedType(tc)
                case Right(comp) =>
                  comp.types.toDefinedType(tc)
              }

              res.flatMap {
                case None =>
                  Failure(new Exception(s"unknown type $tc not present"))
                case Some(dt) => Success(dt)
              }
          }

          def makeLoadTA(
              load: String => Try[Loaded]
          ): Type.Const => Try[TypeAlias[Kind.Arg]] = {
            case tc @ Type.Const.Defined(p, _) =>
              val res = load(p.asString).map {
                case Left((_, dt)) =>
                  dt.toTypeAlias(tc)
                case Right(comp) =>
                  comp.types.toTypeAlias(tc)
              }

              res.flatMap {
                case None =>
                  Failure(new Exception(s"unknown type alias $tc not present"))
                case Some(ta) => Success(ta)
              }
          }

          /*
           * We know we have a dag now, so we can just go through
           * loading them.
           *
           * We will need a list of these an memoize loading them all
           */

          val publicImports = mutable.Map.empty[PackageName, Package.Interface]
          val compiledExports =
            mutable.Map.empty[PackageName, TypeEnv[Kind.Arg]]

          def decodeInterface(
              iface: proto.Interface,
              load: String => Try[Loaded]
          ): Try[Package.Interface] =
            PackageSignatures.decode(
              iface,
              pn =>
                load(pn.asString).map {
                  case Left((_, types)) => types
                  // Read only exported names. The legacy interface codec retains
                  // their original definitions even when the owner is a full package.
                  case Right(pack) =>
                    compiledExports.getOrElseUpdate(
                      pn,
                      ExportedName.typeEnvFromExports(pn, pack.exports)
                    )
                }
            )

          def packFromProtoUncached(
              pack: proto.Package,
              load: String => Try[Loaded]
          ): Try[Package.Compiled] = {
            def loadIface(p: PackageName): Try[Package.Interface] =
              load(p.asString).map(_.fold(_._1, Package.interfaceOf(_)))

            def loadPublic(p: PackageName): Try[Package.Interface] =
              publicImports.get(p) match {
                case Some(iface) => Success(iface)
                case None        =>
                  loadIface(p).map { raw =>
                    val iface = PackageSignatures.canonical(raw)
                    publicImports.update(p, iface)
                    iface
                  }
              }

            val loadDT = makeLoadDT(load)
            val loadTA = makeLoadTA(load)

            val tab: DTab[Package.Compiled] =
              for {
                packageNameStr <- lookup(pack.packageName, pack.toString)
                packageName <- ReaderT.liftF(
                  parsePack(packageNameStr, pack.toString)
                )
                imps <- pack.imports.toList.traverse { imp =>
                  importsFromProto(
                    imp,
                    if (imp.canonicalInterface) loadPublic else loadIface,
                    loadDT,
                    loadTA
                  )
                }
                impMap <- ReaderT.liftF(
                  ImportMap.fromImports(imps)((_, _) =>
                    ImportMap.Unify.Error
                  ) match {
                    case (Nil, im) => Success(im)
                    case (nel, _)  =>
                      Failure(
                        new Exception(s"duplicated imports in package: $nel")
                      )
                  }
                )
                exps <- pack.exports.toList.traverse(
                  exportedNameFromProto(loadDT, loadTA, _)
                )
                lets <- pack.lets.toList.traverse(letsFromProto)
                eds <- pack.externalDefs.toList.traverse(externalDefsFromProto)
                prog <- buildProgram(packageName, lets, eds)
              } yield Package(packageName, imps, exps, (prog, impMap))

            // build up the decoding state by decoding the tables in order
            val tab1 = Scoped.run(
              Scoped(buildTypes(pack.types))(_.withTypes(_)),
              Scoped(pack.definedTypes.toVector.traverse(definedTypeFromProto))(
                _.withDefinedTypes(_)
              ),
              Scoped(pack.typeAliases.toVector.traverse(typeAliasFromProto))(
                _.withTypeAliases(_)
              ),
              Scoped(buildPatterns(pack.patterns))(_.withPatterns(_)),
              Scoped(buildExprs(pack.expressions))(_.withExprs(_))
            )(tab)

            tab1
              .run(DecodeState.init(pack.strings))
              .flatMap(decoded =>
                checkInt64Intrinsics(
                  decoded,
                  Int64Intrinsics.checkPackage(decoded)
                )
              )
          }

          lazy val predefIface = {
            val iface = Package.interfaceOf(PackageMap.predefCompiled)
            (iface, ExportedName.typeEnvFromExports(iface.name, iface.exports))
          }

          val load: String => Try[Loaded] =
            Memoize.memoizeDagHashed[String, Try[Loaded]] { (pack, rec) =>
              ifacePackMap.get(pack) match {
                case Some((Some(iface), Some(p))) =>
                  val ifaceRes = decodeInterface(iface, rec)
                  packFromProtoUncached(p, rec).flatMap { pack0 =>
                    ifaceRes.flatMap { iface0 =>
                      val derived = PackageSignatures.viewOf(
                        iface,
                        Package.interfaceOf(pack0)
                      )
                      if (iface0.equals(derived)) Success(Right(pack0))
                      else
                        Failure(
                          CliException.Basic(
                            s"interface mismatch for ${pname(p)}: exported interface does not match compiled package"
                          )
                        )
                    }
                  }
                case Some((Some(iface), None)) =>
                  decodeInterface(iface, rec)
                    .map { iface =>
                      Left(
                        (
                          iface,
                          ExportedName.typeEnvFromExports(
                            iface.name,
                            iface.exports
                          )
                        )
                      )
                    }
                case Some((None, Some(p))) =>
                  packFromProtoUncached(p, rec)
                    .map(Right(_))
                case Some((None, None)) =>
                  Failure(
                    new Exception(
                      s"missing interface or compiled: $pack"
                    )
                  )
                case None =>
                  depIfaceByName.get(pack) match {
                    case Some(iface) =>
                      Success(
                        Left(
                          (
                            iface,
                            ExportedName.typeEnvFromExports(
                              iface.name,
                              iface.exports
                            )
                          )
                        )
                      )
                    // Cache decoding must use the exact Predef view from its
                    // key, including when the caller supplies a custom Predef.
                    case None if pack == PackageName.PredefName.asString =>
                      Success(Left(predefIface))
                    case None =>
                      Failure(
                        new Exception(
                          s"missing interface or compiled: $pack"
                        )
                      )
                  }
              }
            }

          val deserPack: proto.Package => Try[Package.Compiled] = { p =>
            load(pname(p)).flatMap {
              case Left((iface, _)) =>
                Failure(
                  new Exception(
                    s"expected compiled for ${iface.name.asString}, found interface"
                  )
                )
              case Right(pack) => Success(pack)
            }
          }
          val deserIface: proto.Interface => Try[Package.Interface] = { p =>
            load(iname(p)).map {
              case Left((iface, _)) => iface
              case Right(pack)      =>
                PackageSignatures.viewOf(p, Package.interfaceOf(pack))
            }
          }

          // Populate the memo in dependency order. Asking for a root first
          // would recursively decode its entire chain on the JVM stack.
          sorted.layers.toList
            .traverse_(_.traverse_(n => load(nodeName(n))))
            .flatMap { _ =>
              (
                ifaces.toList.traverse(deserIface),
                packs.toList.traverse(deserPack)
              ).tupled
            }
        }
      }
    }
  }

  /** Decode package bundles that carry no external scoped-provider context.
    * Inspect the whole bundle before extracting package records so a scoped
    * compile result cannot be silently rebound through the name-indexed codec.
    */
  private[bosatsu] def packagesFromProtoBundles(
      bundles: Iterable[proto.Packages],
      ifaces: Iterable[proto.Interface]
  ): Try[(List[Package.Interface], List[Package.Compiled])] = {
    val bundleList = bundles.toList
    validateStandalonePackageBundles(bundleList).flatMap { _ =>
      val packages = bundleList.flatMap(_.packages)
      val scoped = bundleList.exists(usesCompilerPredef)
      val predef = PackageName.PredefName.asString
      if (
        scoped && (packages
          .exists(pname(_) == predef) || ifaces.exists(iname(_) == predef))
      )
        Failure(
          CliException.Basic(
            "scoped package bundle requires compiler Predef; explicit Bosatsu/Predef supplied"
          )
        )
      else packagesFromProto(ifaces, packages)
    }
  }

  private[bosatsu] def usesCompilerPredef(bundle: proto.Packages): Boolean =
    bundle.buildRequirements.exists(_.scopedVersion == 1)

  /** The bundle's packages by name. A scoped bundle has one record per name. */
  private def scopedBundlePackages(
      bundle: proto.Packages
  ): List[(PackageName, proto.Package)] = {
    val packages = bundle.packages.toList.map { pack =>
      val rawName = pname(pack)
      PackageName
        .parse(rawName)
        .getOrElse(
          throw CliException.Basic(
            s"invalid package name '$rawName' in scoped bundle"
          )
        ) -> pack
    }
    val names = packages.map(_._1)
    if (names.distinct.size != names.size)
      throw CliException.Basic("duplicate package member in scoped bundle")
    packages
  }

  /** The package names a wire package imports, in declaration order. */
  private def wireImportNames(
      pack: proto.Package,
      member: PackageName
  ): List[PackageName] =
    pack.imports.iterator.map { imported =>
      pack.strings
        .lift(imported.packageName - 1)
        .flatMap(PackageName.parse)
        .getOrElse(
          throw CliException.Basic(
            s"invalid import package name in ${member.asString}"
          )
        )
    }.toList

  private def scopedRequirements(
      raw: proto.BuildRequirements
  ): Try[List[PackageSignatures.MemberRequirements]] =
    PackageSignatures.parseBuildRequirements(raw).flatMap {
      case PackageSignatures.ParsedBuildRequirements.Scoped(members) =>
        Success(members)
      case PackageSignatures.ParsedBuildRequirements.Legacy(_) =>
        Failure(
          CliException
            .Basic("scoped package decoding requires scoped build requirements")
        )
    }

  /** Validate metadata before a reader without a checked scope map uses the
    * legacy package-name decoder. Local member bindings are safe because the
    * entire owning bundle is present; library owners need the scoped decoder.
    */
  private[bosatsu] def validateStandalonePackageBundles(
      bundles: Iterable[proto.Packages]
  ): Try[Unit] = Try {
    import PackageBindings.Scope

    bundles.foreach { bundle =>
      // Legacy requirements keep their existing reader-specific diagnostics
      // and checks. This guard owns the new scoped format that raw readers
      // could otherwise erase before a provider-context check.
      bundle.buildRequirements
        .filter(r => r.scopedVersion != 0 || r.members.nonEmpty)
        .foreach { rawRequirements =>
          val members = scopedRequirements(rawRequirements).get
          val packagePairs = scopedBundlePackages(bundle)
          val packageSet = packagePairs.iterator.map(_._1).toSet
          val requirementSet = members.iterator.map(_.member).toSet
          if (packageSet != requirementSet)
            throw CliException.Basic(
              "member requirements do not match packages in scoped bundle"
            )

          val packageByName = packagePairs.toMap
          members.foreach { member =>
            member.bindings.foreach { binding =>
              binding.owner.scope match {
                case Scope.Library(_) =>
                  throw CliException.Basic(
                    s"scoped package bundle requires unavailable imported provider context for ${binding.packageName.asString}"
                  )
                case Scope.Local(_) =>
                  throw CliException.Basic(
                    s"scoped package bundle requires unavailable local signature context for ${binding.packageName.asString}"
                  )
                case _ => ()
              }
            }

            val direct = member.bindings.iterator.collect {
              case binding if binding.referrer == Scope.Member(member.member) =>
                binding.packageName
            }.toSet
            wireImportNames(packageByName(member.member), member.member)
              .foreach { importedName =>
                if (!importedName.isPredef && !direct(importedName))
                  throw CliException.Basic(
                    s"missing scoped import binding for ${importedName.asString} in ${member.member.asString}"
                  )
              }
          }
        }
    }
  }

  /** A compiled member decoded with the exact checked owners recorded for it.
    * Its context remains attached so consumers cannot accidentally merge
    * members whose same-named imports came from different providers.
    */
  final private[bosatsu] case class ScopedDecodedMember[Path](
      pack: Package.Compiled,
      context: List[PackageBindings.CheckedBinding[Path]]
  )

  /** Decode a scoped compile-packages bundle one source member at a time. The
    * legacy decoder remains name-indexed; using it once per member lets it keep
    * its established validation while ensuring each invocation sees only that
    * member's checked interfaces and already-decoded source providers.
    */
  private[bosatsu] def packagesFromProtoScoped[Path](
      bundle: proto.Packages,
      checked: PackageBindings.CheckedScopeMap[Path],
      ownerInterfaces: Map[PackageBindings.PackageOwner, Package.Interface]
  ): Try[List[ScopedDecodedMember[Path]]] = Try {
    import PackageBindings.{BindingKey, Scope}

    val requirements = bundle.buildRequirements.getOrElse(
      throw CliException.Basic(
        "scoped package decoding requires build requirements"
      )
    )
    val memberRequirements = scopedRequirements(requirements).get

    val requirementNames = memberRequirements.map(_.member)
    if (requirementNames.exists(_.isPredef))
      throw CliException.Basic(
        "scoped package bundle requires compiler Predef; explicit Bosatsu/Predef supplied"
      )
    val requirementSet = requirementNames.toSet
    if (checked.scopeMap.members.toSet != requirementSet)
      throw CliException.Basic(
        "checked scope-map members do not match bundle member requirements"
      )

    val packages = scopedBundlePackages(bundle)
    val packageNames = packages.map(_._1)
    if (packageNames.toSet != requirementSet) {
      val missing = requirementSet.diff(packageNames.toSet).toList.sorted
      val extra = packageNames.toSet.diff(requirementSet).toList.sorted
      throw CliException.Basic(
        s"bundle member requirements do not match packages (missing: ${missing.map(_.asString).mkString(", ")}; " +
          s"unrecorded: ${extra.map(_.asString).mkString(", ")})"
      )
    }

    val requirementByMember =
      memberRequirements.iterator.map(r => r.member -> r).toMap
    val packageByMember = packages.toMap
    val importsByMember = packages.iterator.map { case (member, wire) =>
      member -> wireImportNames(wire, member)
    }.toMap
    // The artifact carries a snapshot of the checked choices. Compare owner
    // identities as well as interface bytes so identical signatures cannot
    // make a provider switch invisible. Each owner's digest is computed once.
    val ownerDigests =
      mutable.TreeMap.empty[PackageBindings.PackageOwner, String](using
        PackageBindings.packageOwnerOrdering
      )
    memberRequirements.foreach { requirements =>
      requirements.bindings.foreach { recorded =>
        val key = BindingKey(recorded.referrer, recorded.packageName)
        val actual = checked.bindings.getOrElse(
          key,
          throw CliException.Basic(
            s"missing checked context for ${recorded.packageName.asString} in ${requirements.member.asString}"
          )
        )
        if (!PackageBindings.samePackageOwner(actual.owner, recorded.owner))
          throw CliException.Basic(
            s"provider changed for ${recorded.packageName.asString} in ${requirements.member.asString}"
          )
      }

      // parseBuildRequirements guarantees one owner per package and one
      // digest for each library or local signature owner.
      val externalOwners = requirements.bindings.iterator
        .map(_.owner)
        .filter { owner =>
          owner.scope match {
            case Scope.Library(_) | Scope.Local(_) => true
            case _                                 => false
          }
        }
        .map(owner => owner.packageName -> owner)
        .toMap
      requirements.interfaces.foreach { requirement =>
        val exactOwner = externalOwners(requirement.packageName)
        val iface = ownerInterfaces.getOrElse(
          exactOwner,
          throw CliException.Basic(
            s"missing interface context for ${exactOwner.scope.show}:${exactOwner.packageName.asString}"
          )
        )
        if (iface.name != exactOwner.packageName)
          throw CliException.Basic(
            s"interface context for ${exactOwner.packageName.asString} contains ${iface.name.asString}"
          )
        val actualDigest = ownerDigests.getOrElseUpdate(
          exactOwner,
          PackageSignatures.interfaceDigest(iface).get.blake3
        )
        if (actualDigest != requirement.blake3)
          throw CliException.Basic(
            s"stale public interface for ${exactOwner.packageName.asString}: " +
              s"expected ${requirement.blake3}, found $actualDigest"
          )
      }
    }

    val dependencies = memberRequirements.iterator.map { requirements =>
      val sources = requirements.bindings.iterator
        .map(_.owner.scope)
        .collect { case Scope.Member(source) => source }
        .toList
        .distinct
        .sorted
      requirements.member -> sources
    }.toMap
    val sourceOrder = Toposort.sort(requirementNames)(dependencies)
    val orderedMembers = sourceOrder.toSuccess
      .getOrElse {
        throw CliException.Basic(
          s"circular source bindings in scoped bundle: ${sourceOrder.loopNodes.map(_.asString).mkString(", ")}"
        )
      }
      .iterator
      .flatMap(_.toList)
      .toList

    // Topological order and parseBuildRequirements guarantee that every
    // source owner is a bundle member decoded before its consumers.
    val decoded =
      mutable.Map.empty[PackageName, (Package.Compiled, Package.Interface)]
    orderedMembers.foreach { member =>
      val selected = requirementByMember(member)
      val directBindings =
        selected.bindings.filter(_.referrer == Scope.Member(member))
      val directNames = directBindings.map(_.packageName).toSet
      val wire = packageByMember(member)
      val missingImports = importsByMember(member)
        .filterNot(name => name.isPredef || directNames(name))
        .distinct
        .sorted
      if (missingImports.nonEmpty)
        throw CliException.Basic(
          s"missing member bindings in ${member.asString}: ${missingImports.map(_.asString).mkString(", ")}"
        )

      val dependencyInterfaces = selected.bindings
        .map { binding =>
          val owner = binding.owner
          owner.scope match {
            case Scope.Member(source) => decoded(source)._2
            // The digest check above has already authenticated every external owner.
            case Scope.Library(_) | Scope.Local(_) => ownerInterfaces(owner)
            case Scope.Predef                      => PackageSignatures.predef
          }
        }
        .distinctBy(_.name)
      val decodedMember =
        packagesFromProto(Nil, List(wire), dependencyInterfaces).get._2 match {
          case pack :: Nil => pack
          case packs       =>
            throw CliException.Basic(
              s"expected one decoded package for ${member.asString}, found ${packs.size}"
            )
        }
      decoded.update(
        member,
        decodedMember -> Package.interfaceOf(decodedMember)
      )
    }

    // Derive closure roots from the decoded member itself. The serialized
    // binding records are checked against the result, but never define which
    // imports and public exposures must be present.
    val memberExposures = orderedMembers.iterator.map { member =>
      member -> Some(decoded(member)._2.exposedDepPackages)
    }.toMap
    val closureRequirements = memberRequirements.map { requirements =>
      requirements.member -> importsByMember(requirements.member).distinct
    }
    val closures = PackageBindings
      .resolveMemberClosures(
        closureRequirements,
        checked,
        memberExposures,
        builtinPredef = true,
        localPackages = requirementSet,
        requiredExposures =
          memberExposures.iterator.map { case (member, exposures) =>
            member -> exposures.getOrElse(Nil)
          }.toMap
      )
      .fold(message => throw CliException.Basic(message), identity)

    memberRequirements.foreach { requirements =>
      val member = requirements.member
      // Each recorded key was already compared to the exact owner in checked.
      // Closure resolution reads that same map and only adds witness routes.
      val expected = SortedSet.from(
        requirements.bindings.map(b => BindingKey(b.referrer, b.packageName))
      )(using
        PackageBindings.bindingKeyOrdering
      )
      val resolved = closures(member).bindings
      resolved.keysIterator.find(key => !expected(key)).foreach { key =>
        throw CliException.Basic(
          s"missing selected exposure binding for ${key.requiredPackage.asString} in ${member.asString}"
        )
      }
      val extra = expected.iterator.filterNot(resolved.contains).toList
      if (extra.nonEmpty)
        throw CliException.Basic(
          s"unreachable scoped bindings in ${member.asString}: ${extra
              .map { key =>
                s"${key.referrer.show} -> ${key.requiredPackage.asString}"
              }
              .mkString(", ")}"
        )
    }

    memberRequirements.map { requirements =>
      val context = closures(requirements.member).bindings.valuesIterator.toList
      ScopedDecodedMember(decoded(requirements.member)._1, context)
    }
  }
}
