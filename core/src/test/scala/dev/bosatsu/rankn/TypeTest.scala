package dev.bosatsu.rankn

import cats.data.NonEmptyList
import cats.syntax.all._
import dev.bosatsu.MonadGen.genMonad
import dev.bosatsu.{Kind, PackageName, Platform, Region, TypeName, TypedExpr, Variance}
import dev.bosatsu.hashing.{Algo, Hashable}
import org.scalacheck.Gen
import org.scalacheck.Prop
import org.scalacheck.Prop.forAll
import scala.collection.immutable.SortedSet

class TypeTest extends munit.ScalaCheckSuite {
  import NTypeGen.shrinkType

  override def scalaCheckTestParameters =
    // PropertyCheckConfiguration(minSuccessful = 5000)
    super.scalaCheckTestParameters.withMinSuccessfulTests(
      if (Platform.isScalaJvm) 1000 else 200
    )
  // PropertyCheckConfiguration(minSuccessful = 5)

  def parse(s: String): Type =
    Type.fullyResolvedParser.parseAll(s) match {
      case Right(t)  => t
      case Left(err) =>
        sys.error(
          s"failed to parse: <$s> at ${s.drop(err.failedAtOffset)}\n\n$err"
        )
    }

  private val emptyRegion: Region = Region(0, 0)

  private val subtypeKinds: Map[Type.Const.Defined, Kind] =
    Type.builtInKinds + (Type.OptionType.tpe.toDefined -> Kind(Kind.Type.co))

  private def isSubtypeWithKinds(
      left: Type,
      right: Type,
      kinds: Map[Type.Const.Defined, Kind]
  ): Boolean =
    Infer
      .substitutionCheck(left, right, emptyRegion, emptyRegion)
      .runFully(Map.empty, Map.empty, kinds)
      .isRight

  private def isSubtype(left: Type, right: Type): Boolean =
    isSubtypeWithKinds(left, right, subtypeKinds)

  @annotation.tailrec
  private def requiredArgKinds(
      from: Kind,
      to: Kind,
      accRev: List[Kind] = Nil
  ): Option[List[Kind]] =
    if (from == to) Some(accRev.reverse)
    else {
      from match {
        case Kind.Cons(Kind.Arg(_, argKind), next) =>
          requiredArgKinds(next, to, argKind :: accRev)
        case Kind.Type =>
          None
      }
    }

  private def oneOfGenerators[A](values: Vector[Gen[A]]): Option[Gen[A]] =
    NonEmptyList.fromList(values.toList).map(nel =>
      Gen.oneOf(nel.toList).flatMap(identity)
    )

  private val genKindArgForTypeEnv: Gen[Kind.Arg] =
    Gen.oneOf(Kind.Type.co, Kind.Type.in, Kind.Type.contra, Kind.Type.phantom)

  private val envTypeParamPool: Vector[Type.Var.Bound] =
    Vector("x", "y", "z", "t", "u", "v").map(Type.Var.Bound(_))

  private val genKindedTypeEnv: Gen[TypeEnv[Kind.Arg]] =
    for {
      pn <- NTypeGen.packageNameGen
      dtCount <- Gen.choose(0, 3)
      typeNames <- Gen.listOfN(dtCount, NTypeGen.typeNameGen).map(_.distinct)
      dts <- typeNames.traverse { typeName =>
        for {
          paramCount <- Gen.choose(0, 2)
          paramNames <- Gen.pick(paramCount, envTypeParamPool).map(_.toList)
          paramKinds <- Gen.listOfN(paramCount, genKindArgForTypeEnv)
        } yield DefinedType(pn, typeName, paramNames.zip(paramKinds), Nil)
      }
    } yield TypeEnv.fromDefinitions(dts)

  private def genWellKindedType(
      goal: Kind,
      kinds: Map[Type.Const.Defined, Kind],
      localVars: List[(Type.Var.Bound, Kind)],
      depth: Int
  ): Gen[Type] = {
    val vars = localVars.map { case (b, k) => (Type.TyVar(b): Type, k) }
    val cons = kinds.iterator.map { case (d, k) => (Type.TyConst(d): Type, k) }
    val atoms: Vector[(Type, Kind)] = (vars.iterator ++ cons).toVector.distinct

    def loop(kind: Kind, d: Int): Option[Gen[Type]] = {
      val cands = atoms.flatMap { case (head, hk) =>
        requiredArgKinds(hk, kind).flatMap {
          case Nil =>
            Some(Gen.const(head))
          case _ if d <= 0 =>
            None
          case needed =>
            needed.traverse(loop(_, d - 1)).map { argGens =>
              argGens
                .foldRight(Gen.const(List.empty[Type])) { (g, acc) =>
                  g.flatMap(a => acc.map(a :: _))
                }
                .map(args => Type.applyAll(head, args))
            }
        }
      }

      oneOfGenerators(cands)
    }

    loop(goal, depth).getOrElse(Gen.const(Type.IntType))
  }

  private val quantifierHoistFunction = Type.Var.Bound("f")
  private val quantifierHoistFunctionKind = Kind(Kind.Type.co)

  private val genNestedCovariantHoistBody: Gen[Type] =
    Gen.choose(1, 8).flatMap { depth =>
      Gen.listOfN(depth - 1, Gen.oneOf(true, false)).map { extraExistentials =>
        val a = Type.Var.Bound("a")
        val u = Type.Var.Bound("u")
        val base = Type.exists(
          List(u -> Kind.Type),
          Type.forAll(List(a -> Kind.Type), Type.TyVar(a))
        )

        (0 until depth).foldLeft(base) { (arg, index) =>
          val applied = Type.apply1(Type.TyVar(quantifierHoistFunction), arg)
          if (extraExistentials.lift(index).contains(true)) {
            Type.exists(
              List(Type.Var.Bound(s"unused$index") -> Kind.Type),
              applied
            )
          } else applied
        }
      }
    }

  private val fromVarPool: Vector[Type.Var.Bound] =
    Vector("a", "b", "c", "d").map(Type.Var.Bound(_))
  private val rightVarPool: Vector[Type.Var.Bound] =
    Vector("u", "v", "w").map(Type.Var.Bound(_))

  private val genInstantiateLawCase
      : Gen[(Type.ForAll, Type, Map[Type.Const.Defined, Kind])] =
    for {
      typeEnv <- genKindedTypeEnv
      allKinds = Type.builtInKinds ++ typeEnv.toKindMap
      // Keep constructor arities small so generated terms remain fast.
      kinds = allKinds.filter { case (_, kind) =>
        requiredArgKinds(kind, Kind.Type).exists(_.length <= 2)
      }
      fromCount <- Gen.choose(1, 3)
      fromBs <- Gen.pick(fromCount, fromVarPool).map(_.toList)
      fromVars = fromBs.map(_ -> Kind.Type)
      fromBody0 <- genWellKindedType(Kind.Type, kinds, fromVars, depth = 2)
      freeInFrom = Type.freeBoundTyVars(fromBody0 :: Nil).toSet
      fromBody =
        if (fromBs.exists(freeInFrom)) fromBody0
        else Type.TyVar(fromBs.head)
      rightCount <- Gen.choose(0, 2)
      rightBs <- Gen.pick(rightCount, rightVarPool).map(_.toList)
      rightVars = rightBs.map(_ -> Kind.Type)
      toBody <- genWellKindedType(Kind.Type, kinds, rightVars, depth = 2)
      freeInTo = Type.freeBoundTyVars(toBody :: Nil).toSet
      rightQuantified = rightVars.filter { case (b, _) => freeInTo(b) }
      to =
        NonEmptyList.fromList(rightQuantified) match {
          case Some(qs) => Type.ForAll(qs, toBody.asInstanceOf[Type.Rho])
          case None     => toBody
        }
      from = Type.ForAll(
        NonEmptyList.fromListUnsafe(fromVars),
        fromBody.asInstanceOf[Type.Rho]
      )
    } yield (from, to, kinds)

  private val genValidTypeAndEnv: Gen[(Type, TypeEnv[Kind.Arg])] =
    for {
      typeEnv <- genKindedTypeEnv
      allKinds = Type.builtInKinds ++ typeEnv.toKindMap
      // Keep constructor arities small so generated terms stay fast.
      kinds = allKinds.filter { case (_, kind) =>
        requiredArgKinds(kind, Kind.Type).exists(_.length <= 2)
      }
      faCount <- Gen.choose(0, 2)
      faBs <- Gen.pick(faCount, fromVarPool).map(_.toList)
      exPool = (fromVarPool ++ rightVarPool).distinct.filterNot(faBs.contains)
      exCount <- Gen.choose(0, math.min(2, exPool.size))
      exBs <- Gen.pick(exCount, exPool).map(_.toList)
      quantVars = (faBs ++ exBs).map(_ -> Kind.Type)
      body <- genWellKindedType(Kind.Type, kinds, quantVars, depth = 2)
      t = Type.quantify(
        forallList = faBs.map(_ -> Kind.Type),
        existList = exBs.map(_ -> Kind.Type),
        in = body
      )
    } yield (t, typeEnv)

  private def kindOfInEnv(typeEnv: TypeEnv[Kind.Arg], t: Type): Option[Kind] = {
    val kinds = Type.builtInKinds ++ typeEnv.toKindMap
    Type.kindOfOption(tc => kinds.get(tc.tpe.toDefined))(t)
  }

  private def hasIllKindedSubstitution(
      instantiation: Type.Instantiation,
      kinds: Map[Type.Const.Defined, Kind]
  ): Boolean = {
    val kindOf = Type.kindOfOption(tc => kinds.get(tc.tpe.toDefined))
    instantiation.subs.iterator.exists { case (_, (expectedKind, tpe)) =>
      kindOf(tpe) match {
        case Some(actualKind) => !Kind.leftSubsumesRight(expectedKind, actualKind)
        case None             => true
      }
    }
  }

  // Keep a direct oracle for freeTyVars semantics so refactors preserve behavior.
  private def freeTyVarsReference(ts: List[Type]): List[Type.Var] = {
    def recurse(
        ts: List[Type],
        bound: Set[Type.Var.Bound],
        acc: List[Type.Var]
    ): List[Type.Var] = {
      @annotation.tailrec
      def go(todo: List[Type], acc0: List[Type.Var]): List[Type.Var] =
        todo match {
          case Nil                    => acc0
          case Type.TyVar(tv) :: rest =>
            val isBound =
              tv match {
                case b @ Type.Var.Bound(_) => bound(b)
                case _: Type.Var.Skolem    => false
              }
            if (isBound) go(rest, acc0)
            else go(rest, tv :: acc0)
          case Type.TyApply(a, b) :: rest =>
            go(a :: b :: rest, acc0)
          case (Type.TyMeta(_) | Type.TyConst(_)) :: rest =>
            go(rest, acc0)
          case Type.ForAll(vars, in) :: rest =>
            val acc1 =
              recurse(in :: Nil, bound ++ vars.toList.iterator.map(_._1), acc0)
            go(rest, acc1)
          case Type.Exists(vars, in) :: rest =>
            val acc1 =
              recurse(in :: Nil, bound ++ vars.toList.iterator.map(_._1), acc0)
            go(rest, acc1)
        }

      go(ts, acc)
    }

    recurse(ts, Set.empty, Nil).reverse.distinct
  }

  private def metaTvsReference(s: List[Type]): SortedSet[Type.Meta] = {
    @annotation.tailrec
    def go(check: List[Type], acc: SortedSet[Type.Meta]): SortedSet[Type.Meta] =
      check match {
        case Nil                         => acc
        case Type.ForAll(_, r) :: tail  => go(r :: tail, acc)
        case Type.Exists(_, r) :: tail  => go(r :: tail, acc)
        case Type.TyApply(a, r) :: tail => go(a :: r :: tail, acc)
        case Type.TyMeta(m) :: tail     => go(tail, acc + m)
        case _ :: tail                  => go(tail, acc)
      }

    go(s, SortedSet.empty)
  }

  test("free vars are not duplicated") {
    forAll(Gen.listOf(NTypeGen.genDepth03)) { ts =>
      val frees = Type.freeTyVars(ts)
      assertEquals(frees.distinct, frees)
    }
  }

  test("freeTyVars matches reference semantics") {
    forAll(Gen.listOf(NTypeGen.genDepth03)) { ts =>
      assertEquals(Type.freeTyVars(ts), freeTyVarsReference(ts))
    }
  }

  test("foreachFreeTyVar visits the same variables as freeTyVars") {
    forAll(genTypeWithMeta(3)) { t =>
      val visited = List.newBuilder[Type.Var]
      Type.foreachFreeTyVar(t)(v => visited += v: Unit)
      assertEquals(visited.result(), Type.freeTyVars(t :: Nil))
    }
  }

  test("hashCode is stable across parse round-trip equality") {
    forAll(NTypeGen.genDepth03) { t =>
      val rendered = Type.fullyResolvedDocument.document(t).render(80)
      val t1 = parse(rendered)
      assertEquals(t1, t, s"round-trip parse mismatch for: $rendered")
      assertEquals(t1.hashCode, t.hashCode)
    }
  }

  test("metaTvs matches reference semantics") {
    forAll(Gen.listOf(genTypeWithMeta(3))) { ts =>
      assertEquals(Type.metaTvs(ts), metaTvsReference(ts))
    }
  }

  test("zonkRhoMeta matches reference semantics with Option effect") {
    val genCase =
      for {
        rho <- genRhoWithMeta(3)
        lookup <- genMetaLookup(rho)
      } yield (rho, lookup)

    forAll(genCase) { case (rho, lookup) =>
      def mfn(m: Type.Meta): Option[Option[Type.Tau]] =
        Some(lookup.getOrElse(metaKey(m), None))

      assertEquals(
        Type.zonkRhoMeta[Option](rho)(mfn),
        zonkRhoMetaReference(rho)(mfn)
      )
    }
  }

  test("zonkMeta matches reference semantics with Option effect") {
    val genCase =
      for {
        t <- genTypeWithMeta(3)
        lookup <- genMetaLookup(t)
      } yield (t, lookup)

    forAll(genCase) { case (t, lookup) =>
      def mfn(m: Type.Meta): Option[Option[Type.Tau]] =
        Some(lookup.getOrElse(metaKey(m), None))

      assertEquals(Type.zonkMeta[Option](t)(mfn), zonkMetaReference(t)(mfn))
    }
  }

  test("zonking skips a deep type with no metavariables") {
    val vars = NonEmptyList.one((Type.Var.Bound("a"), Kind.Type: Kind))
    val deep = (0 until 10000).foldLeft[Type.Rho](Type.IntType) { (in, _) =>
      Type.Exists(vars, Type.ForAll(vars, Type.TyApply(Type.ListType, in)))
    }

    val zonked = Type.zonkMeta[Option](deep)(_ => fail("unexpected metavariable"))
    assert(zonked.exists(_ eq deep))
  }

  private val genTau: Gen[Type] =
    NTypeGen.genDepth03.suchThat(Type.Tau.isTau)

  private val genExistsVars: Gen[NonEmptyList[(Type.Var.Bound, Kind)]] =
    for {
      n <- Gen.choose(1, 4)
      vars <- Gen.listOfN(n, Gen.zip(NTypeGen.genBound, NTypeGen.genKind))
    } yield NonEmptyList.fromListUnsafe(vars)

  private val genMetaLeaf: Gen[Type.TyMeta] =
    for {
      id <- Gen.chooseNum(0L, 10000L)
      kind <- NTypeGen.genKind
      ex <- Gen.oneOf(true, false)
    } yield Type.TyMeta(Type.Meta(kind, id, ex, level = 0, RefSpace.constRef(Option.empty)))

  private def genLeafWithMeta: Gen[Type.Leaf] =
    Gen.frequency(
      (5, NTypeGen.genRootType(Some(NTypeGen.genConst))),
      (2, genMetaLeaf)
    )

  private def genLeafOrApplyWithMeta(depth: Int): Gen[Type.Leaf | Type.TyApply] =
    if (depth <= 0) genLeafWithMeta
    else {
      val recurLA = Gen.lzy(genLeafOrApplyWithMeta(depth - 1))
      val recurTy = Gen.lzy(genTypeWithMeta(depth - 1))
      val genApply = Gen.zip(recurLA, recurTy).map { case (on, arg) =>
        Type.TyApply(on, arg)
      }
      Gen.frequency((3, genLeafWithMeta), (2, genApply))
    }

  private def genRhoWithMeta(depth: Int): Gen[Type.Rho] =
    if (depth <= 0) genLeafWithMeta
    else {
      val genExists =
        for {
          vars <- genExistsVars
          in <- Gen.lzy(genLeafOrApplyWithMeta(depth - 1))
        } yield Type.exists(vars, in)

      Gen.frequency((4, genLeafOrApplyWithMeta(depth)), (1, genExists))
    }

  private def genTypeWithMeta(depth: Int): Gen[Type] =
    if (depth <= 0) genRhoWithMeta(0)
    else {
      val genForAll =
        for {
          vars <- genExistsVars
          in <- Gen.lzy(genRhoWithMeta(depth - 1))
        } yield Type.forAll(vars, in)

      Gen.frequency((5, genRhoWithMeta(depth)), (1, genForAll))
    }

  // a type with no quantifier anywhere, so a Tau, that can have metas
  private def genTauWithMeta(depth: Int): Gen[Type.Tau] =
    if (depth <= 0) genLeafWithMeta.map(Type.Tau(_))
    else {
      val recur = Gen.lzy(genTauWithMeta(depth - 1))
      val genApply = Gen.zip(recur, recur).map { case (on, arg) =>
        Type.Tau.unapply(Type.TyApply(on, arg)).get
      }
      Gen.frequency((3, genLeafWithMeta.map(Type.Tau(_))), (2, genApply))
    }

  private def metaKey(m: Type.Meta): (Long, Boolean, Kind) =
    (m.id, m.existential, m.kind)

  private def genMetaLookup(
      t: Type
  ): Gen[Map[(Long, Boolean, Kind), Option[Type.Tau]]] =
    Type.metaTvs(t :: Nil).toList.foldLeft(
      Gen.const(Map.empty[(Long, Boolean, Kind), Option[Type.Tau]])
    ) { (accG, m) =>
      accG.flatMap { acc =>
        Gen.option(genTauWithMeta(2)).map { opt =>
          acc.updated(metaKey(m), opt)
        }
      }
    }

  private def zonkMetaReference(
      t: Type
  )(
      m: Type.Meta => Option[Option[Type.Tau]]
  ): Option[Type] =
    t match {
      case rho: Type.Rho => zonkRhoMetaReference(rho)(m)
      case Type.ForAll(vars, in) =>
        zonkRhoMetaReference(in)(m).map(Type.forAll(vars, _))
    }

  private def zonkRhoMetaReference(
      t: Type.Rho
  )(
      mfn: Type.Meta => Option[Option[Type.Tau]]
  ): Option[Type.Rho] =
    t match {
      case Type.Exists(vars, la: (Type.Leaf | Type.TyApply)) =>
        zonkLeafApplyMetaReference(la)(mfn).map(Type.Exists(vars, _))
      case Type.Exists(vars, Type.ForAll(fvars, in)) =>
        zonkRhoMetaReference(in)(mfn).map(in1 => Type.Exists(vars, Type.ForAll(fvars, in1)))
      case la: (Type.Leaf | Type.TyApply) =>
        zonkLeafApplyMetaReference(la)(mfn)
    }

  private def zonkLeafApplyMetaReference(
      t: Type.Leaf | Type.TyApply
  )(
      mfn: Type.Meta => Option[Option[Type.Tau]]
  ): Option[Type.Leaf | Type.TyApply] =
    t match {
      case Type.TyApply(on, arg) =>
        (zonkLeafApplyMetaReference(on)(mfn), zonkMetaReference(arg)(mfn))
          .mapN(Type.TyApply(_, _))
      case t @ Type.TyMeta(m) =>
        mfn(m).map {
          case None      => t
          case Some(tau) => tau
        }
      case (Type.TyConst(_) | Type.TyVar(_)) =>
        Some(t)
    }

  test("zonking a Tau with Tau solutions gives a Tau") {
    val genCase =
      for {
        t <- genTauWithMeta(3)
        lookup <- genMetaLookup(t)
      } yield (t, lookup)

    forAll(genCase) { case (t, lookup) =>
      def mfn(m: Type.Meta): Option[Option[Type.Tau]] =
        Some(lookup.getOrElse(metaKey(m), None))

      Type.Tau.zonkMeta[Option](t)(mfn) match {
        case Some(z) =>
          assert(Type.Tau.isTau(z), s"zonk of $t is not a Tau: $z")
        case None    => fail(s"zonk of $t failed")
      }
    }
  }

  test("Type.exists over a Tau is not a Tau") {
    forAll(genExistsVars, genTau) { (vars, in) =>
      val ex = Type.exists(vars, in)
      assert(!Type.Tau.isTau(ex), s"exists($vars, $in) == $ex is a Tau")
    }
  }

  test("Type.apply1 preserves Tau when both args are Tau") {
    forAll(genTau, genTau) { (fn, arg) =>
      val app = Type.apply1(fn, arg)
      assert(Type.Tau.isTau(app), s"apply1($fn, $arg) == $app is not Tau")
    }
  }

  test("Type.apply1Rho agrees with Type.apply1 on rho inputs") {
    val genRho =
      Gen.choose(0, 3).flatMap(d => NTypeGen.genTypeRho(d, Some(NTypeGen.genConst)))

    forAll(genRho, NTypeGen.genDepth03) { (fn, arg) =>
      assertEquals(Type.apply1Rho(fn, arg), Type.apply1(fn, arg))
    }
  }

  private val genTauLeafOrApply: Gen[Type] =
    genTau.suchThat {
      case _: (Type.Leaf | Type.TyApply) => true
      case _                             => false
    }

  test("Tau.unapply recognizes tau and rejects forall") {
    val tauProp = forAll(genTau) { t =>
      val m = Type.Tau.unapply(t)
      assert(!m.isEmpty, s"Tau.unapply should match: $t")
      val asTau = m.get
      assert(Type.Tau.isTau(asTau), s"Tau.unapply get not Tau: $asTau")
    }

    val a = NonEmptyList.one((Type.Var.Bound("a"), Kind.Type))
    val tva = Type.TyVar(Type.Var.Bound("a"))
    val fa = Type.forAll(a, tva)
    assert(Type.Tau.unapply(fa).isEmpty, "Tau.unapply should reject ForAll")
    val ex = Type.exists(a, Type.Tuple(tva :: Type.IntType :: Nil))
    assert(Type.Tau.unapply(ex).isEmpty, "Tau.unapply should reject Exists")
    // nor may a quantifier be anywhere inside
    assert(
      Type.Tau.unapply(Type.apply1(Type.ListType, fa)).isEmpty,
      "Tau.unapply should reject a ForAll in an apply"
    )
    assert(
      Type.Tau.unapply(Type.apply1(Type.ListType, ex)).isEmpty,
      "Tau.unapply should reject an Exists in an apply"
    )
    tauProp
  }

  test("TauApply apply/unapply round trip") {
    forAll(genTauLeafOrApply, genTau) { (fn0, arg0) =>
      val fn: Type.Leaf | Type.Tau.TauApply =
        fn0 match {
          case leaf: Type.Leaf                 => leaf
          case Type.Tau(Type.Tau.TauApply(ta)) => ta
          case other => fail(s"expected a Leaf or TauApply: $other")
        }
      val arg = Type.Tau.unapply(arg0).get
      val applied = Type.Tau.TauApply(fn, arg)

      assert(Type.Tau.isTau(applied), s"TauApply result not Tau: $applied")

      val m = Type.Tau.TauApply.unapply(applied)
      assert(!m.isEmpty, s"TauApply.unapply should match: $applied")
      val ta = m.get
      assertEquals(ta.on: Type, fn0)
      assertEquals(ta.arg, arg)
      assertEquals(ta.toTyApply: Type, Type.apply1(fn0, arg))
    }
  }

  test("TauApply unapply rejects non-apply tau") {
    val leaf = Type.Tau.unapply(Type.TyVar(Type.Var.Bound("a"))).get
    val m = Type.Tau.TauApply.unapply(leaf)
    assert(m.isEmpty, s"TauApply.unapply should be empty for: $leaf")
  }

  test("normalize preserves free vars") {
    forAll(NTypeGen.genDepth03) { ts =>
      val frees = Type.freeTyVars(ts :: Nil)
      val norm = Type.normalize(ts)
      val freeNorm = Type.freeTyVars(norm :: Nil)
      assertEquals(
        frees,
        freeNorm,
        s"${Type.typeParser.render(ts)} => ${Type.typeParser.render(norm)}"
      )
    }
  }

  test("Tuple unapply is the inverse of apply") {
    val prop = forAll(Gen.listOf(NTypeGen.genDepth03)) { ts =>
      Type.Tuple(ts) match {
        case Type.Tuple(ts1) => assertEquals(ts1, ts)
        case notTup          => fail(notTup.toString)
      }
    }

    assertEquals(Type.Tuple.unapply(parse("()")), Some(Nil))
    assertEquals(
      Type.Tuple.unapply(parse("(a, b, c)")),
      Some(List("a", "b", "c").map(parse))
    )
    prop
  }

  test("Tuple.Arity unapply is the inverse of apply") {
    (0 to (Type.MaxArity + 2)).foreach { n =>
      assertEquals(Type.Tuple.Arity.unapply(Type.Tuple.Arity(n)), Some(n))
    }
    // a predef name that starts with Tuple but has no arity is not a tuple
    val notTuple = Type.TyConst(Type.Const.predef("TupleLike"))
    assertEquals(Type.Tuple.Arity.unapply(notTuple), None)
    assertEquals(Type.Tuple.Arity.unapply(Type.IntType), None)
  }

  test("unapplyAll is the inverse of applyAll") {
    val prop = forAll(NTypeGen.genDepth03) { ts =>
      val (left, args) = Type.unapplyAll(ts)
      assertEquals(Type.applyAll(left, args), ts)
    }

    assertEquals(
      Type.unapplyAll(parse("foo[bar]")),
      (parse("foo"), List(parse("bar")))
    )
    prop
  }

  test("pushDownForAllCovariant is conservative when it cannot push") {
    val notForAll = Type.IntType
    assertEquals(
      Type.pushDownForAllCovariant(notForAll, _ => None),
      notForAll
    )

    val a = Type.Var.Bound("a")
    val unknownHead = Type.forAll(
      List(a -> Kind.Type),
      Type.apply1(Type.TyVar(a), Type.IntType)
    )
    assertEquals(
      Type.pushDownForAllCovariant(unknownHead, _ => None),
      unknownHead
    )
  }

  test("pushDownForAllCovariant pushes only unique covariant binders") {
    val a = Type.Var.Bound("a")
    val kindOfFn: Type => Option[Kind] = {
      case tc: Type.TyConst if Type.FnType.unapply(tc).exists(_._2 == 1) =>
        Some(Kind(Kind.Type.contra, Kind.Type.co))
      case _ => None
    }

    val forallFun = Type.forAll(
      List(a -> Kind.Type),
      Type.Fun(Type.IntType, Type.TyVar(a))
    )
    val pushed = Type.pushDownForAllCovariant(forallFun, kindOfFn)
    val expected = Type.Fun(
      Type.IntType,
      Type.forAll(List(a -> Kind.Type), Type.TyVar(a))
    )

    assert(
      pushed.sameAs(expected),
      s"expected ${Type.typeParser.render(expected)}, got ${Type.typeParser.render(pushed)}"
    )

    val sharedVar = Type.forAll(
      List(a -> Kind.Type),
      Type.Fun(Type.TyVar(a), Type.TyVar(a))
    )
    val sharedRes = Type.pushDownForAllCovariant(sharedVar, kindOfFn)
    assert(
      sharedRes.sameAs(sharedVar),
      s"expected no pushdown for shared variable: ${Type.typeParser.render(sharedRes)}"
    )
  }

  test("covariantForall finds the first nested forall and liftForall avoids capture") {
    val kindOf = Type.kindOfOption(tc => Type.builtInKinds.get(tc.tpe.toDefined))
    val source = parse("((forall b. b) -> a, (forall a. a, forall c. c))")
    // argument indices count from the last argument
    val path = NonEmptyList.of(0, 1)
    assertEquals(Type.covariantForall(source, kindOf, identity), Some(path))
    val expected = parse("forall x. ((forall b. b) -> a, (x, forall c. c))")
    assert(Type.liftForall(source, path, kindOf, identity).exists(_.sameAs(expected)))
  }

  test("a forall path still selects its argument once the head is solved") {
    val builtIn = Type.kindOfOption(tc => Type.builtInKinds.get(tc.tpe.toDefined))
    val f = Type.Var.Bound("f")
    val fKind = Kind(Kind.Arg(Variance.contra, Kind.Type), Kind.Arg(Variance.co, Kind.Type))
    val kindOf: Type => Option[Kind] = {
      case Type.TyVar(b: Type.Var.Bound) if b.name == f.name => Some(fKind)
      case other                                              => builtIn(other)
    }
    // f[Int, forall a. a], found while f is a variable
    val poly = parse("forall a. a")
    val withVar = Type.applyAll(Type.TyVar(f), List(Type.IntType, poly))
    val path = Type.covariantForall(withVar, kindOf, identity).getOrElse(fail("no path"))
    // then f is solved to Fn2[Bool], which puts Bool in front of the
    // arguments: (Bool, Int) -> forall a. a
    val solved = Type.substituteVar(withVar, Map((f: Type.Var) -> Type.TyApply(Type.FnType(2), Type.BoolType)))
    val expected = parse("forall a. (Bosatsu/Predef::Bool, Bosatsu/Predef::Int) -> a")
    assert(Type.liftForall(solved, path, builtIn, identity).exists(_.sameAs(expected)))
  }

  test("a forall in a phantom argument can be lifted") {
    // a path found for g[forall a. a] with g: +* -> *, after g is solved to
    // a phantom constructor
    val ph = Type.TyConst(Type.Const.Defined(PackageName.parts("T"), TypeName("Ph")))
    val kindOf: Type => Option[Kind] = {
      case `ph` => Some(Kind(Kind.Arg(Variance.phantom, Kind.Type)))
      case _    => None
    }
    val lifted = Type.liftForall(Type.TyApply(ph, parse("forall a. a")), NonEmptyList.one(0), kindOf, identity)
    assert(lifted.exists(_.sameAs(Type.forAll(NonEmptyList.one((Type.Var.Bound("a"), Kind.Type)),
      Type.TyApply(ph, Type.TyVar(Type.Var.Bound("a")))))))
  }

  test("a forall path must end at a nested binder and use only covariant arguments") {
    val kindOf = Type.kindOfOption(tc => Type.builtInKinds.get(tc.tpe.toDefined))
    val blocked = List(
      parse("forall a. a -> a"),
      parse("(forall a. a) -> b"),
      parse("Bosatsu/Predef::Dict[forall a. a, b]"),
      parse("exists b. (forall a. a, b)")
    )
    blocked.foreach { t =>
      assertEquals(Type.covariantForall(t, kindOf, identity), None, t.show)
      List(0, 1).foreach { i =>
        assertEquals(Type.liftForall(t, NonEmptyList.one(i), kindOf, identity), None, t.show)
      }
    }
    // indices count from the last argument: 0 is the forall, 1 is b
    val nested = parse("(b, forall a. a)")
    assertEquals(Type.liftForall(nested, NonEmptyList.one(1), kindOf, identity), None)
    assertEquals(Type.liftForall(nested, NonEmptyList.one(2), kindOf, identity), None)
    assertEquals(Type.liftForall(nested, NonEmptyList.of(0, 0), kindOf, identity), None)
    assertEquals(Type.covariantForall(nested, _ => None, identity), None)
    assertEquals(Type.liftForall(nested, NonEmptyList.one(0), _ => None, identity), None)
    assert(Type.liftForall(nested, NonEmptyList.one(0), kindOf, identity).nonEmpty)
  }

  test("hoistForAllCovariant hoists only unique covariant binders") {
    val a = Type.Var.Bound("a")
    val kindOfFn: Type => Option[Kind] = {
      case tc: Type.TyConst if Type.FnType.unapply(tc).exists(_._2 == 1) =>
        Some(Kind(Kind.Type.contra, Kind.Type.co))
      case _ => None
    }

    val funWithForallResult = Type.Fun(
      Type.IntType,
      Type.forAll(List(a -> Kind.Type), Type.TyVar(a))
    )
    val hoisted = Type.hoistForAllCovariant(funWithForallResult, kindOfFn)
    val expected =
      Type.forAll(List(a -> Kind.Type), Type.Fun(Type.IntType, Type.TyVar(a)))

    assert(
      hoisted.sameAs(expected),
      s"expected ${expected.show}, got ${hoisted.show}"
    )
  }

  test("hoistForAllCovariantDeep hoists out of nested covariant results") {
    val a = Type.Var.Bound("a")
    val b = Type.Var.Bound("b")
    val kindOfFn: Type => Option[Kind] = {
      case tc: Type.TyConst if Type.FnType.unapply(tc).exists(_._2 == 1) =>
        Some(Kind(Kind.Type.contra, Kind.Type.co))
      case _ => None
    }

    // Int -> Int -> forall b. b -> b
    val nested = Type.Fun(
      Type.IntType,
      Type.Fun(
        Type.IntType,
        Type.forAll(List(b -> Kind.Type), Type.Fun(Type.TyVar(b), Type.TyVar(b)))
      )
    )
    val expected = Type.forAll(
      List(b -> Kind.Type),
      Type.Fun(
        Type.IntType,
        Type.Fun(Type.IntType, Type.Fun(Type.TyVar(b), Type.TyVar(b)))
      )
    )
    val hoisted = Type.hoistForAllCovariantDeep(nested, kindOfFn)
    assert(
      hoisted.sameAs(expected),
      s"expected ${expected.show}, got ${hoisted.show}"
    )
    // the one level version leaves the inner forall in place
    assert(Type.hoistForAllCovariant(nested, kindOfFn).sameAs(nested))

    // a binder hoisted past a free use of the same name is renamed:
    // a -> Int -> forall a. a
    val capture = Type.Fun(
      Type.TyVar(a),
      Type.Fun(
        Type.IntType,
        Type.forAll(List(a -> Kind.Type), Type.TyVar(a))
      )
    )
    val captureHoisted = Type.hoistForAllCovariantDeep(capture, kindOfFn)
    Type.liftUniversals(captureHoisted) match {
      case ((a1, _) :: Nil, in) =>
        assert(a1 =!= a, captureHoisted.show)
        assert(
          in.sameAs(
            Type.Fun(
              Type.TyVar(a),
              Type.Fun(Type.IntType, Type.TyVar(a1))
            )
          ),
          captureHoisted.show
        )
      case _ =>
        fail(s"expected one hoisted binder, got ${captureHoisted.show}")
    }

    // contravariant arguments are left alone
    val contra = Type.Fun(nested, Type.IntType)
    assert(Type.hoistForAllCovariantDeep(contra, kindOfFn).sameAs(contra))
  }

  test("dropUnusedPrefixBinders keeps the type and drops every unused binder of its prefix") {
    forAll(NTypeGen.genDepth03) { t =>
      val pruned = Type.dropUnusedPrefixBinders(t)
      assertEquals(Type.hasUnusedPrefixBinders(t), pruned.nonEmpty, t.show)
      val dropped = pruned.getOrElse(t)
      assert(dropped.sameAs(t), s"${t.show} became ${dropped.show}")
      val (blocks, body) = Type.prefix(dropped)
      val used = Type.freeBoundTyVars(body :: Nil).toSet
      val binders = blocks.flatMap(_._2.toList.map(_._1))
      // a binder that a nearer one of the same name shadows is unused too
      assert(binders.forall(used), s"${dropped.show} still has an unused binder")
      assertEquals(binders.distinct, binders, s"${dropped.show} binds a name twice")
    }
  }

  test("dropUnusedPrefixBinders merges the blocks an unused binder split") {
    val (a, u, b) = (Type.Var.Bound("a"), Type.Var.Bound("u"), Type.Var.Bound("b"))
    val split = Type.exists(
      NonEmptyList.one((a, Kind.Type)),
      Type.forAll(
        NonEmptyList.one((u, Kind.Type)),
        Type.exists(NonEmptyList.one((b, Kind.Type)), Type.Tuple(List(Type.TyVar(a), Type.TyVar(b))))
      )
    )
    // the unused u split one block in two
    assert(Type.hasUnusedPrefixBinders(split))
    assertEquals(Type.dropUnusedPrefixBinders(split).map(Type.prefix(_)._1.length), Some(1))
    val used = Type.exists(NonEmptyList.one((a, Kind.Type)), Type.TyVar(a))
    assertEquals(Type.dropUnusedPrefixBinders(used), None)
  }

  test("hoistForAllCovariantDeep is idempotent") {
    val kindOfFn: Type => Option[Kind] = {
      case tc: Type.TyConst if Type.FnType.unapply(tc).exists(_._2 == 1) =>
        Some(Kind(Kind.Type.contra, Kind.Type.co))
      case _ => None
    }

    forAll(NTypeGen.genDepth03) { t =>
      val hoisted = Type.hoistForAllCovariantDeep(t, kindOfFn)
      val again = Type.hoistForAllCovariantDeep(hoisted, kindOfFn)
      assert(
        again.sameAs(hoisted),
        s"expected ${hoisted.show}, got ${again.show}"
      )
    }
  }

  test("hoistQuantifiersCovariantDeep hoists existentials and universals") {
    val a = Type.Var.Bound("a")
    val b = Type.Var.Bound("b")
    val kindOfFn: Type => Option[Kind] = {
      case tc: Type.TyConst if Type.FnType.unapply(tc).exists(_._2 == 1) =>
        Some(Kind(Kind.Type.contra, Kind.Type.co))
      case Type.ListType => Some(Kind(Kind.Type.co))
      case _             => None
    }
    def assertHoists(tpe: Type, expected: Type) = {
      val hoisted = Type.hoistQuantifiersCovariantDeep(tpe, kindOfFn)
      assert(
        hoisted.sameAs(expected),
        s"expected ${expected.show}, got ${hoisted.show}"
      )
    }
    val listB = Type.apply1(Type.ListType, Type.TyVar(b))

    // Int -> Int -> exists b. List[b]
    assertHoists(
      Type.Fun(
        Type.IntType,
        Type.Fun(Type.IntType, Type.exists(List(b -> Kind.Type), listB))
      ),
      Type.exists(
        List(b -> Kind.Type),
        Type.Fun(Type.IntType, Type.Fun(Type.IntType, listB))
      )
    )

    // Int -> forall a. a -> exists b. List[b]
    // universals stay outside existentials
    assertHoists(
      Type.Fun(
        Type.IntType,
        Type.forAll(
          List(a -> Kind.Type),
          Type.Fun(Type.TyVar(a), Type.exists(List(b -> Kind.Type), listB))
        )
      ),
      Type.quantify(
        List(a -> Kind.Type),
        List(b -> Kind.Type),
        Type.Fun(Type.IntType, Type.Fun(Type.TyVar(a), listB))
      )
    )

    // a hoisted existential past a free use of the same name is renamed:
    // b -> Int -> exists b. List[b]
    val capture = Type.Fun(
      Type.TyVar(b),
      Type.Fun(Type.IntType, Type.exists(List(b -> Kind.Type), listB))
    )
    val captureHoisted = Type.hoistQuantifiersCovariantDeep(capture, kindOfFn)
    Type.splitQuantifiers(captureHoisted) match {
      case (Nil, (b1, _) :: Nil, in) =>
        assert(b1 =!= b, captureHoisted.show)
        assert(
          in.sameAs(
            Type.Fun(
              Type.TyVar(b),
              Type.Fun(
                Type.IntType,
                Type.apply1(Type.ListType, Type.TyVar(b1))
              )
            )
          ),
          captureHoisted.show
        )
      case _ =>
        fail(s"expected one hoisted existential, got ${captureHoisted.show}")
    }

    // contravariant arguments are left alone
    val contra = Type.Fun(
      Type.Fun(Type.IntType, Type.exists(List(b -> Kind.Type), listB)),
      Type.IntType
    )
    assertHoists(contra, contra)

    // an existential whose variable is not covariant in its body stays: each
    // call of Int -> exists b. b -> b can hide its own type
    val endo = Type.Fun(
      Type.IntType,
      Type.exists(List(b -> Kind.Type), Type.Fun(Type.TyVar(b), Type.TyVar(b)))
    )
    assertHoists(endo, endo)
    // and so does one under a head whose variance is unknown
    val unknownHead = Type.Fun(
      Type.IntType,
      Type.exists(
        List(b -> Kind.Type),
        Type.apply1(Type.OptionType, Type.TyVar(b))
      )
    )
    assertHoists(unknownHead, unknownHead)

    val existential = Type.exists(List(b -> Kind.Type), Type.TyVar(b))
    List(Variance.in, Variance.phantom).foreach { variance =>
      val barrier = Type.apply1(Type.ListType, existential)
      val barrierKindOf: Type => Option[Kind] = {
        case Type.ListType => Some(Kind(Kind.Arg(variance, Kind.Type)))
        case _             => None
      }
      assertEquals(
        Type.hoistQuantifiersCovariantDeep(barrier, barrierKindOf),
        barrier
      )
    }

    // a forall under an existential of the type can't move out past it:
    // exists b. List[forall a. a -> b] is not forall a. exists b. List[a -> b]
    val underExists = Type.exists(
      List(b -> Kind.Type),
      Type.apply1(
        Type.ListType,
        Type.forAll(List(a -> Kind.Type), Type.Fun(Type.TyVar(a), Type.TyVar(b)))
      )
    )
    assertHoists(underExists, underExists)
  }

  test("occursOnlyCovariantly follows variances through applications") {
    val a = Type.Var.Bound("a")
    val b = Type.Var.Bound("b")
    val kindOfFn: Type => Option[Kind] = {
      case tc: Type.TyConst if Type.FnType.unapply(tc).exists(_._2 == 1) =>
        Some(Kind(Kind.Type.contra, Kind.Type.co))
      case Type.ListType => Some(Kind(Kind.Type.co))
      case _             => None
    }
    def co(t: Type): Boolean = Type.occursOnlyCovariantly(a, t, kindOfFn)
    val ta = Type.TyVar(a)

    assert(co(ta))
    assert(co(Type.IntType))
    assert(co(Type.apply1(Type.ListType, ta)))
    assert(co(Type.Fun(Type.IntType, ta)))
    assert(!co(Type.Fun(ta, Type.IntType)))
    assert(!co(Type.Fun(ta, ta)))
    // two contravariant positions make a covariant one
    assert(co(Type.Fun(Type.Fun(ta, Type.IntType), Type.IntType)))
    // a head with an unknown kind counts as invariant
    assert(!co(Type.apply1(Type.OptionType, ta)))
    // a binder of the same name hides it
    assert(co(Type.Fun(Type.exists(List(a -> Kind.Type), ta), Type.IntType)))
    // other variables don't matter
    assert(co(Type.Fun(Type.TyVar(b), ta)))
  }

  test("occurrenceVariance combines the variances of every occurrence") {
    val a = Type.Var.Bound("a")
    val kindOfFn: Type => Option[Kind] = {
      case tc: Type.TyConst if Type.FnType.unapply(tc).exists(_._2 == 1) =>
        Some(Kind(Kind.Type.contra, Kind.Type.co))
      case Type.ListType => Some(Kind(Kind.Type.co))
      case _             => None
    }
    def at(t: Type): Variance = Type.occurrenceVariance(a, t, kindOfFn)
    val ta = Type.TyVar(a)

    assertEquals(at(ta), Variance.co)
    assertEquals(at(Type.apply1(Type.ListType, ta)), Variance.co)
    assertEquals(at(Type.Fun(ta, Type.IntType)), Variance.contra)
    // a result that takes it is still contravariant in it
    assertEquals(at(Type.Fun(Type.IntType, Type.Fun(ta, Type.IntType))), Variance.contra)
    assertEquals(at(Type.Fun(Type.Fun(ta, Type.IntType), Type.IntType)), Variance.co)
    // both ways, or under a head with an unknown kind
    assertEquals(at(Type.Fun(ta, ta)), Variance.in)
    assertEquals(at(Type.apply1(Type.OptionType, ta)), Variance.in)
    // not at all, or only under a binder of the same name
    assertEquals(at(Type.IntType), Variance.phantom)
    assertEquals(at(Type.Fun(Type.exists(List(a -> Kind.Type), ta), Type.IntType)), Variance.phantom)
    assertEquals(at(Type.Fun(Type.forAll(List(a -> Kind.Type), ta), Type.IntType)), Variance.phantom)
    // occursOnlyCovariantly is the covariant and phantom cases
    forAll(NTypeGen.genDepth03) { t =>
      val covariant = at(t) == Variance.co || at(t) == Variance.phantom
      assertEquals(Type.occursOnlyCovariantly(a, t, kindOfFn), covariant)
    }
  }

  test("usedQuantifiers keeps the binders the body can see") {
    val List(a, b, c) = List("a", "b", "c").map(Type.Var.Bound(_))
    def tv(v: Type.Var.Bound): Type = Type.TyVar(v)
    val k: Kind = Kind.Type
    type Binders = List[(Type.Var.Bound, Kind)]
    def used(t: Type): (Binders, Binders, Type) = Type.usedQuantifiers(t)
    def expect(fs: Binders, es: Binders, body: Type): (Binders, Binders, Type) = (fs, es, body)

    // forall a, b. exists c. List[b]
    val onlyB = Type.forAll(List(a -> k, b -> k), Type.exists(List(c -> k), Type.apply1(Type.ListType, tv(b))))
    assertEquals(used(onlyB), expect(List(b -> k), Nil, Type.apply1(Type.ListType, tv(b))))

    // forall a. exists a. a: the existential is the one the body means
    val shadow = Type.forAll(List(a -> k), Type.exists(List(a -> k), tv(a)))
    assertEquals(used(shadow), expect(Nil, List(a -> k), tv(a)))

    // every used binder is kept, in order
    val both = Type.forAll(List(a -> k, b -> k), Type.exists(List(c -> k), Type.Fun(tv(a), Type.Fun(tv(b), tv(c)))))
    assertEquals(used(both)._1, List(a -> k, b -> k))
    assertEquals(used(both)._2, List(c -> k))

    // no quantifier, nothing to keep
    assertEquals(used(Type.IntType), expect(Nil, Nil, Type.IntType))

    forAll(NTypeGen.genDepth03) { t =>
      val (fs, es, body) = Type.usedQuantifiers(t)
      val free = Type.freeBoundTyVars(body :: Nil).toSet
      assert((fs ::: es).forall { case (n, _) => free(n) }, t.toString)
      assertEquals((body: Type), (Type.splitQuantifiers(t)._3: Type))
    }
  }

  test("hoistQuantifiersCovariantDeep is idempotent") {
    val kindOfFn: Type => Option[Kind] = {
      case tc: Type.TyConst if Type.FnType.unapply(tc).exists(_._2 == 1) =>
        Some(Kind(Kind.Type.contra, Kind.Type.co))
      case _ => None
    }

    forAll(NTypeGen.genDepth03) { t =>
      val hoisted = Type.hoistQuantifiersCovariantDeep(t, kindOfFn)
      val again = Type.hoistQuantifiersCovariantDeep(hoisted, kindOfFn)
      assert(
        again.sameAs(hoisted),
        s"expected ${hoisted.show}, got ${again.show}"
      )
    }
  }

  test("deep quantifier hoisting finishes the closed exposed forall") {
    val f = quantifierHoistFunction
    val fKind = quantifierHoistFunctionKind
    val u = Type.Var.Bound("u")
    val a = Type.Var.Bound("a")
    def app(arg: Type): Type = Type.apply1(Type.TyVar(f), arg)
    val input = Type.exists(
      List(f -> fKind),
      app(
        app(
          Type.exists(
            List(u -> Kind.Type),
            Type.forAll(List(a -> Kind.Type), Type.TyVar(a))
          )
        )
      )
    )
    val expected = Type.exists(
      List(f -> fKind, u -> Kind.Type),
      app(Type.forAll(List(a -> Kind.Type), app(Type.TyVar(a))))
    )
    val kindOfClosed = Type.kindOfOption(_ => None)

    assertEquals(kindOfClosed(input), Some(Kind.Type))
    assertEquals(kindOfClosed(expected), Some(Kind.Type))

    val once = Type.hoistQuantifiersCovariantDeep(input, _ => None)
    assert(
      once.sameAs(expected),
      s"expected ${expected.show}, got ${once.show}"
    )
    val twice = Type.hoistQuantifiersCovariantDeep(once, _ => None)
    assert(twice.sameAs(once), s"expected ${once.show}, got ${twice.show}")
  }

  test("deep quantifier hoisting finishes the open exposed forall") {
    val f = quantifierHoistFunction
    val fKind = quantifierHoistFunctionKind
    val u = Type.Var.Bound("u")
    val a = Type.Var.Bound("a")
    def app(arg: Type): Type = Type.apply1(Type.TyVar(f), arg)
    val base = Type.exists(
      List(u -> Kind.Type),
      Type.forAll(List(a -> Kind.Type), Type.TyVar(a))
    )
    val input = app(app(base))
    val expected = Type.exists(
      List(u -> Kind.Type),
      app(Type.forAll(List(a -> Kind.Type), app(Type.TyVar(a))))
    )
    val kindOfOpen: Type => Option[Kind] = {
      case Type.TyVar(b: Type.Var.Bound) if b === f => Some(fKind)
      case _ => None
    }

    val once = Type.hoistQuantifiersCovariantDeep(input, kindOfOpen)
    assert(
      once.sameAs(expected),
      s"expected ${expected.show}, got ${once.show}"
    )
    val twice = Type.hoistQuantifiersCovariantDeep(once, kindOfOpen)
    assert(twice.sameAs(once), s"expected ${once.show}, got ${twice.show}")
  }

  test("deep quantifier hoisting processes multiple existential-universal alternations") {
    val input = parse(
      "exists f: +* -> *. f[f[exists u. forall a. f[exists v. forall b. f[exists w. forall c. c]]]]"
    )
    val expected = parse(
      "exists f: +* -> *, u: *. f[forall a. exists v. f[forall b. exists w. f[forall c. f[c]]]]"
    )
    val kindOf: Type => Option[Kind] = _ => None

    val once = Type.hoistQuantifiersCovariantDeep(input, kindOf)
    assertEquals(once, expected)
    val twice = Type.hoistQuantifiersCovariantDeep(once, kindOf)
    assert(twice.sameAs(once), s"expected ${once.show}, got ${twice.show}")
  }

  test("deep quantifier hoisting keeps the kind of a renamed existential head") {
    val f = Type.Var.Bound("f")
    val u = Type.Var.Bound("u")
    val a = Type.Var.Bound("a")
    val b = Type.Var.Bound("b")
    val movedKind = Kind(Kind.Type.co)
    val siblingKind = Kind(Kind.Type.contra)
    val tupleKind = Kind(Kind.Type.co, Kind.Type.co)
    def app(fn: Type, arg: Type): Type = Type.apply1(fn, arg)

    val moved = Type.exists(
      List(f -> movedKind),
      app(
        Type.TyVar(f),
        app(
          Type.TyVar(f),
          Type.exists(
            List(u -> Kind.Type),
            Type.forAll(List(a -> Kind.Type), Type.TyVar(a))
          )
        )
      )
    )
    val sibling = app(
      Type.TyVar(f),
      Type.forAll(List(b -> Kind.Type), Type.TyVar(b))
    )
    val input = Type.Tuple(List(moved, sibling))
    val kindOf: Type => Option[Kind] = {
      case Type.TyVar(v: Type.Var.Bound) if v === f => Some(siblingKind)
      case tc: Type.TyConst if Type.Tuple.Arity.unapply(tc).contains(2) =>
        Some(tupleKind)
      case _ => None
    }

    val once = Type.hoistQuantifiersCovariantDeep(input, kindOf)
    Type.splitQuantifiers(once) match {
      case (Nil, binders, tuple) if binders.length == 2 =>
        val renamed = binders.collectFirst {
          case (binder, kind) if kind == movedKind => binder
        }.getOrElse(fail(s"expected the moved higher-kinded binder, got ${once.show}"))
        assert(renamed =!= f, once.show)
        assertEquals(binders.iterator.map(_._1).toSet, Set(renamed, u))
        Type.Tuple.unapply(tuple) match {
          case Some(List(first, second)) =>
            Type.splitQuantifiers(first) match {
              case (List((poly, polyKind)), Nil, body) =>
                assertEquals(polyKind, Kind.Type)
                assertEquals(
                  body,
                  app(
                    Type.TyVar(renamed),
                    app(Type.TyVar(renamed), Type.TyVar(poly))
                  )
                )
              case _ => fail("expected the exposed forall within the tuple argument")
            }
            assertEquals(second, sibling)
          case _ => fail("expected a pair")
        }
      case _ => fail(s"expected renamed existential binders, got ${once.show}")
    }
    assertEquals(Type.freeBoundTyVars(once :: Nil).toSet, Set(f))
    val twice = Type.hoistQuantifiersCovariantDeep(once, kindOf)
    assert(twice.sameAs(once), s"expected ${once.show}, got ${twice.show}")
  }

  test("reported deep quantifier hoisting controls remain idempotent") {
    val f = quantifierHoistFunction
    val fKind = quantifierHoistFunctionKind
    val u = Type.Var.Bound("u")
    val a = Type.Var.Bound("a")
    def app(arg: Type): Type = Type.apply1(Type.TyVar(f), arg)
    val kindOfClosed: Type => Option[Kind] = _ => None
    def assertIdempotent(tpe: Type): Unit = {
      val once = Type.hoistQuantifiersCovariantDeep(tpe, kindOfClosed)
      val twice = Type.hoistQuantifiersCovariantDeep(once, kindOfClosed)
      assert(twice.sameAs(once), s"expected ${once.show}, got ${twice.show}")
    }

    val noUnusedExistential = Type.exists(
      List(f -> fKind),
      app(app(Type.forAll(List(a -> Kind.Type), Type.TyVar(a))))
    )
    val oneApplication = Type.exists(
      List(f -> fKind),
      app(
        Type.exists(
          List(u -> Kind.Type),
          Type.forAll(List(a -> Kind.Type), Type.TyVar(a))
        )
      )
    )

    assertIdempotent(noUnusedExistential)
    assertIdempotent(oneApplication)
  }

  test("deep quantifier hoisting handles a large covariant application chain") {
    val applicationCount = 4096
    val input = (0 until applicationCount).foldLeft(Type.IntType: Type) { (arg, _) =>
      Type.apply1(Type.ListType, arg)
    }
    val kindOf: Type => Option[Kind] = {
      case Type.ListType => Some(Kind(Kind.Type.co))
      case _             => None
    }

    val once = Type.hoistQuantifiersCovariantDeep(input, kindOf)
    var remaining = once
    var applications = 0
    var done = false
    while (!done) {
      remaining match {
        case Type.TyApply(Type.ListType, arg) =>
          applications += 1
          remaining = arg
        case _ => done = true
      }
    }
    assertEquals(applications, applicationCount)
    assertEquals(remaining, Type.IntType)
  }

  property("deep quantifier hoisting is idempotent on nested covariant applications") {
    forAll(genNestedCovariantHoistBody) { body =>
      val f = quantifierHoistFunction
      val fKind = quantifierHoistFunctionKind
      val closedInput = Type.exists(List(f -> fKind), body)
      val kindOfClosed: Type => Option[Kind] = _ => None
      val kindOfOpen: Type => Option[Kind] = {
        case Type.TyVar(b: Type.Var.Bound) if b === f => Some(fKind)
        case _ => None
      }

      def assertIdempotentAndPreservesFreeVars(
          input: Type,
          kindOf: Type => Option[Kind]
      ): Type = {
        val once = Type.hoistQuantifiersCovariantDeep(input, kindOf)
        val twice = Type.hoistQuantifiersCovariantDeep(once, kindOf)
        assert(twice.sameAs(once), s"expected ${once.show}, got ${twice.show}")
        assertEquals(
          Type.freeBoundTyVars(once :: Nil).toSet,
          Type.freeBoundTyVars(input :: Nil).toSet
        )
        once
      }

      assertEquals(Type.kindOfOption(_ => None)(closedInput), Some(Kind.Type))
      val closedOnce = assertIdempotentAndPreservesFreeVars(closedInput, kindOfClosed)
      assertEquals(Type.kindOfOption(_ => None)(closedOnce), Some(Kind.Type))
      val _ = assertIdempotentAndPreservesFreeVars(body, kindOfOpen)
    }
  }

  test("hoist and pushDown round-trip to hoist normal form") {
    val kindOfFn: Type => Option[Kind] = {
      case tc: Type.TyConst if Type.FnType.unapply(tc).exists(_._2 == 1) =>
        Some(Kind(Kind.Type.contra, Kind.Type.co))
      case _ => None
    }

    forAll(NTypeGen.genDepth03) { t =>
      val hoisted = Type.hoistForAllCovariant(t, kindOfFn)
      val roundTrip = Type.hoistForAllCovariant(
        Type.pushDownForAllCovariant(hoisted, kindOfFn),
        kindOfFn
      )
      assert(
        roundTrip.sameAs(hoisted),
        s"expected ${hoisted.show}, got ${roundTrip.show}"
      )
    }
  }

  test("pushDown and hoist round-trip to pushDown normal form") {
    val kindOfFn: Type => Option[Kind] = {
      case tc: Type.TyConst if Type.FnType.unapply(tc).exists(_._2 == 1) =>
        Some(Kind(Kind.Type.contra, Kind.Type.co))
      case _ => None
    }

    forAll(NTypeGen.genDepth03) { t =>
      val pushed = Type.pushDownForAllCovariant(t, kindOfFn)
      val roundTrip = Type.pushDownForAllCovariant(
        Type.hoistForAllCovariant(pushed, kindOfFn),
        kindOfFn
      )
      assert(
        roundTrip.sameAs(pushed),
        s"expected ${pushed.show}, got ${roundTrip.show}"
      )
    }
  }

  test("pushDownForAllCovariant respects non-covariant arguments") {
    val a = Type.Var.Bound("a")
    val forallList = Type.forAll(
      List(a -> Kind.Type),
      Type.apply1(Type.ListType, Type.TyVar(a))
    )
    val invariantListKind: Type => Option[Kind] = {
      case tc: Type.TyConst if tc == Type.ListType =>
        Some(Kind(Kind.Type.in))
      case _ => None
    }

    val pushed = Type.pushDownForAllCovariant(forallList, invariantListKind)
    assert(
      pushed.sameAs(forallList),
      s"expected no pushdown for invariant arg: ${Type.typeParser.render(pushed)}"
    )
  }

  test("freeBoundVar doesn't change by applyAll") {
    forAll(NTypeGen.genDepth03, Gen.listOf(NTypeGen.genDepth03)) { (ts, args) =>
      val applied = Type.applyAll(ts, args)
      val free0 = Type.freeBoundTyVars(ts :: args)
      val free1 = Type.freeBoundTyVars(applied :: Nil)
      assert(
        free1.toSet === free0.toSet,
        s"applied = ${Type.typeParser.render(applied)}, (${Type.typeParser
            .render(ts)})[${args.iterator.map(Type.typeParser.render(_)).mkString(", ")}]})"
      )
    }
  }

  test("substituteVar avoids capture") {
    import Type.Var.Bound
    val a = Bound("a")
    val b = Bound("b")
    val t =
      Type.forAll(
        NonEmptyList.of((a, Kind.Type)),
        Type.TyVar(b)
      )
    val sub = Type.substituteVar(t, Map[Type.Var, Type](b -> Type.TyVar(a)))

    assertEquals(Type.freeBoundTyVars(sub :: Nil), List(a))
  }

  test("renameMetaAndSkolemsToBounds rewrites through quantifiers") {
    import Type.Var.Bound

    val a = Bound("a")
    val b = Bound("b")
    val x = Bound("x")
    val y = Bound("y")
    val meta =
      Type.Meta(
        Kind.Type,
        100001L,
        existential = false,
        level = 0,
        RefSpace.constRef(Option.empty)
      )
    val skolem = Type.Var.Skolem("sk", Kind.Type, existential = false, 100002L)

    val tpe =
      Type.forAll(
        NonEmptyList.one((a, Kind.Type)),
        Type.exists(
          NonEmptyList.one((b, Kind.Type)),
          Type.TyApply(Type.TyVar(skolem), Type.TyMeta(meta))
        )
      )

    val renamed =
      Type.renameMetaAndSkolemsToBounds(
        tpe,
        Map(meta -> x),
        Map(skolem -> y)
      )
    val expected =
      Type.forAll(
        NonEmptyList.one((a, Kind.Type)),
        Type.exists(
          NonEmptyList.one((b, Kind.Type)),
          Type.TyApply(Type.TyVar(y), Type.TyVar(x))
        )
      )

    assertEquals(renamed, expected)

    // and an exists over a forall, which keeps its order
    val existsOverForall =
      Type.exists(
        NonEmptyList.one((b, Kind.Type)),
        Type.forAll(
          NonEmptyList.one((a, Kind.Type)),
          Type.TyApply(Type.TyVar(skolem), Type.TyMeta(meta))
        )
      )
    assertEquals(
      Type.renameMetaAndSkolemsToBounds(existsOverForall, Map(meta -> x), Map(skolem -> y)),
      Type.exists(
        NonEmptyList.one((b, Kind.Type)),
        Type.forAll(
          NonEmptyList.one((a, Kind.Type)),
          Type.TyApply(Type.TyVar(y), Type.TyVar(x))
        )
      )
    )
  }

  test("types are well ordered") {
    forAll(NTypeGen.genDepth03, NTypeGen.genDepth03, NTypeGen.genDepth03) {
      dev.bosatsu.OrderingLaws.law(_, _, _)
    }
  }

  test("sameAs is transitive") {
    val g = NTypeGen.genDepth03
    forAll(g, g, g) { (a, b, c) =>
      if (a.sameAs(b)) {
        assertEquals(a.sameAs(c), b.sameAs(c))
      }
    }
  }

  test("a.sameAs(b) == (normalize(a) == normalize(b))") {
    val g = NTypeGen.genDepth03
    forAll(g, g) { (a, b) =>
      assertEquals(a.sameAs(b), (Type.normalize(a) == Type.normalize(b)))
    }
  }

  test("sameAs if and only if Blake3 hashes are equal") {
    val g = NTypeGen.genDepth03
    forAll(g, g) { (a, b) =>
      val ah = Hashable.hash(Algo.blake3Algo, a).hash
      val bh = Hashable.hash(Algo.blake3Algo, b).hash
      assertEquals(
        a.sameAs(b),
        ah.hex == bh.hex,
        s"sameAs/hash mismatch for ${Type.typeParser.render(a)} and ${Type.typeParser.render(b)} with hashes ${ah.hex} / ${bh.hex}"
      )
    }
  }

  test("Blake3 hash for exists type is stable (simple golden)") {
    val t = parse("exists a. a -> a")
    val tRenamed = parse("exists x. x -> x")
    val expected =
      "de88397010f29295c2c7a3adb9200b709a08aea28f853dab0359c6132925bec0"
    val hashT = Hashable.hash(Algo.blake3Algo, t).hash.hex
    val hashTRenamed = Hashable.hash(Algo.blake3Algo, tRenamed).hash.hex

    assertEquals(hashT, expected)
    assertEquals(hashTRenamed, expected)
  }

  test("Blake3 hash for exists type is stable (nested quantifier golden)") {
    val t = parse("forall z. exists a, b. (a -> z) -> (b -> z)")
    val tRenamed = parse("forall q. exists y, x. (y -> q) -> (x -> q)")
    val expected =
      "40c1750a4f97e5d050f510e7d6aef4a1187c43ae331c62fad9e938f831e52d22"
    val hashT = Hashable.hash(Algo.blake3Algo, t).hash.hex
    val hashTRenamed = Hashable.hash(Algo.blake3Algo, tRenamed).hash.hex

    assertEquals(hashT, expected)
    assertEquals(hashTRenamed, expected)
  }

  test("same as doesn't care about quant var order") {
    assert(parse("forall a, b. a -> b").sameAs(parse("forall b, a. a -> b")))
    assert(parse("exists a, b. a -> b").sameAs(parse("exists b, a. a -> b")))
  }

  test("normalization never throws") {
    val prop = forAll(NTypeGen.genDepth03) { t =>
      assert(t.sameAs(Type.normalize(t)))
    }

    {
      import Type._
      import Var.Bound
      import dev.bosatsu.Variance._
      import dev.bosatsu.Kind.{Arg, Cons, Type => KType}

      val qt1 = Type.forAll(
        NonEmptyList(
          (
            Bound("qsnMgkhqY"),
            Cons(
              Arg(Covariant, Cons(Arg(Covariant, KType), KType)),
              Cons(Arg(Phantom, KType), KType)
            )
          ),
          List(
            (
              Bound("u"),
              Cons(
                Arg(Contravariant, KType),
                Cons(Arg(Invariant, KType), KType)
              )
            )
          )
        ),
        Type.exists(
          NonEmptyList(
            (
              Bound("nack"),
              Cons(
                Arg(Invariant, Cons(Arg(Phantom, KType), KType)),
                Cons(Arg(Phantom, KType), KType)
              )
            ),
            List(
              (
                Bound("u"),
                Cons(
                  Arg(Contravariant, Cons(Arg(Contravariant, KType), KType)),
                  Cons(Arg(Contravariant, KType), KType)
                )
              ),
              (
                Bound("vHxbikOne"),
                Cons(
                  Arg(Invariant, Cons(Arg(Covariant, KType), KType)),
                  Cons(Arg(Contravariant, KType), KType)
                )
              ),
              (
                Bound("jofpdjgp"),
                Cons(Arg(Covariant, Cons(Arg(Phantom, KType), KType)), KType)
              ),
              (
                Bound("r"),
                Cons(
                  Arg(Invariant, Cons(Arg(Covariant, KType), KType)),
                  Cons(Arg(Invariant, KType), KType)
                )
              )
            )
          ),
          TyVar(Bound("u"))
        )
      )

      val qt2 = Type.exists(
        NonEmptyList(
          (
            Bound("chajb"),
            Cons(
              Arg(Contravariant, Cons(Arg(Covariant, KType), KType)),
              Cons(Arg(Contravariant, KType), KType)
            )
          ),
          List(
            (
              Bound("e"),
              Cons(
                Arg(Invariant, Cons(Arg(Phantom, KType), KType)),
                Cons(Arg(Phantom, KType), Cons(Arg(Phantom, KType), KType))
              )
            ),
            (
              Bound("vg"),
              Cons(
                Arg(Phantom, Cons(Arg(Phantom, KType), KType)),
                Cons(Arg(Phantom, KType), KType)
              )
            ),
            (
              Bound("vvki"),
              Cons(
                Arg(
                  Contravariant,
                  Cons(Arg(Phantom, KType), Cons(Arg(Phantom, KType), KType))
                ),
                KType
              )
            ),
            (
              Bound("e"),
              Cons(
                Arg(Invariant, Cons(Arg(Invariant, KType), KType)),
                Cons(Arg(Phantom, KType), KType)
              )
            )
          )
        ),
        TyVar(Bound("e"))
      )

      val regressions: List[Type] =
        qt1 ::
          qt2 ::
          Nil

      regressions.foreach { t =>
        val normt = Type.normalize(t)
        def show(t: Type): String =
          Type.typeParser.render(t)

        val normt2 = Type.normalize(normt)
        assertEquals(
          normt,
          normt2,
          s"${show(normt)} normalizes to ${show(normt2)}"
        )
        assert(t.sameAs(normt), s"${show(t)}.sameAs(${show(normt)}) == false")
      }

      val (_, _, qt1In) = Type.splitQuantifiers(qt1)
      assertEquals(Type.freeBoundTyVars(qt1In :: Nil), List(Bound("u")))
    }
    prop
  }

  test("normalization is idempotent") {
    forAll(NTypeGen.genDepth03) { t =>
      val n1 = Type.normalize(t)
      val n2 = Type.normalize(n1)
      assertEquals(n2, n1)
    }
  }

  test("prefix blocks alternate, and quantifying them again gives the same type") {
    forAll(NTypeGen.genDepth03) { t =>
      val (blocks, body) = Type.prefix(t)
      blocks.iterator.zip(blocks.iterator.drop(1)).foreach { case ((q1, _), (q2, _)) =>
        assert(q1 != q2, s"adjacent blocks of one quantifier in $t")
      }
      assert(Type.quantifyPrefix(blocks, body).sameAs(t))
      assert(Type.quantifyPrefixUsed(blocks, body).sameAs(t))
    }
  }

  test("we can parse types") {
    def law(t: Type) = {
      val str = Type.fullyResolvedDocument.document(t).render(80)
      assertEquals(
        Type.fullyResolvedParser.parseAll(str),
        Right(t),
        s"$str != $t"
      )
    }

    val propRoundTrip = forAll(NTypeGen.genDepth03)(law(_))

    val propSkolem =
      forAll(NTypeGen.lowerIdent, Gen.choose(Long.MinValue, Long.MaxValue)) {
        (b, id) =>
          val str = "$" + b + "$" + id.toString
          val tpe = parse(str)
          law(tpe)
          tpe match {
            case Type.TyVar(Type.Var.Skolem(b1, k1, _, i1)) =>
              assertEquals((b1, k1, i1), (b, Kind.Type, id))
            case other => fail(other.toString)
          }
      }

    val propMeta = forAll { (l: Long) =>
      assertEquals(
        parse("?" + l.toString).asInstanceOf[Type.TyMeta].toMeta.id,
        l
      )
    }
    Prop.all(propRoundTrip, propSkolem, propMeta)
  }

  test("test all binders") {
    assertEquals(
      Type.allBinders.filter(_.name.startsWith("a")).take(100).map(_.name),
      ("a" #:: LazyList.iterate(0)(_ + 1).map(i => s"a$i")).take(100)
    )
  }

  test("tyVarBinders is identity for Bound") {
    forAll(Gen.listOf(NTypeGen.lowerIdent), NTypeGen.genDepth03) { (vs, t) =>
      val vsD = vs.distinct
      val bs = vsD.map(Type.Var.Bound(_))
      val fa = Type.forAll(bs.map((_, Kind.Type)), t)
      val binders = Type.tyVarBinders(fa :: Nil)
      assert(bs.toSet.subsetOf(binders), s"bs = $bs, binders = $binders")
    }
  }

  test("if Type.hasNoVars then freeVars is empty") {
    forAll(NTypeGen.genDepth03) { t =>
      assertEquals(Type.hasNoVars(t), Type.freeTyVars(t :: Nil).isEmpty)
    }
  }

  test("if Type.hasNoUnboundVars then freeBoundTyVars is empty") {
    forAll(NTypeGen.genDepth03) { t =>
      assertEquals(
        Type.hasNoUnboundVars(t),
        Type.freeBoundTyVars(t :: Nil).isEmpty
      )
    }
  }

  test("hasNoVars fully recurses") {
    def allTypesIn(t: Type): List[Type] =
      t match {
        case f @ Type.ForAll(bounds, in) =>
          // filter bounds out, since they are shadowed
          val boundSet = bounds.toList.iterator.map(_._1).toSet[Type.Var]
          f :: (allTypesIn(in).filterNot { it =>
            val frees = Type.freeTyVars(it :: Nil).toSet
            // if we intersect, this is not a legit type to consider
            (boundSet & frees).nonEmpty
          })
        case t @ Type.TyApply(a, b) => t :: allTypesIn(a) ::: allTypesIn(b)
        case other                  => other :: Nil
      }

    def law(t: Type) = {
      val allT = allTypesIn(t)
      val hnv = Type.hasNoVars(t)

      if (hnv) assert(allT.forall(Type.hasNoVars), "hasNoVars == true")
      else assert(allT.exists(t => !Type.hasNoVars(t)), "hasNoVars == false")
    }

    val prop = forAll(NTypeGen.genDepth03)(law)

    val pastFails =
      List(
        Type.forAll(
          NonEmptyList.of(
            (Type.Var.Bound("x"), Kind.Type),
            (Type.Var.Bound("ogtumm"), Kind.Type),
            (Type.Var.Bound("t"), Kind.Type)
          ),
          Type.TyVar(Type.Var.Bound("x"))
        ),
        Type.forAll(
          NonEmptyList.of((Type.Var.Bound("a"), Kind.Type)),
          Type.TyVar(Type.Var.Bound("a"))
        )
      )

    pastFails.foreach(law)
    prop
  }

  test("Type.freeTyVars is empty for ForAll fully bound") {
    val fa = parse("forall a. a")
    assert(Type.freeTyVars(fa :: Nil).isEmpty)

    val fb = parse("forall a. a -> Bosatsu/Predef::Int")
    assert(Type.freeTyVars(fb :: Nil).isEmpty)
  }

  test("Type.freeTyVars is left to right for functions") {
    val ba = Type.Var.Bound("a")
    val bb = Type.Var.Bound("b")

    val ta = Type.TyVar(ba)
    val tb = Type.TyVar(bb)
    val fb = Type.Fun(NonEmptyList.one(ta), tb)
    assertEquals(Type.freeTyVars(fb :: ta :: Nil), List(ba, bb))
    assertEquals(Type.freeTyVars(fb :: tb :: Nil), List(ba, bb))
  }

  test("types are in order in freeTyVars") {
    forAll(NTypeGen.genDepth03, NTypeGen.genDepth03) { (t1, t2) =>
      val left = Type.freeTyVars(t1 :: Nil)
      val right = Type.freeTyVars(t2 :: Nil)
      val both = Type.freeTyVars(t1 :: t2 :: Nil)

      assertEquals((left.toSet | right.toSet), both.toSet)
      assertEquals(left ::: (right.filterNot(left.toSet)), both)
    }
  }

  def genSubs(depth: Int): Gen[Map[Type.Var, Type]] = {
    val pair = Gen.zip(
      NTypeGen.genBound,
      NTypeGen.genDepth(depth, Some(NTypeGen.genConst))
    )
    Gen.mapOf(pair)
  }

  test("substitute is a no-op if none of the substitutions are free") {
    forAll(NTypeGen.genDepth03, genSubs(3)) { (t, subs) =>
      val subs1 = subs -- Type.freeBoundTyVars(t :: Nil)
      assertEquals(Type.substituteVar(t, subs1), t)
    }
  }

  test("substitute is idempotent") {
    def law(t: Type, subs0: Map[Type.Var, Type]) = {
      /*
       * subs is only idempotent if none of
       * the free variables are also keys to the substitution
       */
      val allFrees = Type.freeTyVars(subs0.values.toList).toSet
      val subs = subs0.filterNot { case (k, _) => allFrees(k) }
      val t1 = Type.substituteVar(t, subs)
      val t2 = Type.substituteVar(t1, subs)
      assertEquals(t2, t1)
    }

    val prop = forAll(NTypeGen.genDepth03, genSubs(3))(law)

    val ba: Type.Var = Type.Var.Bound("a")

    val pastFails = List(
      // this is an illegitmate substitution, but the law needs to be robust to it
      (Type.TyVar(ba), Map(ba -> Type.TyApply(Type.TyVar(ba), Type.TyVar(ba))))
    )

    pastFails.foreach { case (t, s) => law(t, s) }
    prop
  }

  test("after substitution, none of the keys are free") {
    def law(t: Type, subs: Map[Type.Var, Type]) = {
      // don't substitute back onto the keys
      val subs1 = subs.filter { case (_, v) =>
        (Type.freeBoundTyVars(v :: Nil).toSet & subs.keySet).isEmpty
      }
      // now subs1 has keys that can be completely removed, so
      // after substitution, those keys should be gone
      val t1 = Type.substituteVar(t, subs1)
      assertEquals(
        (Type.freeBoundTyVars(t1 :: Nil).toSet & subs1.keySet),
        Set.empty
      )
    }

    forAll(NTypeGen.genDepth03, genSubs(3))(law)
  }

  private def substituteInstantiation(in: Type, inst: Type.Instantiation): Type =
    // Apply both maps at once: renaming LHS frees after inserting solved RHS
    // types would also rename RHS variables when the two sides share names.
    Type.substituteVar(
      in,
      (inst.subs.iterator.map { case (b, (_, t)) => (b, t) } ++
        inst.frees.iterator.map { case (b, (_, rhs)) => (b, Type.TyVar(rhs)) })
        .toMap[Type.Var, Type]
    )

  // no forall anywhere, though there can be existentials
  private def hasNoForAll(t: Type): Boolean =
    t match {
      case _: Type.Leaf          => true
      case Type.TyApply(on, arg) => hasNoForAll(on) && hasNoForAll(arg)
      case Type.Exists(_, in)    => hasNoForAll(in)
      case _: Type.ForAll        => false
    }

  test("we can substitute to get an instantiation with only outer rhs foralls") {
    // A single outer quantification can reconstruct RHS foralls only when the
    // matcher does not open any nested RHS foralls.
    val genTarget = NTypeGen.genDepth03.suchThat { t =>
      hasNoForAll(Type.liftUniversals(t)._2)
    }
    forAll(NTypeGen.genDepth03, genTarget) { (t1, t2) =>
      t1 match {
        case Type.ForAll(fas, t) =>
          Type.instantiate(fas.iterator.toMap, t, Map.empty, t2, Map.empty) match {
            case Some(instantiation) =>
              val reconstructed = Type.quantify(
                // `frees` only tracks unsolved LHS variables. A RHS forall
                // variable can also occur inside a solved substitution, so
                // retain the target's binders as well.
                forallList = Type.forallList(t2) :::
                  instantiation.frees.iterator.map { case (_, tup) =>
                    tup.swap
                  }.toList,
                existList = Nil,
                substituteInstantiation(t, instantiation)
              )

              assert(
                reconstructed.sameAs(t2),
                s"from = $t1\nto = $t2\ninstantiation = $instantiation\nreconstructed = $reconstructed"
              )
            case None =>
              ()
          }
        case _ => ()
      }
    }
  }

  test("instantiate substitutions retain rhs forall scope: seed dwwtysev...") {
    val cases = List(
      // Same shape as the reported failure, with shorter names, a known
      // constructor, and valid kinds. The unused inner binders cause `a` to
      // be solved to a whole quantified type containing the outer RHS `v`.
      (
        "forall f: * -> *, a. f[a]",
        "forall v. Bosatsu/Predef::List[forall j, r. exists e. v]",
        Map(
          "f" -> "Bosatsu/Predef::List",
          "a" -> "forall j, r. exists e. v"
        )
      ),
      // The same issue occurs without any unused or nested quantifiers.
      (
        "forall a. Bosatsu/Predef::List[a]",
        "forall v. Bosatsu/Predef::List[Bosatsu/Predef::List[v]]",
        Map("a" -> "Bosatsu/Predef::List[v]")
      )
    )

    cases.foreach { case (fromString, toString, expectedSubs) =>
      val from = parse(fromString)
      val Type.ForAll(fas, in) = from.runtimeChecked
      val to = parse(toString)
      val kindOf = Type.kindOfOption(tc => Type.builtInKinds.get(tc.tpe.toDefined))
      assertEquals(kindOf(from), Some(Kind.Type))
      assertEquals(kindOf(to), Some(Kind.Type))

      val inst = Type
        .instantiate(fas.iterator.toMap, in, Map.empty, to, Map.empty)
        .getOrElse(fail(s"expected instantiation: $fromString to $toString"))
      assertEquals(inst.frees.toList, Nil)
      val subs = inst.subs.iterator.map { case (b, (_, t)) => (b, t) }.toMap
      assertEquals(
        subs,
        expectedSubs.map { case (b, t) => (Type.Var.Bound(b), parse(t)) }
      )

      val substituted = substituteInstantiation(in, inst)
      assertEquals(
        Type.freeBoundTyVars(substituted :: Nil),
        List(Type.Var.Bound("v"))
      )
      // The old property quantified only inst.frees, which is empty here.
      assert(!substituted.sameAs(to))
      val reconstructed = Type.forAll(Type.forallList(to), substituted)
      assert(reconstructed.sameAs(to))
      assert(isSubtype(from, to))
    }
  }

  test("instantiate round-trip preserves rhs names inside solved substitutions") {
    val Type.ForAll(fas, in) = parse("forall a, b. (a, b)").runtimeChecked
    val to = parse("forall a, b. (b, Bosatsu/Predef::List[a])")
    val inst = Type
      .instantiate(fas.iterator.toMap, in, Map.empty, to, Map.empty)
      .getOrElse(fail("expected instantiation with overlapping binder names"))
    assertEquals(inst.frees(Type.Var.Bound("a"))._2, Type.Var.Bound("b"))
    assertEquals(inst.subs(Type.Var.Bound("b"))._2, parse("Bosatsu/Predef::List[a]"))

    val substituted = substituteInstantiation(in, inst)
    assert(substituted.sameAs(parse("(b, Bosatsu/Predef::List[a])")))
    assert(Type.forAll(Type.forallList(to), substituted).sameAs(to))
  }

  test("instantiate regression: forall/exists sameAs round-trip from seed AdQaLIO...") {
    val w = Type.Var.Bound("w")
    val dvhi = Type.Var.Bound("dvhi")
    val qhkmPwusm = Type.Var.Bound("qhkmPwusm")
    val ntyjk4fo = Type.Var.Bound("ntyjk4fo")
    val edz9w = Type.Var.Bound("edz9w")
    val bfjhh = Type.Var.Bound("bfjhh")
    val elm = Type.Var.Bound("elm")

    val c = Variance.Covariant
    val contra = Variance.Contravariant
    val p = Variance.Phantom
    val inv = Variance.Invariant
    val tpe = Kind.Type
    def arr(v: Variance, in: Kind, out: Kind): Kind =
      Kind.Cons(Kind.Arg(v, in), out)

    val kDvhi = arr(contra, tpe, arr(contra, tpe, tpe))
    val kQhkmPwusm = arr(c, tpe, arr(p, tpe, tpe))
    val kNtyjk4fo = arr(c, tpe, tpe)
    val kEdz9wArg =
      arr(
        contra,
        arr(contra, tpe, tpe),
        arr(p, tpe, tpe)
      )
    val kEdz9w =
      arr(
        c,
        kEdz9wArg,
        arr(c, arr(c, tpe, tpe), arr(inv, tpe, tpe))
      )
    val kBfjhh = arr(c, arr(c, tpe, tpe), tpe)
    val kElm = arr(p, tpe, arr(contra, tpe, tpe))

    val existsVars = NonEmptyList.fromListUnsafe(
      List(
        dvhi -> kDvhi,
        qhkmPwusm -> kQhkmPwusm,
        ntyjk4fo -> kNtyjk4fo,
        edz9w -> kEdz9w,
        bfjhh -> kBfjhh,
        elm -> kElm
      )
    )

    val from =
      Type.ForAll(
        NonEmptyList.one(w -> Kind.Type),
        Type.Exists(existsVars, Type.TyVar(w))
      )
    val to: Type = Type.TyVar(w)

    val Type.ForAll(fas, in) = from
    Type.instantiate(fas.iterator.toMap, in, Map.empty, to, Map.empty) match {
      case Some(instantiation) =>
        val t3 = Type.substituteVar(
          in,
          instantiation.subs.iterator.map { case (k, (_, v)) => (k, v) }.toMap
        )
        val t4 = Type.substituteVar(
          t3,
          instantiation.frees.iterator
            .map { case (v1, (_, v2)) => (v1, Type.TyVar(v2)) }
            .toMap
        )
        val t5 = Type.quantify(
          forallList =
            instantiation.frees.iterator.map { case (_, tup) => tup.swap }.toList,
          existList = Nil,
          t4
        )
        assert(t5.sameAs(to))
      case None =>
        ()
    }
  }

  test("some example instantiations") {
    def check(
        forall: String,
        matches: String,
        frees: List[(String, String)],
        subs: List[(String, String)]
    ) = {
      val Type.ForAll(fas, t) = parse(forall).runtimeChecked
      val targ = parse(matches)
      Type.instantiate(fas.iterator.toMap, t, Map.empty, targ, Map.empty) match {
        case Some(instantiation) =>
          assertEquals(instantiation.frees.size, frees.size)
          frees.foreach { case (k, v) =>
            val Type.TyVar(b: Type.Var.Bound) = parse(k).runtimeChecked
            val Type.TyVar(vb: Type.Var.Bound) = parse(v).runtimeChecked
            assertEquals(instantiation.frees(b)._2, vb)
          }

          val subMap = instantiation.subs
          assertEquals(subMap.size, subs.size)
          subs.foreach { case (k, v) =>
            val Type.TyVar(b: Type.Var.Bound) = parse(k).runtimeChecked
            assertEquals(subMap(b)._2, parse(v))
          }
        case None =>
          fail(s"could not instantitate: $forall to $matches")
      }
    }

    def noSub(forall: String, matches: String) = {
      val Type.ForAll(fas, t) = parse(forall).runtimeChecked
      val targ = parse(matches)
      val res = Type.instantiate(fas.iterator.toMap, t, Map.empty, targ, Map.empty)
      assertEquals(res, None)
    }

    check(
      "forall a. a",
      "Bosatsu/Predef::Int",
      Nil,
      List("a" -> "Bosatsu/Predef::Int")
    )
    check(
      "forall a. a -> a",
      "Bosatsu/Predef::Int -> Bosatsu/Predef::Int",
      Nil,
      List("a" -> "Bosatsu/Predef::Int")
    )
    check(
      "forall a. a -> Bosatsu/Predef::Foo[a]",
      "Bosatsu/Predef::Int -> Bosatsu/Predef::Foo[Bosatsu/Predef::Int]",
      Nil,
      List("a" -> "Bosatsu/Predef::Int")
    )
    check(
      "forall a. Bosatsu/Predef::Option[a]",
      "Bosatsu/Predef::Option[Bosatsu/Predef::Int]",
      Nil,
      List("a" -> "Bosatsu/Predef::Int")
    )

    check("forall a. a", "forall a. a", Nil, List("a" -> "forall a. a"))

    check(
      "forall a, b. a -> b",
      "forall c. c -> Bosatsu/Predef::Int",
      List("a" -> "c"),
      List("b" -> "Bosatsu/Predef::Int")
    )

    check(
      "forall a, b. T::Cont[a, b]",
      "forall a. T::Cont[a, T::Foo]",
      List("a" -> "a"),
      List("b" -> "T::Foo")
    )

    noSub("forall a, b. T::Cont[a, b]", "forall a: * -> *. T::Cont[a, T::Foo]")
    check(
      "forall a. T::Box[a]",
      "forall a. T::Box[T::Opt[a]]",
      Nil,
      List("a" -> "T::Opt[a]")
    )

    check("forall a. T::Foo[a, a]", "forall b. T::Foo[b, b]", List("a" -> "b"), Nil)
  }

  test("instantiate/subsumption depends on having kind information") {
    val fromStr = "forall a, b. (a, b)"
    val toStr = "(Bosatsu/Predef::Bool, Bosatsu/Predef::Option[Bosatsu/Predef::Int])"

    val Type.ForAll(fas, in) = parse(fromStr).runtimeChecked
    val from = Type.ForAll(fas, in)
    val to = parse(toStr)

    val instantiation =
      Type.instantiate(fas.iterator.toMap, in, Map.empty, to, Map.empty)
    assert(instantiation.nonEmpty, "instantiate should succeed in this case")
    assert(
      !isSubtypeWithKinds(from, to, Type.builtInKinds),
      "without Option kind in the environment, substitutionCheck fails early"
    )
    assert(
      isSubtype(from, to),
      "with Option kind available, this instantiation is a valid subtype witness"
    )
  }

  test("instantiate law: non-subtype implies ill-kinded substitution") {
    forAll(genInstantiateLawCase) { case (from, to, kinds) =>
      val Type.ForAll(fas, in) = from
      Type.instantiate(fas.iterator.toMap, in, Map.empty, to, Map.empty) match {
        case Some(instantiation) =>
          if (!isSubtypeWithKinds(from, to, kinds)) {
            assert(
              hasIllKindedSubstitution(instantiation, kinds),
              s"from = $from, to = $to, instantiation = $instantiation"
            )
          }
        case None =>
          ()
      }
    }
  }

  test("instantiate handles rhs forall shadowing") {
    // Regression guard: instantiate should alpha-rename RHS forall binders
    // that collide with already-in-scope binders instead of failing.
    def ok(from: String, matches: String) = {
      val Type.ForAll(fas, t) = parse(from).runtimeChecked
      val targ = parse(matches)
      val res = Type.instantiate(fas.iterator.toMap, t, Map.empty, targ, Map.empty)
      assert(res.nonEmpty, s"could not instantiate: $from to $matches")
    }

    ok(
      "forall b. Bosatsu/Predef::Option[b]",
      "forall a. forall a. Bosatsu/Predef::Option[a]"
    )

    // the inner forall shadows the outer `a`, and nothing in it escapes
    ok(
      "forall b. (Bosatsu/Predef::Option[b], Bosatsu/Predef::Option[exists z. z])",
      "forall a. (Bosatsu/Predef::Option[a], forall a. Bosatsu/Predef::Option[exists z. z])"
    )
  }

  test("instantiate handles rhs forall shadowing inside tuple") {
    // Regression guard: shadowing inside nested forall in tuple position.
    val Type.ForAll(fas, t) = parse("forall b, c. (b, c)").runtimeChecked
    val targ = parse("forall a. (a, forall a. a)")
    val res = Type.instantiate(fas.iterator.toMap, t, Map.empty, targ, Map.empty)
    assert(res.nonEmpty, s"could not instantiate: $t to $targ")
  }

  test("instantiate rejects lifting inner foralls through function positions") {
    def noUnsoundInstantiation(from: String, to: String): Unit = {
      val fromT = parse(from)
      val toT = parse(to)
      val res = fromT match {
        case Type.ForAll(fas, in) =>
          Type.instantiate(fas.iterator.toMap, in, Map.empty, toT, Map.empty)
        case _ =>
          Type.instantiate(Map.empty, fromT, Map.empty, toT, Map.empty)
      }

      assert(
        res.isEmpty,
        s"unexpected instantiation success:\nfrom = $from\nto = $to\nres = $res"
      )
    }

    // (forall a. a) in function arguments cannot be specialized to Int.
    noUnsoundInstantiation(
      "(forall a. a) -> (forall b. b)",
      "Bosatsu/Predef::Int -> (forall b. b)"
    )

    // Same shape under an outer forall.
    noUnsoundInstantiation(
      "forall b. ((forall a. a) -> b)",
      "forall b. Bosatsu/Predef::Int -> b"
    )

    // Nested function argument position.
    noUnsoundInstantiation(
      "forall b. (((forall a. a) -> b) -> b)",
      "forall b. ((Bosatsu/Predef::Int -> b) -> b)"
    )

    // Invariant context: same function type appears in both argument/result.
    noUnsoundInstantiation(
      "forall b. (((forall a. a) -> b) -> ((forall a. a) -> b))",
      "forall b. ((Bosatsu/Predef::Int -> b) -> (Bosatsu/Predef::Int -> b))"
    )
  }

  test("instantiate keeps argument positions distinct for prog-like types") {
    val Type.ForAll(fromVars, fromIn) =
      parse("forall env, e, r. Bosatsu/Prog::Prog[env, e, r]").runtimeChecked
    val target = parse("Bosatsu/Prog::Prog[x, y, z]")
    val rhsEnv = Map(
      Type.Var.Bound("x") -> Kind.Type,
      Type.Var.Bound("y") -> Kind.Type,
      Type.Var.Bound("z") -> Kind.Type
    )

    val inst =
      Type
        .instantiate(
          fromVars.iterator.toMap,
          fromIn,
          Map.empty,
          target,
          rhsEnv
        )
        .getOrElse(
          fail(s"expected instantiate success:\nfrom = $fromIn\nto = $target")
        )

    val env = Type.Var.Bound("env")
    val e = Type.Var.Bound("e")
    val r = Type.Var.Bound("r")
    val x = Type.Var.Bound("x")
    val y = Type.Var.Bound("y")
    val z = Type.Var.Bound("z")

    assertEquals(inst.subs(env)._2, Type.TyVar(x))
    assertEquals(inst.subs(e)._2, Type.TyVar(y))
    assertEquals(inst.subs(r)._2, Type.TyVar(z))
    assertNotEquals(inst.subs(e)._2, Type.TyVar(x))
  }

  test("instantiate supports skolem and meta targets for prog-like types") {
    val Type.ForAll(fromVars, fromIn) =
      parse("forall env, e, r. Bosatsu/Prog::Prog[env, e, r]").runtimeChecked
    val targetTemplate = parse("Bosatsu/Prog::Prog[x, y, z]")
    val rhsEnv = Map(
      Type.Var.Bound("x") -> Kind.Type,
      Type.Var.Bound("z") -> Kind.Type
    )

    val e = Type.Var.Bound("e")
    val y = Type.Var.Bound("y")

    val skErr = Type.Var.Skolem("skErr", Kind.Type, existential = false, 99991L)
    val targetSkolem =
      Type.substituteVar(
        targetTemplate,
        Map[Type.Var, Type](y -> Type.TyVar(skErr))
      )
    val skolemInst =
      Type
        .instantiate(
          fromVars.iterator.toMap,
          fromIn,
          Map.empty,
          targetSkolem,
          rhsEnv
        )
        .getOrElse(
          fail(s"expected instantiate success for skolem target: $targetSkolem")
        )
    assertEquals(skolemInst.subs(e)._2, Type.TyVar(skErr))

    val metaErr =
      Type.Meta(
        Kind.Type,
        99992L,
        existential = false,
        level = 0,
        RefSpace.constRef(Option.empty)
      )
    val targetMeta =
      Type.substituteVar(
        targetTemplate,
        Map[Type.Var, Type](y -> Type.TyMeta(metaErr))
      )
    val metaInst =
      Type
        .instantiate(
          fromVars.iterator.toMap,
          fromIn,
          Map.empty,
          targetMeta,
          rhsEnv
        )
        .getOrElse(
          fail(s"expected instantiate success for meta target: $targetMeta")
        )
    assertEquals(metaInst.subs(e)._2, Type.TyMeta(metaErr))
  }

  private def instantiateWithRightExists(
      fromStr: String,
      toStr: String
  ): Type.Instantiation = {
    // Lift top-level RHS existentials into `toVars`. If the RHS is forall +
    // exists and names collide, unshadow the exists first.
    def liftRightExistsForInstantiate(
        toT: Type
    ): (Map[Type.Var.Bound, Kind], Type) =
      toT match {
        case ex: Type.Exists =>
          (ex.vars.iterator.toMap, ex.in)
        case Type.ForAll(fas, in) =>
          in match {
            case ex: Type.Exists =>
              val ex1 = ex.unshadow(fas.iterator.map(_._1).toSet)
              (ex1.vars.iterator.toMap, Type.forAll(fas, ex1.in))
            case _ =>
              fail(s"expected RHS to have top-level exists after foralls: $toT")
          }
        case _ =>
          fail(s"expected RHS to start with exists or forall+exists: $toT")
      }

    val fromT = parse(fromStr)
    val toT0 = parse(toStr)
    val (toVars, toT) = liftRightExistsForInstantiate(toT0)

    val fromVars: Map[Type.Var.Bound, Kind] =
      fromT match {
        case Type.ForAll(fas, _) => fas.iterator.toMap
        case _                   => Map.empty
      }
    val fromBody: Type =
      fromT match {
        case Type.ForAll(_, in) => in
        case t                  => t
      }

    Type.instantiate(fromVars, fromBody, toVars, toT, Map.empty) match {
      case Some(inst) =>
        inst
      case None =>
        val toVarNames = toVars.iterator.map(_._1).map(_.name).toList.sorted
        val toForDebug = toVarNames.mkString(", ")
        fail(
          s"expected instantiation success with rhs-exists solving:\nfrom = $fromStr\nto = $toStr\ntoVars = [$toForDebug]"
        )
    }
  }

  test("instantiate solves rhs existential to concrete type") {
    val inst = instantiateWithRightExists(
      "Bosatsu/Predef::Int",
      "exists a. a"
    )

    val a = Type.Var.Bound("a")
    assertEquals(inst.toSubs(a)._2, parse("Bosatsu/Predef::Int"))
    assert(inst.subs.isEmpty)
    assert(inst.frees.isEmpty)
    assert(inst.toFrees.isEmpty)
  }

  test("instantiate handles endpoint: forall a. a -> a to exists x. x") {
    val Type.ForAll(fromVars, fromIn) = parse("forall a. a -> a").runtimeChecked
    val Type.Exists(toVars, toIn) = parse("exists x. x").runtimeChecked

    val res = Type.instantiate(
      fromVars.iterator.toMap,
      fromIn,
      toVars.iterator.toMap,
      toIn,
      Map.empty
    )

    assert(
      res.nonEmpty,
      s"expected instantiate to solve this endpoint case, got: $res"
    )
  }

  test("instantiate handles endpoint: forall a. a to exists x. x -> x") {
    val Type.ForAll(fromVars, fromIn) = parse("forall a. a").runtimeChecked
    val Type.Exists(toVars, toIn) = parse("exists x. x -> x").runtimeChecked

    val res = Type.instantiate(
      fromVars.iterator.toMap,
      fromIn,
      toVars.iterator.toMap,
      toIn,
      Map.empty
    )

    assert(
      res.nonEmpty,
      s"expected instantiate to solve this endpoint case, got: $res"
    )
  }

  test("instantiate law: rhs exists a. a is always solvable for well-kinded types") {
    val a = Type.Var.Bound("_inst_rhs_top")

    forAll(genValidTypeAndEnv) { case (t, typeEnv) =>
      val kindOfType = kindOfInEnv(typeEnv, t).getOrElse(Kind.Type)
      val (vars, rho) = Type.liftUniversals(t)
      val sub = Type.instantiate(
        vars.toMap,
        rho,
        Map(a -> kindOfType),
        Type.TyVar(a),
        Map.empty
      )
      assert(sub.nonEmpty, s"expected instantiate success for type $t")
    }
  }

  test("instantiate law: lhs forall a. a is always solvable for well-kinded types") {
    val a = Type.Var.Bound("_inst_lhs_bot")

    forAll(genValidTypeAndEnv) { case (t, typeEnv) =>
      val kindOfType = kindOfInEnv(typeEnv, t).getOrElse(Kind.Type)
      // the existentials at the root of t are the right side's to solve
      val (toVars, toT) = t match {
        case Type.Exists(vars, in) => (vars.toList, in)
        case other                 => (Nil, other)
      }
      val sub = Type.instantiate(
        Map(a -> kindOfType),
        Type.TyVar(a),
        toVars.toMap,
        toT,
        Map.empty
      )
      assert(sub.nonEmpty, s"expected instantiate success for type $t")
    }
  }

  test("instantiate solves rhs existential through function shape") {
    val inst = instantiateWithRightExists(
      "Bosatsu/Predef::Int -> Bosatsu/Predef::Int",
      "exists a. a -> Bosatsu/Predef::Int"
    )

    val a = Type.Var.Bound("a")
    assertEquals(inst.toSubs(a)._2, parse("Bosatsu/Predef::Int"))
    assert(inst.subs.isEmpty)
    assert(inst.frees.isEmpty)
    assert(inst.toFrees.isEmpty)
  }

  test("instantiate solves lhs forall and rhs exists under forall") {
    val inst = instantiateWithRightExists(
      "forall b. (b, Bosatsu/Predef::Int)",
      "forall c. exists a. (c, a)"
    )

    val b = Type.Var.Bound("b")
    val c = Type.Var.Bound("c")
    val a = Type.Var.Bound("a")
    assertEquals(inst.frees(b)._2, c)
    assertEquals(inst.toSubs(a)._2, parse("Bosatsu/Predef::Int"))
    assert(inst.subs.isEmpty)
    assert(inst.toFrees.isEmpty)
  }

  test("instantiate rhs exists lifting unshadows collisions") {
    val inst = instantiateWithRightExists(
      "forall c. (c, Bosatsu/Predef::Int)",
      "forall a. exists a. (a, a)"
    )

    val c = Type.Var.Bound("c")
    assertEquals(inst.subs(c)._2, parse("Bosatsu/Predef::Int"))
    assertEquals(inst.toSubs.size, 1)
    val (innerExistsVar, (_, solvedType)) = inst.toSubs.head
    assertNotEquals(innerExistsVar, Type.Var.Bound("a"))
    assertEquals(solvedType, parse("Bosatsu/Predef::Int"))
    assert(inst.frees.isEmpty)
    assert(inst.toFrees.isEmpty)
  }

  private def instantiateParsed(
      fromStr: String,
      toVars: Map[Type.Var.Bound, Kind],
      toStr: String,
      env: Map[Type.Var.Bound, Kind]
  ): Option[Type.Instantiation] = {
    val (fas, fromIn) = Type.liftUniversals(parse(fromStr))
    Type.instantiate(fas.toMap, fromIn, toVars, parse(toStr), env)
  }

  // An exists on both sides whose binders are listed in different orders
  // does not pair binder by binder, but it is the same type once the left
  // variables solved so far are put in.
  test("instantiate matches an exists whose binders are in another order") {
    val u = Type.Var.Bound("u")
    def subs(i: Type.Instantiation): Map[Type.Var.Bound, Type] =
      i.subs.iterator.map { case (v, (_, t)) => (v, t) }.toMap
    assertEquals(
      instantiateParsed(
        "forall t0. (t0, T::Box[exists a, b. (a, (b, t0))])",
        Map.empty,
        "(Bosatsu/Predef::Int, T::Box[exists x, y. (y, (x, Bosatsu/Predef::Int))])",
        Map.empty
      ).map(subs),
      Some(Map(Type.Var.Bound("t0") -> Type.IntType))
    )
    // t0 is u, a variable the right side solves for and leaves free
    assertEquals(
      instantiateParsed(
        "forall t0. (t0, T::Box[exists a, b. (a, (b, t0))])",
        Map(u -> Kind.Type),
        "(u, T::Box[exists x, y. (y, (x, u))])",
        Map.empty
      ).map(_.frees.toMap),
      Some(Map(Type.Var.Bound("t0") -> (Kind.Type, u)))
    )
    // but t0 solved to Int is not the right side's String
    assertEquals(
      instantiateParsed(
        "forall t0. (t0, T::Box[exists a, b. (a, (b, t0))])",
        Map.empty,
        "(Bosatsu/Predef::Int, T::Box[exists x, y. (y, (x, Bosatsu/Predef::String))])",
        Map.empty
      ),
      None
    )
  }

  // A left forall whose binder has the name of a variable being solved is
  // matched with that binder rigid, and the outer variable gets its
  // solution back after it.
  test("instantiate keeps a solution past a forall whose binder shadows it") {
    def subs(i: Type.Instantiation): Map[Type.Var.Bound, Type] =
      i.subs.iterator.map { case (v, (_, t)) => (v, t) }.toMap
    assertEquals(
      instantiateParsed(
        "forall a. (a, (forall a. Bosatsu/Predef::Int) -> Bosatsu/Predef::Int)",
        Map.empty,
        "(Bosatsu/Predef::Int, Bosatsu/Predef::Int -> Bosatsu/Predef::Int)",
        Map.empty
      ).map(subs),
      Some(Map(Type.Var.Bound("a") -> Type.IntType))
    )
  }

  test("instantiate substitutes solved left vars before comparing by name") {
    // the left `a` is solved to String, so it can't match the right binder `a`
    assertEquals(
      instantiateParsed(
        "forall a. a -> T::Box[exists b. (a, b)]",
        Map.empty,
        "forall a. Bosatsu/Predef::String -> T::Box[exists b. (a, b)]",
        Map.empty
      ),
      None
    )
    // renaming the right binders gives the same answer
    assertEquals(
      instantiateParsed(
        "forall a. a -> T::Box[exists b. (a, b)]",
        Map.empty,
        "forall q. Bosatsu/Predef::String -> T::Box[exists r. (q, r)]",
        Map.empty
      ),
      None
    )
    // and the solved var is substituted, so this one matches
    val inst = instantiateParsed(
      "forall a. a -> T::Box[exists b. (a, b)]",
      Map.empty,
      "Bosatsu/Predef::String -> T::Box[exists b. (Bosatsu/Predef::String, b)]",
      Map.empty
    )
    assertEquals(
      inst.map(_.subs.iterator.map { case (b, (_, t)) => (b, t) }.toMap),
      Some(Map(Type.Var.Bound("a") -> parse("Bosatsu/Predef::String")))
    )
  }

  test("instantiate doesn't let a nested left forall stand for a right name") {
    // This one would be a valid instantiation of the left `forall a`, but
    // instantiate doesn't track variance: under a function argument the same
    // match would be skolemizing (next test). So it fails and leaves this to
    // the callers' general paths.
    assertEquals(
      instantiateParsed(
        "T::Box[forall a. T::Box[exists b. (a, b)]]",
        Map.empty,
        "T::Box[T::Box[exists b. (a, b)]]",
        Map(Type.Var.Bound("a") -> Kind.Type)
      ),
      None
    )
    // a function that takes a polymorphic value is not one that takes the
    // value at each type
    assertEquals(
      instantiateParsed(
        "((forall a. exists b. (a, b)) -> Bosatsu/Predef::Int) -> Bosatsu/Predef::Int",
        Map.empty,
        "(forall a. (exists b. (a, b)) -> Bosatsu/Predef::Int) -> Bosatsu/Predef::Int",
        Map.empty
      ),
      None
    )
  }

  test("instantiate's renaming while matching keeps right binders off left names") {
    // The inner `forall q` shadows the outer one, so it is renamed while
    // matching, to the first free name: `a`. That must not be the left
    // binder's name, or `(forall a. E[a]) -> Int` would match
    // `forall a. E[a] -> Int` as in the test above.
    assertEquals(
      instantiateParsed(
        "((forall a. exists z. (a, z)) -> Bosatsu/Predef::Int) -> Bosatsu/Predef::Int",
        Map.empty,
        "forall q. (forall q. (exists z. (q, z)) -> Bosatsu/Predef::Int) -> Bosatsu/Predef::Int",
        Map.empty
      ),
      None
    )
  }

  test("instantiate fails when a solution would leave a nested right binder's scope") {
    // `b` matches the first `forall r`; outside it, `r` is another binder
    assertEquals(
      instantiateParsed(
        "forall b. (T::Box[b] -> Bosatsu/Predef::Int) -> ((exists q. (b, q)) -> Bosatsu/Predef::Int)",
        Map.empty,
        "((forall r. T::Box[r]) -> Bosatsu/Predef::Int) -> (forall r. (exists q. (r, q)) -> Bosatsu/Predef::Int)",
        Map.empty
      ),
      None
    )
    assertEquals(
      instantiateParsed(
        "forall b. (T::Box[b] -> Bosatsu/Predef::Int) -> (b -> Bosatsu/Predef::Int)",
        Map.empty,
        "((forall r. T::Box[r]) -> Bosatsu/Predef::Int) -> (forall r. r -> Bosatsu/Predef::Int)",
        Map.empty
      ),
      None
    )
    // a solution naming a nested binder fails even when nothing else uses it
    assertEquals(
      instantiateParsed(
        "forall b, c. (Bosatsu/Predef::Option[b], Bosatsu/Predef::Option[c])",
        Map.empty,
        "forall a. (Bosatsu/Predef::Option[a], forall a. Bosatsu/Predef::Option[a])",
        Map.empty
      ),
      None
    )
    // the outer binders of `to` scope over the whole match
    val inst = instantiateParsed(
      "forall a. a -> a",
      Map.empty,
      "forall b. b -> b",
      Map.empty
    )
    assertEquals(
      inst.map(_.frees.iterator.map { case (v, (_, b)) => (v, b) }.toMap),
      Some(Map(Type.Var.Bound("a") -> Type.Var.Bound("b")))
    )
  }

  test("instantiate keeps a right binder from capturing a free name of `to`") {
    // the left function returns the type it was given, but the right one
    // has to return a Box for every `a`, not just the outer `a`
    assertEquals(
      instantiateParsed(
        "T::Wrap[forall a. T::Box[exists b. (a, b)] -> T::Box[exists b. (a, b)]]",
        Map.empty,
        "T::Wrap[T::Box[exists b. (a, b)] -> (forall a. T::Box[exists b. (a, b)])]",
        Map.empty
      ),
      None
    )
  }

  test("instantiate: an inner right forall shadows a right existential") {
    val x = Type.Var.Bound("x")
    // Box[forall x. Box[x]] holds a Box of every type, not a Box[String]
    assertEquals(
      instantiateParsed(
        "T::Box[T::Box[Bosatsu/Predef::String]]",
        Map(x -> Kind.Type),
        "T::Box[forall x. T::Box[x]]",
        Map.empty
      ),
      None
    )
    // without the shadowing forall, x is the existential and solves
    val inst = instantiateParsed(
      "T::Box[T::Box[Bosatsu/Predef::String]]",
      Map(x -> Kind.Type),
      "T::Box[T::Box[x]]",
      Map.empty
    )
    assertEquals(
      inst.map(_.toSubs.iterator.map { case (b, (_, t)) => (b, t) }.toMap),
      Some(Map(x -> parse("Bosatsu/Predef::String")))
    )
  }

  test("instantiate keeps a left var and a right existential of the same name apart") {
    val a = Type.Var.Bound("a")
    val c = Type.Var.Bound("c")
    // the right existential `a` is solved to the left `T::Box[a]`, and the
    // left `c` to the right existential: so c is T::Box[a], with the left `a`
    val inst = instantiateParsed(
      "forall a, c. (T::Box[a], c)",
      Map(a -> Kind.Type),
      "(a, a)",
      Map.empty
    )
    assertEquals(
      inst.map(i =>
        (
          i.frees.iterator.map { case (b, (_, b1)) => (b, b1) }.toMap,
          i.subs.iterator.map { case (b, (_, t)) => (b, t) }.toMap,
          i.toSubs.iterator.map { case (b, (_, t)) => (b, t) }.toMap
        )
      ),
      Some(
        (
          Map(a -> a),
          Map(c -> parse("T::Box[a]")),
          Map(a -> parse("T::Box[a]"))
        )
      )
    )
  }

  test("instantiate matches a quantifier inside both sides binder by binder") {
    val b = Type.Var.Bound("b")
    def subs(i: Type.Instantiation): Map[Type.Var.Bound, Type] =
      i.subs.iterator.map { case (v, (_, t)) => (v, t) }.toMap
    // t1 and u are binders at the same place, so t1 -> t0 matches u -> b
    assertEquals(
      instantiateParsed(
        "forall t0. T::Box[forall t1. t1 -> t0]",
        Map.empty,
        "T::Box[forall u. u -> b]",
        Map(b -> Kind.Type)
      ).map(subs),
      Some(Map(Type.Var.Bound("t0") -> Type.TyVar(b)))
    )
    assertEquals(
      instantiateParsed(
        "forall t0. T::Box[exists t1. (t1, t0)]",
        Map.empty,
        "T::Box[exists u. (u, b)]",
        Map(b -> Kind.Type)
      ).map(subs),
      Some(Map(Type.Var.Bound("t0") -> Type.TyVar(b)))
    )
    // a forall pairs only with a forall, and an exists with an exists:
    // forall t1. (t1, b) is not exists u. (u, b)
    assertEquals(
      instantiateParsed(
        "forall t0. T::Box[forall t1. (t1, t0)]",
        Map.empty,
        "T::Box[exists u. (u, b)]",
        Map(b -> Kind.Type)
      ),
      None
    )
    assertEquals(
      instantiateParsed(
        "forall t0. T::Box[exists t1. (t1, t0)]",
        Map.empty,
        "T::Box[forall u. (u, b)]",
        Map(b -> Kind.Type)
      ),
      None
    )
    // t0 would have to be the right binder u, outside its scope
    assertEquals(
      instantiateParsed(
        "forall t0. T::Box[forall t1. t1 -> t0]",
        Map.empty,
        "T::Box[forall u. u -> u]",
        Map.empty
      ),
      None
    )
  }

  test("ForAll.unshadow is a no-op without collisions") {
    val genForAll =
      Gen.choose(1, 3).flatMap(d => NTypeGen.genForAll(d, Some(NTypeGen.genConst)))
    val genOtherVars: Gen[Set[Type.Var.Bound]] =
      Gen.listOf(NTypeGen.genBound).map(_.toSet)

    forAll(genForAll, genOtherVars) { (fa, otherVars) =>
      val collides = fa.vars.exists { case (b, _) => otherVars(b) }
      if (!collides) {
        val fa1 = fa.unshadow(otherVars)
        assert(fa1 eq fa)
      }
    }
  }

  test("ForAll.unshadow alpha-renames colliding binders") {
    val a = Type.Var.Bound("a")
    val fa = parse("forall a. a").runtimeChecked match {
      case f: Type.ForAll => f
      case _              => fail("expected a forall")
    }
    val fa1 = fa.unshadow(Set(a))
    val Type.ForAll(vars1, in1) = fa1
    val a1 = vars1.head._1
    assertNotEquals(a1, a)
    assertEquals(in1, Type.TyVar(a1))
    assert(fa1.sameAs(fa), s"expected alpha-equivalent types: $fa1 vs $fa")
  }

  test("ForAll.unshadow avoids capturing free vars in the body") {
    val genForAll =
      Gen.choose(1, 3).flatMap(d => NTypeGen.genForAll(d, Some(NTypeGen.genConst)))

    forAll(genForAll) { fa =>
      val bound0 = fa.vars.iterator.map(_._1).toSet
      val free0 = Type.freeBoundTyVars(fa.in :: Nil).filterNot(bound0).toSet

      // Force alpha-renaming by colliding with all current binders.
      val fa1 = fa.unshadow(bound0)
      val bound1 = fa1.vars.iterator.map(_._1).toSet
      val free1 = Type.freeBoundTyVars(fa1.in :: Nil).filterNot(bound1).toSet

      assertEquals(free1, free0)
      assertEquals(bound1.intersect(free0), Set.empty)
    }
  }

  test("Fun(ts, r) and Fun.unapply are inverses") {
    val genFunParts = for {
      cnt <- Gen.choose(0, Type.FnType.MaxSize - 1)
      head <- NTypeGen.genDepth03
      tail <- Gen.listOfN(cnt, NTypeGen.genDepth03)
      res <- NTypeGen.genDepth03
    } yield (NonEmptyList(head, tail), res)

    forAll(genFunParts) { case (args, res) =>
      val fnType = Type.Fun(args, res)
      fnType match {
        case Type.Fun(args1, res1) =>
          assertEquals(args1, args)
          assertEquals(res1, res)
        case _ =>
          fail(s"fnType didn't match Fun")
      }
    }
  }

  test("ForAll.unshadow always returns a type that is sameAs the original type") {
    val genForAll =
      Gen.choose(1, 3).flatMap(d => NTypeGen.genForAll(d, Some(NTypeGen.genConst)))
    val genOtherVars: Gen[Set[Type.Var.Bound]] =
      Gen.listOf(NTypeGen.genBound).map(_.toSet)

    forAll(genForAll, genOtherVars) { (fa, otherVars) =>
      assert(fa.unshadow(otherVars).sameAs(fa))
    }
  }

  test("freeContravariantForalls frees only the universals on contravariant paths") {
    val kindOf = Type.kindOfOption(tc => Type.builtInKinds.get(tc.tpe.toDefined))
    def free(t: String): (Type, List[(Type.Var.Bound, Kind)]) =
      Type.freeContravariantForalls(parse(t), kindOf, Set(Type.Var.Bound("a")))

    // under one function argument: freed, with a name it was told to avoid
    // left alone
    val (t1, freed1) =
      free("(forall a. a -> a) -> Bosatsu/Predef::Int")
    assertEquals(freed1.length, 1)
    val r = freed1.head._1
    assertNotEquals(r, Type.Var.Bound("a"))
    assertEquals(
      t1,
      parse(s"(${r.name} -> ${r.name}) -> Bosatsu/Predef::Int")
    )

    // under two it is covariant again, and in a result it is too. Under a
    // type whose kind is unknown the variances are unknown, so it stays.
    List(
      "((forall a. a -> a) -> Bosatsu/Predef::Int) -> Bosatsu/Predef::Int",
      "Bosatsu/Predef::Int -> (forall a. a -> a)",
      "forall a. a -> a",
      "T::Unknown[(forall a. a -> a) -> Bosatsu/Predef::Int]"
    ).foreach { t =>
      val (t2, freed2) = free(t)
      assertEquals(freed2, Nil, t)
      assertEquals(t2, parse(t))
    }
  }

  test("unshadow doesn't pick a new name a binder in the body would capture") {
    // seed c8_ciY8ftuiIyHx0mDNmcyLV1eSEAG6hWoX1nItijTD= renamed `o` to `a`
    // here, and the inner `exists a` captured it
    val o = Type.Var.Bound("o")
    parse("forall o. exists a. (a, o)") match {
      case fa: Type.ForAll =>
        val fa1 = fa.unshadow(Set(o))
        assert(fa1.sameAs(fa), s"$fa1 is not $fa")
      case other => fail(s"expected a forall: $other")
    }
    parse("exists o. T::Box[forall a. (a, o)]") match {
      case ex: Type.Exists =>
        val ex1 = ex.unshadow(Set(o))
        assert(ex1.sameAs(ex), s"$ex1 is not $ex")
      case other => fail(s"expected an exists: $other")
    }
  }

  test("Exists.unshadow is a no-op without collisions") {
    val genExists =
      Gen.choose(1, 3).flatMap(d => NTypeGen.genExists(d, Some(NTypeGen.genConst)))
    val genOtherVars: Gen[Set[Type.Var.Bound]] =
      Gen.listOf(NTypeGen.genBound).map(_.toSet)

    forAll(genExists, genOtherVars) { (ex, otherVars) =>
      val collides = ex.vars.exists { case (b, _) => otherVars(b) }
      if (!collides) {
        val ex1 = ex.unshadow(otherVars)
        assert(ex1 eq ex)
      }
    }
  }

  test("Exists.unshadow avoids capturing free vars in the body") {
    val genExists =
      Gen.choose(1, 3).flatMap(d => NTypeGen.genExists(d, Some(NTypeGen.genConst)))

    forAll(genExists) { ex =>
      val bound0 = ex.vars.iterator.map(_._1).toSet
      val free0 = Type.freeBoundTyVars(ex.in :: Nil).filterNot(bound0).toSet

      // Force alpha-renaming by colliding with all current binders.
      val ex1 = ex.unshadow(bound0)
      val bound1 = ex1.vars.iterator.map(_._1).toSet
      val free1 = Type.freeBoundTyVars(ex1.in :: Nil).filterNot(bound1).toSet

      assertEquals(free1, free0)
      assertEquals(bound1.intersect(free0), Set.empty)
    }
  }

  test("Exists.unshadow always returns a type that is sameAs the original type") {
    val genExists =
      Gen.choose(1, 3).flatMap(d => NTypeGen.genExists(d, Some(NTypeGen.genConst)))
    val genOtherVars: Gen[Set[Type.Var.Bound]] =
      Gen.listOf(NTypeGen.genBound).map(_.toSet)

    forAll(genExists, genOtherVars) { (ex, otherVars) =>
      assert(ex.unshadow(otherVars).sameAs(ex))
    }
  }

  test("Quantification.concat is associative") {
    forAll(NTypeGen.genQuant, NTypeGen.genQuant, NTypeGen.genQuant) {
      (a, b, c) =>
        assertEquals(a.concat(b).flatMap(_.concat(c)), b.concat(c).flatMap(a.concat))
    }
  }

  test("Quantification.concat merges only the same quantifier") {
    forAll(NTypeGen.genQuant, NTypeGen.genQuant) { (a, b) =>
      val same = (a, b) match {
        case (TypedExpr.Quantification.ForAll(_), TypedExpr.Quantification.ForAll(_)) => true
        case (TypedExpr.Quantification.Exists(_), TypedExpr.Quantification.Exists(_)) => true
        case _                                                                        => false
      }
      assertEquals(a.concat(b).map(_.vars), Option.when(same)(a.vars ::: b.vars))
    }
  }

  test("genQuantifiers is non-empty and distinct") {
    forAll(NTypeGen.genQuantifiers(NTypeGen.genBound)) { qs =>
      val vars = qs.toList.map(_._1)
      assert(vars.nonEmpty)
      assertEquals(vars.distinct, vars)
    }
  }

  test("genForAll and genExists always use generated binders") {
    val genForAll =
      Gen.choose(1, 3).flatMap(d => NTypeGen.genForAll(d, Some(NTypeGen.genConst)))
    val genExists =
      Gen.choose(1, 3).flatMap(d => NTypeGen.genExists(d, Some(NTypeGen.genConst)))

    val genForAllProp = forAll(genForAll) { fa =>
      val free = Type.freeBoundTyVars(fa.in :: Nil).toSet
      assert(
        fa.vars.toList.forall { case (b, _) => free(b) },
        s"forall binders should all be free in body: $fa"
      )
    }

    val genExistsProp = forAll(genExists) { ex =>
      val free = Type.freeBoundTyVars(ex.in :: Nil).toSet
      assert(
        ex.vars.toList.forall { case (b, _) => free(b) },
        s"exists binders should all be free in body: $ex"
      )
    }

    Prop.all(genForAllProp, genExistsProp)
  }

  test("Type.forAll and Type.exists bind vars selected from free vars") {
    val genTypeWithFreeVars = NTypeGen.genDepth03.map { t =>
      NonEmptyList.fromList(Type.freeBoundTyVars(t :: Nil)) match {
        case Some(free) => (t, free)
        case None       =>
          val b = Type.Var.Bound("_forced_free")
          (Type.apply1(t, Type.TyVar(b)), NonEmptyList.one(b))
      }
    }

    val gen = for {
      (t, free) <- genTypeWithFreeVars
      qs <- NTypeGen.genQuantifiers(Gen.oneOf(free.toList))
    } yield (t, qs)

    forAll(gen) { case (t, qs) =>
      val qset = qs.toList.iterator.map(_._1).toSet
      val free0 = Type.freeBoundTyVars(t :: Nil).toSet
      val expected = free0 -- qset

      val f1 = Type.freeBoundTyVars(Type.forAll(qs.toList, t) :: Nil).toSet
      val e1 = Type.freeBoundTyVars(Type.exists(qs.toList, t) :: Nil).toSet

      assertEquals(f1, expected)
      assertEquals(e1, expected)
    }
  }

  test("Type.forAll and Type.exists can be no-ops with independent quantifiers") {
    val unused = Type.Var.Bound("_unused_quantifier")
    val genUnused = NTypeGen.genQuantifiers(Gen.const(unused))

    forAll(NTypeGen.genDepth03, genUnused) { (t, qs) =>
      val free0 = Type.freeBoundTyVars(t :: Nil).toSet

      val f1 = Type.freeBoundTyVars(Type.forAll(qs.toList, t) :: Nil).toSet
      val e1 = Type.freeBoundTyVars(Type.exists(qs.toList, t) :: Nil).toSet

      assertEquals(f1, free0)
      assertEquals(e1, free0)
    }
  }

  test("unexists/exists | unforall/forall iso") {
    forAll(NTypeGen.genDepth03) {
      case t @ Type.Exists(ps, in) =>
        assertEquals(Type.exists(ps, in), t)
      case t @ Type.ForAll(ps, in) =>
        assertEquals(Type.forAll(ps, in), t)
      case _ => ()
    }
  }
  test("liftUniversals/forAll roundtrips by sameAs") {
    forAll(NTypeGen.genDepth03) { t =>
      val (vars, rho) = Type.liftUniversals(t)
      assert(Type.forAll(vars, rho).sameAs(t))
    }
  }
  test("exists -> unexists") {
    forAll(NTypeGen.genQuantArgs, NTypeGen.genRootType(None)) { (args, t) =>
      Type.exists(args, t) match {
        case Type.Exists(ps, in) =>
          assertEquals(ps.toList, args)
          assertEquals(in, t)
        case notExists =>
          assert(args.isEmpty)
          assertEquals(notExists, t)
      }
    }
  }
  test("forall -> unforall") {
    forAll(NTypeGen.genQuantArgs, NTypeGen.genRootType(None)) { (args, t) =>
      Type.forAll(args, t) match {
        case Type.ForAll(ps, in) =>
          assertEquals(ps.toList, args)
          assertEquals(in, t)
        case notExists =>
          assert(args.isEmpty)
          assertEquals(notExists, t)
      }
    }
  }

  test("tuple syntax looks right") {
    val code = Type.allTupleCode
    (1 to 32).foreach { i =>
      assert(code.contains(s"struct Tuple$i["))
      assert(code.contains(s"Tuple$i(),"))
    }
    List(0, 33).foreach { i =>
      assert(!code.contains(s"struct Tuple$i["))
      assert(!code.contains(s"Tuple$i(),"))
    }
  }

  test("allConsts never throws") {
    forAll(Gen.listOf(NTypeGen.genDepth03)) { ts =>
      assert(Type.allConsts(ts) ne null)
    }
  }

  test("allConsts laws") {
    forAll(NTypeGen.genDepth03) { t =>
      import Type._

      val consts = allConsts(t :: Nil)
      t match {
        case tyc @ TyConst(_) =>
          assertEquals(consts, (tyc :: Nil))
        case (TyVar(_) | TyMeta(_)) =>
          assertEquals(consts, Nil)
        case TyApply(left, right) =>
          assertEquals(consts, Type.allConsts(left :: right :: Nil))
        case Type.ForAll(_, in) =>
          assertEquals(consts, allConsts(in :: Nil))
        case Type.Exists(_, in) =>
          assertEquals(consts, allConsts(in :: Nil))
      }
    }
  }
  test("some example Fun.SimpleUniversal") {
    def check(fn: String, expect: Option[String]) =
      parse(fn) match {
        case Type.Fun.SimpleUniversal((u, args, res)) =>
          val resTpe = Type.forAll(u, Type.Fun(args, res))

          expect match {
            case None =>
              fail(s"$fn resulted in ${Type.typeParser.render(resTpe)}")
            case Some(exTpe) =>
              val exT = parse(exTpe)
              assert(resTpe.sameAs(exT), s"${resTpe}.sameAs($exT) == false")
          }
        case _ =>
          expect match {
            case None        => ()
            case Some(exTpe) =>
              fail(s"$fn is not SimpleUniversal but expected: $exTpe")
          }
      }

    check("forall a. a -> a", Some("forall a. a -> a"))
    check(
      "forall a. a -> Foo::Option[a]",
      Some("forall a. a -> Foo::Option[a]")
    )
    check("forall a. a -> (forall b. b)", Some("forall a, b. a -> b"))
    check(
      "forall a. a -> (forall b. Foo::Option[b])",
      Some("forall a, b. a -> Foo::Option[b]")
    )
    check("forall a. a -> (forall a. a)", Some("forall a, b. a -> b"))
    check(
      "forall a. a -> (forall a, c. a -> c)",
      Some("forall a, b, c. a -> (b -> c)")
    )
  }

  test("rewriteDeep rewrites under an existential") {
    val a = Type.Var.Bound("a")
    val vars = NonEmptyList.one((a, Kind.Type))
    // exists a. Dict[a, Int], rewriting Int to String
    val before =
      Type.Exists(vars, Type.TyApply(Type.TyApply(Type.DictType, Type.TyVar(a)), Type.IntType))
    val head: Type => Type = {
      case t if t == Type.IntType => Type.StrType
      case t                      => t
    }
    val after = Type.rewriteDeep(head)(before)
    val expected =
      Type.Exists(vars, Type.TyApply(Type.TyApply(Type.DictType, Type.TyVar(a)), Type.StrType))
    assert(after.sameAs(expected), s"$after is not $expected")
    // nothing to rewrite keeps the same instance
    assert(Type.rewriteDeep(head)(expected) eq expected)
  }
}
