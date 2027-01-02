package dev.bosatsu

import _root_.bosatsu.{TypedAst => proto}
import cats.data.{Chain, NonEmptyList}
import dev.bosatsu.IorMethods.IorExtension
import dev.bosatsu.codegen.CompilationSource
import dev.bosatsu.hashing.Algo
import dev.bosatsu.library.{
  DecodedLibrary,
  DecodedLibraryWithDeps,
  Name,
  VerifiedLibraryGraph,
  VerifiedLibrarySnapshot,
  Version
}
import dev.bosatsu.rankn.Type
import dev.bosatsu.tool.LibraryInspection
import scala.collection.immutable.SortedMap
import scala.util.Try

import Int64Intrinsics.{Intrinsic, Violation}

class Int64IntrinsicsTest
    extends munit.FunSuite
    with CoreDeclarationGuardHelpers {
  private val coreInt64Src =
    Predef.loadFileInCompile("test_workspace/Int64.bosatsu")

  private val clientName = PackageName.parts("Client")
  private val clientSrc =
    """package Client
      |
      |from Bosatsu/Num/Int64 import Int64, eq_Int64, cmp_Int64
      |
      |export same, before
      |exposes Bosatsu/Num/Int64
      |
      |def same(a: Int64, b: Int64) -> Int: 1 if eq_Int64(a, b) else 0
      |
      |def before(a: Int64, b: Int64) -> Bool: cmp_Int64(a, b) matches LT
      |""".stripMargin

  private def typeCheckErrors(src: String): List[PackageError] =
    typeCheckResult(src :: Nil, Nil).strictToValidated.fold(
      _.toList,
      pm => fail(s"expected type check failure, got: ${pm.toMap.keySet}")
    )

  // True if any node of `expr` satisfies `onExpr` or `onBool`.
  private def exists[A](expr: matchless.Expr[A])(
      onExpr: matchless.Expr[A] => Boolean,
      onBool: matchless.BoolExpr[A] => Boolean
  ): Boolean = {
    def loop(e: matchless.Expr[A]): Boolean =
      onExpr(e) || (e match {
        case matchless.Lambda(captures, _, _, body) =>
          captures.exists(loop) || loop(body)
        case matchless.WhileExpr(cond, effectExpr, _) =>
          loopBool(cond) || loop(effectExpr)
        case matchless.App(fn, args) =>
          loop(fn) || args.exists(loop)
        case matchless.Let(_, value, in) =>
          loop(value) || loop(in)
        case matchless.LetMut(_, in) =>
          loop(in)
        case matchless.If(cond, thenExpr, elseExpr) =>
          loopBool(cond) || loop(thenExpr) || loop(elseExpr)
        case matchless.SwitchVariant(on, _, cases, default) =>
          loop(on) || cases.exists { case (_, branch) => loop(branch) } ||
            default.exists(loop)
        case matchless.Always(cond, thenExpr) =>
          loopBool(cond) || loop(thenExpr)
        case v: matchless.StringSlice[A] => v.inputs.exists(loop)
        case matchless.PrevNat(of) =>
          loop(of)
        case matchless.GetEnumElement(arg, _, _, _, _) =>
          loop(arg)
        case matchless.GetStructElement(arg, _, _) =>
          loop(arg)
        case _ =>
          false
      })

    def loopBool(b: matchless.BoolExpr[A]): Boolean =
      onBool(b) || (b match {
        case matchless.Compare(_, left, _, right) =>
          loop(left) || loop(right)
        case matchless.EqualsNat(arg, _) =>
          loop(arg)
        case matchless.And(left, right) =>
          loopBool(left) || loopBool(right)
        case matchless.CheckVariantSet(arg, _, _, _) =>
          loop(arg)
        case v: matchless.StringTest[A] => v.inputs.exists(loop)
        case matchless.SetMut(_, value) =>
          loop(value)
        case matchless.LetBool(_, value, in) =>
          loop(value) || loopBool(in)
        case matchless.LetMutBool(_, in) =>
          loopBool(in)
        case matchless.TrueConst =>
          false
      })

    loop(expr)
  }

  private def assertBuiltinCompares[K](
      lets: List[(matchless.Name, matchless.Expr[K])]
  ): Unit = {
    val byName = lets.toMap
    List("same" -> Intrinsic.EqInt64, "before" -> Intrinsic.CmpInt64).foreach {
      case (fn, intrinsic) =>
        val expr = byName.getOrElse(
          matchless.Name.parse(fn).get,
          fail(s"missing $fn in ${lets.map(_._1)}")
        )
        assert(
          exists(expr)(
            _ => false,
            {
              case matchless.Compare(matchless.BuiltinCompareDomain.Int64Domain, _, _, _) => true
              case _                               => false
            }
          ),
          s"$fn: $expr"
        )
        assert(
          !exists(expr)(
            {
              case matchless.Global(_, pack, name) =>
                (pack == Int64Intrinsics.packageName) && (name == matchless.Name.fromBindable(intrinsic.name))
              case _ => false
            },
            _ => false
          ),
          s"$fn: $expr"
        )
    }
  }

  test("eq_Int64 and cmp_Int64 lower to the builtin compare through a package map") {
    val pm = typeCheck(coreInt64Src :: clientSrc :: Nil, Nil)
    val compiled = Par.withEC {
      CompilationSource
        .namespace[PackageMap.Typed[Any], Unit](PackageMap.toAnyTyped(pm))
        .compiled
    }
    assertBuiltinCompares(compiled(())(clientName))
  }

  test("eq_Int64 and cmp_Int64 lower to the builtin compare through a decoded library") {
    type Library = DecodedLibraryWithDeps[Algo.Blake3]
    val predef = Package.interfaceOf(PackageMap.predefCompiled)

    // Round trip through the library encoding so the core Int64 also passes
    // the decode-time check.
    def library(
        name: String,
        source: String,
        pack: PackageName,
        deps: List[Library]
    ): Library = {
      val ifaces = predef :: deps.flatMap(_.lib.interfaces)
      val compiled = typeCheck(source :: Nil, ifaces).toMap(pack)
      val version = Version(1, 0, 0)
      val raw = proto.Library(
        name = name,
        descriptor = Some(proto.LibDescriptor(version = Some(version.toProto))),
        exportedIfaces =
          List(ProtoConverter.interfaceToProto(Package.interfaceOf(compiled)).get),
        internalPackages = List(ProtoConverter.packageToProto(compiled).get),
        privateDependencies = deps.map(_.lib.toDep)
      )
      val bytes = raw.toByteArray
      val (exports, packages) =
        ProtoConverter
          .packagesFromProto(raw.exportedIfaces, raw.internalPackages, ifaces)
          .get
      DecodedLibraryWithDeps(
        DecodedLibrary[Algo.Blake3](
          Name(name),
          version,
          Algo.hashBytes[Algo.Blake3](bytes),
          raw,
          exports,
          PackageMap.fromIterable(packages)
        ),
        SortedMap.from(deps.map(d => d.nameVersion -> d))
      )
    }

    val core = library("core_alpha", coreInt64Src, Int64Intrinsics.packageName, Nil)
    val app = library("app", clientSrc, clientName, core :: Nil)
    val compiled = Par.withEC {
      CompilationSource
        .namespace[Library, (Name, Version)](app)
        .compiled
    }
    assertBuiltinCompares(compiled(app.nameVersion)(clientName))
  }

  test("verified graph decoding rejects a malformed serialized Int64 implementation") {
    type ErrorOr[A] = Either[Throwable, A]
    val platform = MemoryMain[ErrorOr].platformIO
    import platform.{canPromiseF, moduleIOMonad}

    val compiled = typeCheck(coreInt64Src :: Nil, Nil).toMap(Int64Intrinsics.packageName)
    val encoded = ProtoConverter.packageToProto(compiled).get
    val eqName = encoded.strings.indexOf("eq_Int64") + 1
    val otherName = encoded.strings.indexOf("int64_to_Int") + 1
    val eqDef = encoded.externalDefs.find(_.name == eqName).get
    val otherDef = encoded.externalDefs.find(_.name == otherName).get
    assert(eqDef.typeOf != otherDef.typeOf)
    val malformedPackage = encoded.copy(
      externalDefs = encoded.externalDefs.map { definition =>
        if (definition.name == eqName) definition.copy(typeOf = otherDef.typeOf)
        else definition
      }
    )
    val version = Version(1, 0, 0)
    val raw = proto.Library(
      name = "core_alpha",
      descriptor = Some(proto.LibDescriptor(version = Some(version.toProto))),
      exportedIfaces = List(ProtoConverter.interfaceToProto(Package.interfaceOf(compiled)).get),
      internalPackages = List(malformedPackage)
    )
    val bytes = raw.toByteArray
    val path = Chain.one("malformed-int64.bosatsu_lib")
    val state = MemoryMain.State.empty
      .withFile(path, MemoryMain.FileContent.Bytes(Bytes.copyFromArray(bytes)))
      .get
    val pins = List(
      s"blake3:${Algo.hashBytes[Algo.Blake3](bytes).hex}",
      s"sha256:${Algo.hashBytes[Algo.Sha256](bytes).hex}"
    )
    val error = VerifiedLibrarySnapshot
      .verify(platform, path, Name("core_alpha"), version, pins)
      .flatMap { snapshot =>
        val context = LibraryInspection.DependencyContext[Chain[String]](Nil)
        VerifiedLibraryGraph.verify(platform, snapshot, context)
      }
      .flatMap(DecodedLibraryWithDeps.decodeVerifiedGraph[MemoryMain.StateF[ErrorOr]])
      .runA(state)
      .swap.toOption.flatMap(err => Option(err.getMessage))
      .getOrElse(fail("expected malformed Int64 implementation to fail decoding"))
    assert(error.contains("eq_Int64"), error)
    assert(error.contains("Int64"), error)
  }

  private def checkSource(src: String): Option[Int64Intrinsics.Mismatch] = {
    // Build the typed package directly so the checker sees what customs sees.
    val pack = Parser.unsafeParse(Package.parser, src)
    val nel = NonEmptyList.one((("test", LocationMap(src)), pack))
    val typed = Par.noParallelism {
      PackageMap
        .typeCheckParsed(nel, Nil, "<predef>", CompileOptions.Default)
        .left
    }
    typed.toList.flatMap(_.toList).collect {
      case PackageError.Int64IntrinsicMismatch(m) => m
    } match {
      case Nil      => None
      case m :: Nil => Some(m)
      case many     => fail(s"expected one mismatch, got: $many")
    }
  }

  test("the core Int64 source passes the intrinsic check") {
    assertEquals(checkSource(coreInt64Src), None)
    val pm = typeCheck(coreInt64Src :: Nil, Nil)
    val pack = pm.toMap(Int64Intrinsics.packageName)
    assertEquals(Int64Intrinsics.checkPackage(pack), None)
    assertEquals(Int64Intrinsics.checkInterface(Package.interfaceOf(pack)), None)
  }

  test("other packages are never checked") {
    val pm = typeCheck(
      "package Fake/Int64\nexport eq_Int64\nexternal def eq_Int64(a: Int, b: Int) -> Int\n" :: Nil,
      Nil
    )
    val pack = pm.toMap(PackageName.parts("Fake", "Int64"))
    assertEquals(Int64Intrinsics.checkPackage(pack), None)
    assertEquals(Int64Intrinsics.checkInterface(Package.interfaceOf(pack)), None)
  }

  test("a source Bosatsu/Num/Int64 must match the core declarations") {
    def violations(src: String): List[Violation] =
      checkSource(src).fold(List.empty[Violation])(_.violations.toList)

    val header = "package Bosatsu/Num/Int64\n"
    assertEquals(
      violations(header + "export Int64\nstruct Int64(value: Int)\n"),
      Violation.Int64NotExternal :: Nil
    )
    assertEquals(
      violations(header + "export Int64\nexternal type Int64[a]\n"),
      Violation.Int64NotExternal :: Nil
    )
    assertEquals(
      violations(header + "export Int64\ntype Int64 = Int\n"),
      Violation.Int64NotExternal :: Nil
    )
    val letEq = checkSource(
      header + "export Int64, eq_Int64\nexternal type Int64\n" +
        "def eq_Int64(a: Int64, b: Int64) -> Bool: True\n"
    ).getOrElse(fail("expected a mismatch"))
    assertEquals(letEq.violations.toList, Violation.NotExternalDef(Intrinsic.EqInt64) :: Nil)
    assert(
      letEq.message.contains(
        "eq_Int64 must be declared `external def` with type (Int64, Int64) -> Bool"
      ),
      letEq.message
    )
    val wrongType = Type.Fun(Type.IntType, Type.IntType)
    assertEquals(
      violations(
        header + "export Int64, int_low_bits_to_Int64\nexternal type Int64\n" +
          "external def int_low_bits_to_Int64(i: Int) -> Int\n"
      ).map {
        case Violation.WrongType(i, found) => (i, found.sameAs(wrongType))
        case other                         => fail(s"unexpected: $other")
      },
      (Intrinsic.IntLowBitsToInt64, true) :: Nil
    )
    assertEquals(
      violations(
        header + "export Int64, add_Int64\nexternal type Int64\n" +
          "external def add_Int64(a: Int64, b: Int) -> Int\n"
      ).collect { case Violation.WrongType(i, _) => i },
      Intrinsic.Add :: Nil
    )
    val letMin = checkSource(
      header + "export Int64, min_value_Int64\nexternal type Int64\n" +
        "external other: Int64\nmin_value_Int64 = other\n"
    ).getOrElse(fail("expected a mismatch"))
    assertEquals(letMin.violations.toList, Violation.NotExternalDef(Intrinsic.MinValue) :: Nil)
    assert(
      letMin.message.contains("min_value_Int64 must be declared `external` with type Int64"),
      letMin.message
    )
    // The conversions between an Int64 and the bits of a Float64 are folded.
    assertEquals(
      violations(
        header + "export Int64, float64_bits_to_Int64, int64_bits_to_Float64\n" +
          "external type Int64\n" +
          "external def float64_bits_to_Int64(f: Int) -> Int64\n" +
          "def int64_bits_to_Float64(bits: Int64) -> Float64: 0.0\n"
      ).map {
        case Violation.WrongType(i, _)   => (i, "type")
        case Violation.NotExternalDef(i) => (i, "def")
        case other                       => fail(s"unexpected: $other")
      }.toSet,
      Set[(Intrinsic, String)](
        (Intrinsic.Float64BitsToInt64, "type"),
        (Intrinsic.Int64BitsToFloat64, "def")
      )
    )
    // Names that are not intrinsics are unconstrained.
    assertEquals(
      violations(
        header + "export Int64, popcount_Int64\nexternal type Int64\n" +
          "external def popcount_Int64(a: Int64, b: Int) -> Int\n"
      ),
      Nil
    )
  }

  test("the source diagnostic names the package, binding and expected type") {
    val errs = typeCheckErrors(
      "package Bosatsu/Num/Int64\nexport Int64, cmp_Int64\nexternal type Int64\n" +
        "external def cmp_Int64(a: Int64, b: Int64) -> Bool\n"
    )
    val mismatch = errs.collect { case e: PackageError.Int64IntrinsicMismatch => e }
    assertEquals(mismatch.length, 1, errs)
    assert(!PackageError.isPostponable(mismatch.head))
    val msg = mismatch.head.message(Map.empty, LocationMap.Colorize.None)
    assert(msg.contains("package Bosatsu/Num/Int64"), msg)
    assert(
      msg.contains("cmp_Int64 must have type (Int64, Int64) -> Comparison, found (Int64, Int64) -> Bool"),
      msg
    )
  }

  test("a local Bool is rendered so it differs from the Predef Bool") {
    val mismatch = checkSource(
      "package Bosatsu/Num/Int64\nexport Int64, Bool(), eq_Int64\nexternal type Int64\n" +
        "enum Bool: F, T\nexternal def eq_Int64(a: Int64, b: Int64) -> Bool\n"
    ).getOrElse(fail("expected a mismatch"))
    assert(
      mismatch.message.contains(
        "eq_Int64 must have type (Int64, Int64) -> Bosatsu/Predef::Bool, found (Int64, Int64) -> Bool"
      ),
      mismatch.message
    )
  }

  private def renamedToInt64(src: String): (proto.Interface, proto.Package) =
    renamedArtifacts(Int64Intrinsics.packageName, src)

  private def assertDecodeRejects[A](result: Try[A], expected: String): Unit =
    assertDecodeRejects(Int64Intrinsics.packageName, result, expected)

  test("decoding a Bosatsu/Num/Int64 package or interface that differs from core fails") {
    val (iface, impl) = renamedToInt64(
      "package Bosatsu/Num/Int64\nexport Int64, eq_Int64\nexternal type Int64\n" +
        "external def eq_Int64(a: Int64, b: Int64) -> Int\n"
    )
    val expected = "eq_Int64 must have type (Int64, Int64) -> Bool, found (Int64, Int64) -> Int"
    assertDecodeRejects(ProtoConverter.packagesFromProto(Nil, impl :: Nil), expected)
    assertDecodeRejects(ProtoConverter.interfaceFromProto(iface), expected)
  }

  test("Int64 shifts require Int64 counts in source, packages and interfaces") {
    List(Intrinsic.ShiftLeft, Intrinsic.ShiftRight, Intrinsic.ShiftRightUnsigned)
      .foreach { shift =>
        val name = shift.name.sourceCodeRepr
        val src =
          s"""package Bosatsu/Num/Int64
             |export Int64, $name
             |external type Int64
             |external def $name(a: Int64, n: Int) -> Int64
             |""".stripMargin
        val expected =
          s"$name must have type (Int64, Int64) -> Int64, found (Int64, Int) -> Int64"
        assert(checkSource(src).exists(_.message.contains(expected)), name)
        val (iface, impl) = renamedToInt64(src)
        assertDecodeRejects(
          ProtoConverter.packagesFromProto(Nil, impl :: Nil, Nil),
          expected
        )
        assertDecodeRejects(ProtoConverter.interfaceFromProto(iface), expected)
      }
  }

  test("decoding an interface whose Int64 is not an external type fails") {
    List(
      "export Int64()\nstruct Int64(value: Int)\n",
      "export Int64\nexternal type Int64[a]\n",
      "export Int64\ntype Int64 = Int\n"
    ).foreach { body =>
      val (iface, _) = renamedToInt64("package Bosatsu/Num/Int64\n" + body)
      assertDecodeRejects(
        ProtoConverter.interfaceFromProto(iface),
        "Int64 must be declared `external type Int64`"
      )
    }
  }

  test("decoding the core Int64 package and interface succeeds") {
    val pack = typeCheck(coreInt64Src :: Nil, Nil).toMap(Int64Intrinsics.packageName)
    val iface = ProtoConverter.interfaceToProto(Package.interfaceOf(pack)).get
    val impl = ProtoConverter.packageToProto(pack).get
    assert(ProtoConverter.packagesFromProto(Nil, impl :: Nil).isSuccess)
    assert(ProtoConverter.interfaceFromProto(iface).isSuccess)
  }

  test("reuse the signed or unsigned order that works for every recursive call") {
    TestUtils.runBosatsuTest(
      List(coreInt64Src, """package Client
        |from Bosatsu/Num/Int64 import (
        |  Int64, add_Int64, sub_Int64 as dec, cmp_Int64, eq_Int64, int64_to_Int,
        |  shift_right_unsigned_Int64, shift_right_Int64, shift_left_Int64,
        |  min_value_Int64, max_value_Int64, int_low_bits_to_Int64 as narrow,
        |  div_Int64, mul_Int64, mod_Int64, int_to_Int64,
        |)
        |
        |def down(n: Int64) -> Int64:
        |  loop n:
        |    if eq_Int64(n, min_value_Int64): n
        |    else: down(dec(n, 1i64))
        |
        |def up(n: Int64) -> Int64:
        |  loop n:
        |    if cmp_Int64(n, max_value_Int64) matches LT: up(add_Int64(n, 1i64))
        |    else: n
        |
        |def unsigned_down(n: Int64) -> Int64:
        |  loop n:
        |    case 0i64: n
        |    else: unsigned_down(dec(n, 1i64))
        |
        |def unsigned_up(n: Int64) -> Int64:
        |  loop n:
        |    case -1i64: n
        |    else: unsigned_up(add_Int64(n, 1i64))
        |
        |def keep_both(n: Int64) -> Int64:
        |  loop n:
        |    case 2i64: keep_both(1i64)
        |    case -1i64: keep_both(0i64)
        |    else: n
        |
        |def pair(x: Int64, y: Int64) -> Int64:
        |  loop (x, y):
        |    if cmp_Int64(x, 0i64) matches GT: pair(dec(x, 1i64), -2i64)
        |    if cmp_Int64(y, 0i64) matches LT: pair(x, add_Int64(y, 1i64))
        |    else: y
        |
        |def groups(n: Int64, count: Int) -> Int:
        |  loop n:
        |    case _:
        |      match shift_right_unsigned_Int64(n, 7i64):
        |        case 0i64: count
        |        case rest: groups(rest, count.add(1))
        |
        |def halve(n: Int64) -> Int64:
        |  loop n:
        |    if cmp_Int64(n, 0i64) matches GT: halve(div_Int64(n, 2i64))
        |    else: n
        |
        |def via_int(n: Int64) -> Int64:
        |  loop n:
        |    if cmp_Int(int64_to_Int(n), 0) matches GT:
        |      via_int(narrow(int64_to_Int(n).sub(1)))
        |    else: n
        |
        |def steps(n: Int64) -> Int64:
        |  loop n:
        |    case 8i64: steps(shift_left_Int64(n, -1i64))
        |    case 4i64: steps(shift_right_Int64(n, 1i64))
        |    case 2i64: steps(mod_Int64(n, 2i64))
        |    case 0i64: n
        |    else: steps(mul_Int64(n, 0i64)) if cmp_Int64(n, 0i64) matches GT else n
        |
        |def operator -(x, y): dec(x, y)
        |def nested(n: Int64, xs: List[Int]) -> Int64:
        |  recur (n, xs):
        |    case (0i64, _): n
        |    case (_, [_, *tail]):
        |      def visit(rest): nested(dec(n, 1i64), rest)
        |      visit(tail)
        |    else: n
        |
        |def checked(n: Int64) -> Int64:
        |  loop n:
        |    case _:
        |      match int_to_Int64(int64_to_Int(n).sub(1)):
        |        case Some(m) if cmp_Int64(m, n) matches LT: checked(m)
        |        else: n
        |
        |def aliased(n: Int64) -> Int64:
        |  loop n:
        |    case 0i64: n
        |    else: aliased(n - 1i64)
        |
        |type Small = Int64
        |def dec_small(x: Int64, y: Int64) -> Small: dec(x, y)
        |def alias_result(n: Int64) -> Int64:
        |  loop n:
        |    case 0i64: n
        |    else: alias_result(dec_small(n, 1i64))
        |
        |def apply2(fn: (a, a) -> a, x: a, y: a) -> a: fn(x, y)
        |def generic_helper(n: Int64) -> Int64:
        |  loop n:
        |    case 0i64: n
        |    else: generic_helper(apply2(dec, n, 1i64))
        |
        |test = TestSuite("Int64 recursion", [
        |  Assertion(alias_result(3i64) matches 0i64, "alias result"),
        |  Assertion(generic_helper(3i64) matches 0i64, "generic helper"),
        |  Assertion(nested(2i64, [1]) matches 1i64, "local"),
        |  Assertion(checked(-9223372036854775807i64) matches -9223372036854775808i64, "checked"),
        |  Assertion(aliased(2i64) matches 0i64, "alias"),
        |  Assertion(down(-9223372036854775807i64) matches 0x8000000000000000i64, "signed down"),
        |  Assertion(up(9223372036854775806i64) matches 9223372036854775807i64, "signed up"),
        |  Assertion(unsigned_down(3i64) matches 0i64, "unsigned down"),
        |  Assertion(unsigned_up(-3i64) matches -1i64, "unsigned up"),
        |  Assertion(keep_both(-1i64) matches 0i64, "later call picks order"),
        |  Assertion(pair(2i64, 4i64) matches 0i64, "distinct lexicographic orders"),
        |  Assertion(groups(-1i64, 1) matches 10, "unsigned shift"),
        |  Assertion(halve(8i64) matches 0i64, "division"),
        |  Assertion(via_int(3i64) matches 0i64, "conversion"),
        |  Assertion(steps(8i64) matches 0i64, "constant shifts"),
        |])
        |""".stripMargin),
      "Client",
      15
    )
  }

  test("reject incompatible orders, wraparound cycles and opaque steps") {
    def reject(imports: String, code: String): Unit = {
      val src =
        s"""package Client
          |from Bosatsu/Num/Int64 import $imports
          |export go
          |exposes Bosatsu/Num/Int64
          |$code
          |""".stripMargin
      val errors = typeCheckResult(coreInt64Src :: src :: Nil, Nil).left.toList.flatMap(_.toList)
      val messages = errors.collect {
        case PackageError.RecursionError(_, e: RecursionCheck.Int64RecursionFailed) => e.message
      }
      assert(messages.exists(_.contains("one consistent order")), (src, errors))
    }

    reject("Int64", """def go(n: Int64) -> Int64:
      |  loop n:
      |    case 0i64: go(-1i64)
      |    case -1i64: go(0i64)
      |    else: n""".stripMargin)
    reject("Int64, add_Int64", """def go(n: Int64) -> Int64:
      |  loop n:
      |    case _: go(add_Int64(n, 1i64))""".stripMargin)
    reject("Int64, sub_Int64", """def go(n: Int64) -> Int64:
      |  loop n:
      |    case 0i64: n
      |    else: go(sub_Int64(n, 2i64))""".stripMargin)
    reject("Int64", """def go(n: Int64) -> Int64:
      |  recur n:
      |    case 0i64: go(-1i64)
      |    case -1i64:
      |      def nested(x): go(0i64) if x else n
      |      nested(True)
      |    else: n""".stripMargin)
    reject("Int64", """def go(n: Int64) -> Int64:
      |  loop n:
      |    case _: go(n)""".stripMargin)
    reject("Int64, shift_right_Int64", """def go(n: Int64, by: Int64) -> Int64:
      |  loop n:
      |    case _: go(shift_right_Int64(n, by), by)""".stripMargin)
    reject("Int64, div_Int64", """def go(n: Int64) -> Int64:
      |  loop n:
      |    case -9223372036854775808i64: go(div_Int64(n, -1i64))
      |    else: n""".stripMargin)
  }

  // The type of a call is an alias when a forwarding def declares one, and a
  // type variable after the checker inlines a generic helper. Each def here
  // runs forever on some input, because its step wraps.
  test("Int64 arithmetic wraps whatever the type of the call") {
    def recursionErrors(imports: String, code: String): List[RecursionCheck.Error] = {
      val src =
        s"""package Client
          |from Bosatsu/Num/Int64 import $imports
          |export go
          |exposes Bosatsu/Num/Int64
          |$code
          |""".stripMargin
      val errors = typeCheckResult(coreInt64Src :: src :: Nil, Nil).left.toList.flatMap(_.toList)
      val issues = errors.collect { case PackageError.RecursionError(_, e) => e }
      assertEquals(errors.length, issues.length, (src, errors))
      issues
    }

    def rejectInt64(imports: String, code: String): Unit =
      recursionErrors(imports, code) match {
        case (e: RecursionCheck.Int64RecursionFailed) :: Nil =>
          assert(e.message.contains("one consistent order"), e.message)
        case other => fail(s"expected one Int64 recursion error, got: $other\n$code")
      }

    val apply2 = "def apply2(fn: (a, a) -> a, x: a, y: a) -> a: fn(x, y)"

    rejectInt64("Int64, add_Int64, min_value_Int64", """type Small = Int64
      |def add_small(a: Int64, b: Int64) -> Small: add_Int64(a, b)
      |def go(i: Int64) -> Int64:
      |  loop i:
      |    case _: go(add_small(i, min_value_Int64))""".stripMargin)
    rejectInt64("Int64, add_Int64, min_value_Int64", s"""$apply2
      |def go(i: Int64) -> Int64:
      |  loop i:
      |    case _: go(apply2(add_Int64, i, min_value_Int64))""".stripMargin)
    // The checker accepts a call on a path it can prove is not taken. At
    // the limit each of these comparisons is false.
    rejectInt64("Int64, sub_Int64, cmp_Int64", s"""$apply2
      |def go(x: Int64) -> Int64:
      |  loop x:
      |    if cmp_Int64(apply2(sub_Int64, x, 1i64), x) matches LT: x
      |    else: go(x)""".stripMargin)
    rejectInt64("Int64, mul_Int64, cmp_Int64", s"""$apply2
      |def go(x: Int64) -> Int64:
      |  loop x:
      |    if cmp_Int64(x, 0i64) matches GT:
      |      if cmp_Int64(apply2(mul_Int64, x, 2i64), x) matches GT: x
      |      else: go(x)
      |    else: x""".stripMargin)
    rejectInt64("Int64, div_Int64, cmp_Int64", s"""$apply2
      |def go(x: Int64) -> Int64:
      |  loop x:
      |    if cmp_Int64(x, 0i64) matches LT:
      |      if cmp_Int64(apply2(div_Int64, x, -1i64), 0i64) matches GT: x
      |      else: go(x)
      |    else: x""".stripMargin)

    // A wrong Int64 fact would also accept a call that keeps an Int target.
    val intTarget = recursionErrors("Int64, add_Int64, cmp_Int64", s"""$apply2
      |def go(n: Int, x: Int64) -> Int:
      |  recur n:
      |    if cmp_Int64(apply2(add_Int64, x, 1i64), x) matches GT: n
      |    else: go(n, x).add(1)""".stripMargin)
    intTarget match {
      case (_: RecursionCheck.IntRecursionObligationFailed) :: Nil => ()
      case other => fail(s"expected one Int recursion error, got: $other")
    }
  }

  test("Int64 patterns require the right type and detect repeated bit patterns") {
    def errors(body: String) =
      typeCheckErrors(s"package Client\nexport main\nmain = $body\n")
    val mismatch = errors("42i64 matches 42").collectFirst {
      case err: PackageError.TypeErrorIn => err
    }.getOrElse(fail("expected a pattern type mismatch"))
    val source = "package Client\nexport main\nmain = 42i64 matches 42\n"
    val message = mismatch.message(
      Map(clientName -> (LocationMap(source), "Client")),
      LocationMap.Colorize.None
    )
    assert(message.contains("use the Int64 pattern `42i64`"), message)
    assert(errors("""match -1i64:
      |  case -1i64: 1
      |  case 0xffff_ffff_ffff_ffffi64: 2
      |  else: 0""".stripMargin).exists {
      case PackageError.TotalityCheckError(_, _) => true
      case _                                     => false
    })
  }
}
