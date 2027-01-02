package dev.bosatsu

import dev.bosatsu.rankn.{Type, TypeEnv}

import RecursionTrustedTypes.{evalConst, lazyConst, trustsContent}

class RecursionTrustedTypesTest
    extends munit.FunSuite
    with CoreDeclarationGuardHelpers {
  private val coreLazySrc =
    Predef.loadFileInCompile("test_workspace/Bosatsu/Lazy.bosatsu")
  private val coreEvalSrc =
    Predef.loadFileInCompile("test_workspace/Bosatsu/Eval.bosatsu")

  private val lazyName = lazyConst.packageName
  private val evalName = evalConst.packageName

  private def typeCheckErrors(srcs: List[String]): List[PackageError] =
    typeCheckResult(srcs, Nil).left.toList.flatMap(_.toList)

  // The names of the types that differ from the core library
  private def wrongTypes(srcs: String*): List[String] =
    typeCheckErrors(srcs.toList).flatMap {
      case PackageError.RecursionTrustedTypeMismatch(m) =>
        m.types.toList.map(_.name.asString)
      case _ => Nil
    }

  private def replaced(src: String, from: String, to: String): String = {
    assert(src.contains(from), s"the core source no longer has: $from")
    src.replace(from, to)
  }

  private val evalConstructors =
    "    Pure(value: Leaf[a])\n    FlatMap[b](prev: Eval[b], fn: b -> Eval[a])"
  private val evalConstructorsSwapped =
    "    FlatMap[b](prev: Eval[b], fn: b -> Eval[a])\n    Pure(value: Leaf[a])"

  private lazy val corePackages: PackageMap.Compiled =
    typeCheck(coreLazySrc :: coreEvalSrc :: Nil, Nil)

  private def assertPasses[A](pack: Package.Typed[A]): Unit = {
    assertEquals(RecursionTrustedTypes.checkPackage(pack.name, pack.types), None)
    val iface = Package.interfaceOf(pack)
    assertEquals(
      RecursionTrustedTypes.checkInterface(iface.name, iface.exports),
      None
    )
  }

  test("the core Lazy and Eval packages and interfaces pass") {
    assertPasses(corePackages.toMap(lazyName))
    assertPasses(corePackages.toMap(evalName))

    // The checks are on the declarations, whatever the package exports.
    val withConstructors = typeCheck(
      coreLazySrc ::
        replaced(coreEvalSrc, "  Eval, done,", "  Leaf(), Eval(), done,") :: Nil,
      Nil
    )
    assertPasses(withConstructors.toMap(evalName))
  }

  test("other packages are never checked") {
    val pack = typeCheck(
      "package Fake/Lazy\nexport Lazy()\nstruct Lazy[a, c](run: c -> a)\n" :: Nil,
      Nil
    ).toMap(PackageName.parts("Fake", "Lazy"))
    assertPasses(pack)
  }

  test("the recursion check does not trust a Lazy or Eval declared differently from core") {
    val lazyPack = corePackages.toMap(lazyName)
    val evalPack = corePackages.toMap(evalName)
    assert(trustsContent(lazyConst, lazyPack.types))
    assert(trustsContent(evalConst, evalPack.types))
    // An importer sees Eval without its constructors.
    assert(trustsContent(lazyConst, Package.interfaceOf(lazyPack).exportedTypeEnv))
    assert(trustsContent(evalConst, Package.interfaceOf(evalPack).exportedTypeEnv))

    // Only a declaration gives the trust, never the name alone.
    assert(!trustsContent(evalConst, lazyPack.types))
    assert(!trustsContent(lazyConst, TypeEnv.empty))

    // no other type
    val leaf = Type.Const.Defined(evalName, TypeName("Leaf"))
    assert(!trustsContent(leaf, evalPack.types))
    assert(!trustsContent(Type.IntType.tpe, evalPack.types))

    // a type that only has the name
    val fakeName = PackageName.parts("Fake", "Lazy")
    val fake = typeCheck(
      "package Fake/Lazy\nexport Lazy()\nstruct Lazy[e, c](send: (c, e -> Int) -> Int)\n" :: Nil,
      Nil
    ).toMap(fakeName)
    val renamed = fake.types
      .getType(fakeName, lazyConst.name)
      .getOrElse(fail("expected the struct"))
      .copy(packageName = lazyName)
    assert(!trustsContent(lazyConst, TypeEnv.fromDefinitions(renamed :: Nil)))

    // an alias that has the name
    val alias = typeCheck(
      "package Fake/Lazy\nexport Lazy\ntype Lazy[a] = List[a]\n" :: Nil,
      Nil
    ).toMap(fakeName)
      .types
      .getTypeAlias(fakeName, lazyConst.name)
      .getOrElse(fail("expected the alias"))
      .copy(packageName = lazyName)
    assert(
      !trustsContent(
        lazyConst,
        TypeEnv.fromDefinitionsAndAliases(Nil, alias :: Nil)
      )
    )
  }

  test("a source Bosatsu/Lazy must declare Lazy as the core library does") {
    val header = "package Bosatsu/Lazy\n"
    List(
      "export Lazy()\nstruct Lazy[e, c](send: (c, e -> Int) -> Int)\n",
      "export Lazy()\nstruct Lazy[a: +*](run: Int -> a)\n",
      "export Lazy\nexternal type Lazy[a]\n",
      "export Lazy\nexternal type Lazy[a: -*]\n",
      "export Lazy\nexternal type Lazy[a: +*, b: +*]\n",
      "export Lazy\ntype Lazy[a] = List[a]\n"
    ).foreach { body =>
      assertEquals(wrongTypes(header + body), "Lazy" :: Nil, body)
    }

    List(
      // An external is a trust point in every package, so its type is not
      // compared with the core library's.
      "export Lazy, get_Lazy\nexternal type Lazy[a: +*]\n" +
        "external def get_Lazy[a, b](l: Lazy[a]) -> b\n",
      // nor is a package that does not declare the type
      "export LazyInt(), lazy_value\nstruct LazyInt(value: Int)\nlazy_value = LazyInt(1)\n"
    ).foreach { body =>
      assertEquals(wrongTypes(header + body), Nil, body)
    }
  }

  test("a source Bosatsu/Eval must declare Eval and Leaf as the core library does") {
    def core(from: String, to: String): List[String] =
      wrongTypes(coreLazySrc, replaced(coreEvalSrc, from, to))

    // the same constructors in another order
    assertEquals(core(evalConstructors, evalConstructorsSwapped), "Eval" :: Nil)
    assertEquals(
      core(
        "Done(done: a), LazyLeaf(run_lazy: Lazy[a]), Always(run: () -> a)",
        "LazyLeaf(run_lazy: Lazy[a]), Done(done: a), Always(run: () -> a)"
      ),
      "Leaf" :: Nil
    )

    // the same constructors in the same order, written with other names
    // for the fields and the type variables, or with one field of another type
    def stub(leaf: String, flatMap: String): List[String] =
      wrongTypes(
        coreLazySrc,
        s"""package Bosatsu/Eval
           |
           |from Bosatsu/Lazy import Lazy
           |
           |export Eval
           |
           |enum Leaf[x: +*]:
           |    Done(d: x), LazyLeaf(l: Lazy[x]), $leaf
           |
           |enum Eval[x: +*]:
           |    Pure(v: Leaf[x])
           |    $flatMap
           |""".stripMargin
      )
    val always = "Always(r: () -> x)"
    val flatMap = "FlatMap[y](p: Eval[y], f: y -> Eval[x])"
    assertEquals(stub(always, flatMap), Nil)
    assertEquals(stub("Always(r: Int -> x)", flatMap), "Leaf" :: Nil)
    assertEquals(
      stub(always, "FlatMap[y](p: Eval[y], f: (y, Int) -> Eval[x])"),
      "Eval" :: Nil
    )
    assertEquals(
      stub(always, "FlatMap[y](p: Eval[x], f: y -> Eval[x])"),
      "Eval" :: Nil
    )

    val header = "package Bosatsu/Eval\n"
    List(
      "export Eval()\nstruct Eval[e, c](send: (c, e -> Int) -> Int)\n",
      "export Eval\nexternal type Eval[a: +*]\n",
      "export Eval\ntype Eval[a] = List[a]\n"
    ).foreach { body =>
      assertEquals(wrongTypes(header + body), "Eval" :: Nil, body)
    }
    assertEquals(
      wrongTypes(
        header + "export EvalInt(), eval_value\nstruct EvalInt(value: Int)\n" +
          "eval_value = EvalInt(1)\n"
      ),
      Nil
    )
  }

  test("the source diagnostic names the package and the core declaration") {
    def render(srcs: String*): String = {
      val errs = typeCheckErrors(srcs.toList).collect {
        case e: PackageError.RecursionTrustedTypeMismatch => e
      }
      assertEquals(errs.length, 1, errs)
      assert(!PackageError.isPostponable(errs.head))
      errs.head.message(Map.empty, LocationMap.Colorize.None)
    }

    val lazyMsg = render(
      "package Bosatsu/Lazy\nexport Lazy()\n" +
        "struct Lazy[e, c](send: (c, e -> Int) -> Int)\n"
    )
    assert(lazyMsg.contains("package Bosatsu/Lazy"), lazyMsg)
    assert(
      lazyMsg.contains(
        """Bosatsu/Lazy must match the core library, because the recursion check relies on these declarations by name:
          |  - Lazy must be declared `external type Lazy[a: +*]`
          |Use Bosatsu/Lazy from the core library instead of defining it.""".stripMargin
      ),
      lazyMsg
    )

    val evalMsg = render(
      coreLazySrc,
      replaced(coreEvalSrc, evalConstructors, evalConstructorsSwapped)
    )
    assert(evalMsg.contains("package Bosatsu/Eval"), evalMsg)
    assert(
      evalMsg.contains(
        """  - Eval must be declared `enum Eval[a: +*]` with the constructors
          |      Pure: forall a: *. Leaf[a] -> Eval[a]
          |      FlatMap: forall a: *, b: *. (Eval[b], b -> Eval[a]) -> Eval[a]""".stripMargin
      ),
      evalMsg
    )
  }

  test("decoding a Lazy or Eval package or interface that differs from core fails") {
    val wrongLazy = "Lazy must be declared `external type Lazy[a: +*]`"
    List(
      "export Lazy()\nstruct Lazy[e, c](send: (c, e -> Int) -> Int)\n",
      "export Lazy\nexternal type Lazy[a]\n",
      "export Lazy\ntype Lazy[a] = List[a]\n"
    ).foreach { body =>
      val (iface, impl) = renamedArtifacts(lazyName, "package Bosatsu/Lazy\n" + body)
      assertDecodeRejects(
        lazyName,
        ProtoConverter.packagesFromProto(Nil, impl :: Nil, Nil),
        wrongLazy
      )
      assertDecodeRejects(lazyName, ProtoConverter.interfaceFromProto(iface), wrongLazy)
    }

    val (iface, impl) = renamedArtifacts(
      evalName,
      "package Bosatsu/Eval\nexport Eval()\nstruct Eval[e, c](send: (c, e -> Int) -> Int)\n"
    )
    val wrongEval = "Eval must be declared `enum Eval[a: +*]` with the constructors"
    assertDecodeRejects(
      evalName,
      ProtoConverter.packagesFromProto(Nil, impl :: Nil, Nil),
      wrongEval
    )
    assertDecodeRejects(evalName, ProtoConverter.interfaceFromProto(iface), wrongEval)
  }

  test("decoding the core Lazy and Eval packages and interfaces succeeds") {
    val packs = List(lazyName, evalName).map(corePackages.toMap(_))
    val impls = packs.map(ProtoConverter.packageToProto(_).get)
    assert(ProtoConverter.packagesFromProto(Nil, impls, Nil).isSuccess)
    packs.foreach { pack =>
      val iface = ProtoConverter.interfaceToProto(Package.interfaceOf(pack)).get
      assert(ProtoConverter.interfaceFromProto(iface).isSuccess, pack.name)
    }
  }

  // Each of these type-checked and then never returned before the names
  // were checked: the recursion check took `y` for a part of `t`, and `send`
  // hands back `other`, which is the parent.
  private def callbackLoop(trusted: String): (String, String) = (
    s"""package Bosatsu/$trusted
       |
       |export $trusted(), use
       |
       |struct $trusted[e, c](send: (c, e -> Int) -> Int)
       |
       |def use[e, c](l: $trusted[e, c], inp: c, fn: e -> Int) -> Int:
       |  $trusted(send) = l
       |  send(inp, fn)
       |""".stripMargin,
    s"""package Client
       |
       |from Bosatsu/$trusted import $trusted, use
       |
       |export main
       |
       |enum T[a]:
       |  More[b](l: $trusted[T[b], a], saved: b)
       |  Seed(gl: forall z. $trusted[z, z], value: a)
       |
       |def bad[a](t: T[a], other: a) -> Int:
       |  recur t:
       |    case More(l, saved): use(l, other, y -> bad(y, saved))
       |    case Seed(gl, value): bad(More(gl, value), t)
       |
       |main = bad(Seed($trusted((z, k) -> k(z)), 1), 1)
       |""".stripMargin
  )

  test("a package that takes the name of Lazy or Eval does not get its trust") {
    List("Lazy", "Eval").foreach { trusted =>
      val (library, client) = callbackLoop(trusted)
      val errs = typeCheckErrors(library :: client :: Nil)
      assertEquals(
        errs.collect { case PackageError.RecursionTrustedTypeMismatch(m) =>
          m.packageName.asString
        },
        s"Bosatsu/$trusted" :: Nil,
        errs
      )
      // The recursion check reads the declaration before it trusts the name.
      val recursion = errs.collect { case PackageError.RecursionError(pack, e) =>
        (pack.asString, e.message)
      }
      assertEquals(recursion.map(_._1), "Client" :: Nil, errs)
      assert(recursion.head._2.contains("recursive call to bad"), recursion)
    }
  }
}
