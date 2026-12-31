package dev.bosatsu.codegen.clang

import dev.bosatsu.matchless.LocalPassOptions
import _root_.bosatsu.{TypedAst => proto}
import cats.data.NonEmptyList
import dev.bosatsu.IorMethods.IorExtension
import dev.bosatsu.graph.Dag
import dev.bosatsu.hashing.{Algo, HashValue}
import dev.bosatsu.library.{
  DecodedLibrary,
  DecodedLibraryWithDeps,
  Name,
  Version,
  libraryIdentityOrdering
}
import dev.bosatsu.codegen.{CompilationNamespace, CompilationSource}
import dev.bosatsu.rankn.Type
import dev.bosatsu.{
  CompileOptions,
  Identifier,
  Lit,
  LocationMap,
  Package,
  PackageMap,
  PackageName,
  Par,
  Parallelism,
  Parser,
  Predef,
  ProtoConverter,
  RecursionKind,
  Region,
  TypedExpr
}
import dev.bosatsu.tool.{
  CliException,
  LocalRuntime,
  MixedCompilationSource,
  MixedScopeKey,
  PackageBindings
}
import scala.collection.immutable.{SortedMap, SortedSet}

class ClangGenLibraryDepsTest extends munit.FunSuite {
  private def extractCFunction(
      code: String,
      mangledNameFragment: String
  ): String = {
    val start = code.indexOf(mangledNameFragment)
    assert(start >= 0, code)
    val headerStart = code.lastIndexOf("BValue ", start)
    assert(headerStart >= 0, code)
    val nextFn = code.indexOf("\n\nBValue ", start)
    val nextMain = code.indexOf("\n\nint main(", start)
    val end =
      List(nextFn, nextMain)
        .filter(_ > headerStart)
        .sorted
        .headOption
        .getOrElse(code.length)
    code.slice(headerStart, end)
  }

  private def typeCheck(
      src: String,
      ifaces: List[Package.Interface]
  ): PackageMap.Compiled = {
    val pack = Parser.unsafeParse(Package.parser, src)
    val nel = NonEmptyList.one((("test", LocationMap(src)), pack))
    Par.noParallelism {
      PackageMap
        .typeCheckParsed(nel, ifaces, "<predef>", CompileOptions.Default)
        .strictToValidated
        .fold(
          errs => fail(errs.toList.mkString("typecheck failed: ", "\n", "")),
          identity
        )
    }
  }

  test("clang gen resolves globals across library deps") {
    val predefIface = Package.interfaceOf(PackageMap.predefCompiled)

    val depSrc =
      """package Dep/Lib
        |
        |export plusOne
        |
        |def plusOne(x: Int) -> Int: x
        |""".stripMargin

    val depPm = typeCheck(depSrc, predefIface :: Nil)
    val depPack = depPm.toMap(PackageName.parts("Dep", "Lib"))
    val depIface = Package.interfaceOf(depPack)

    val rootSrc =
      """package Root/Main
        |
        |from Dep/Lib import plusOne
        |
        |tests = TestSuite("dep",
        |  [Assertion(plusOne(1) matches 1, "ok")])
        |""".stripMargin

    val rootPm = typeCheck(rootSrc, predefIface :: depIface :: Nil)

    val depVersion = Version(1, 0, 0)
    val rootVersion = Version(1, 0, 0)

    val depLib = DecodedLibrary[Algo.Blake3](
      name = Name("dep"),
      version = depVersion,
      hashValue = HashValue[Algo.Blake3]("00"),
      protoLib = proto.Library(
        name = "dep",
        descriptor =
          Some(proto.LibDescriptor(version = Some(depVersion.toProto)))
      ),
      interfaces = depIface :: Nil,
      implementations = depPm
    )

    val rootLib = DecodedLibrary[Algo.Blake3](
      name = Name("root"),
      version = rootVersion,
      hashValue = HashValue[Algo.Blake3]("00"),
      protoLib = proto.Library(
        name = "root",
        descriptor = Some(
          proto.LibDescriptor(version = Some(rootVersion.toProto))
        )
      ),
      interfaces = Nil,
      implementations = rootPm
    )

    val depDl = DecodedLibraryWithDeps(depLib, SortedMap.empty)
    val rootDl =
      DecodedLibraryWithDeps(
        rootLib,
        SortedMap(depDl.nameVersion -> depDl)
      )

    Par.withEC {
      val values = rootDl.lib.implementations.testEntries.toList
        .collect { case (pn, Right(entry)) =>
          (pn, entry)
        }
        .sortBy(_._1)
      ClangGen(rootDl).renderTests(values) match {
        case Right(doc) =>
          val rendered = doc.render(120)
          assert(rendered.contains("bsts_test_argv_has_quiet"), rendered)
          assert(rendered.contains("bsts_test_run"), rendered)
          assert(rendered.contains("quiet"), rendered)
        case Left(err) =>
          fail(err.display.render(80))
      }
    }
  }

  test(
    "two private releases of one library resolve and emit distinct C globals"
  ) {
    type Library = DecodedLibraryWithDeps[Algo.Blake3]
    val predef = Package.interfaceOf(PackageMap.predefCompiled)
    def library(
        name: String,
        version: Version,
        pack: PackageName,
        source: String,
        deps: List[Library]
    ): Library = {
      val ifaces = predef :: deps.flatMap(_.lib.interfaces)
      val compiled = typeCheck(source, ifaces).toMap(pack)
      val descriptor = proto.LibDescriptor(version = Some(version.toProto))
      val raw = proto.Library(
        name = name,
        descriptor = Some(descriptor),
        exportedIfaces = List(
          ProtoConverter.interfaceToProto(Package.interfaceOf(compiled)).get
        ),
        internalPackages = List(ProtoConverter.packageToProto(compiled).get),
        privateDependencies = deps.map(_.lib.toDep)
      )
      // A release decodes against its own dependencies. In particular the
      // decoded wrapper on the right must never see the left wrapper's pick.
      val bytes = raw.toByteArray
      val artifact = proto.Library.parseFrom(bytes)
      val (exports, packages) = ProtoConverter
        .packagesFromProto(
          artifact.exportedIfaces,
          artifact.internalPackages,
          ifaces
        )
        .get
      val value = DecodedLibrary[Algo.Blake3](
        Name(name),
        version,
        Algo.hashBytes[Algo.Blake3](bytes),
        artifact,
        exports,
        PackageMap.fromIterable(packages)
      )
      DecodedLibraryWithDeps(
        value,
        SortedMap.from(deps.map(d => d.nameVersion -> d))
      )
    }

    val common = PackageName.parts("Shared", "Api")
    val v1 = Version(1, 0, 0)
    val v2 = Version(2, 0, 0)
    val first = library(
      "shared",
      v1,
      common,
      "package Shared/Api\nexport pick, native_value\n" +
        "external def native_value(i: Int) -> Int\n" +
        "def pick(xs: List[Int]) -> Int:\n" +
        "  loop xs:\n" +
        "    case []: 0\n" +
        "    case [h, *t]: pick(t) if h matches 0 else native_value(h)\n",
      Nil
    )
    val second = library(
      "shared",
      v2,
      common,
      "package Shared/Api\nexport pick\ndef pick(flag: Bool) -> Int: 2 if flag else 0\n",
      Nil
    )
    def wrapper(name: String, arg: String, dep: Library): Library =
      library(
        name,
        v1,
        PackageName.parts(name),
        s"package $name\nfrom Shared/Api import pick\nexport answer, callback\n" +
          s"answer = pick($arg)\ncallback = pick\n",
        List(dep)
      )
    val left = wrapper("Left", "[1]", first)
    val right = wrapper("Right", "True", second)
    val rootName = PackageName.parts("App")
    val root = library(
      "app",
      v1,
      rootName,
      """package App
        |from Left import answer as one, callback as f
        |from Right import answer as two, callback as g
        |export callbacks
        |callbacks = (f, g)
        |main = (one, two)
        |""".stripMargin,
      List(left, right)
    )

    // Compile the five library scopes on a single worker, so any task that
    // awaits other tasks on the same pool would deadlock unless the pool can
    // replace the blocked worker.
    Par.withParallelism(Parallelism.one) {
      val ns = CompilationSource.namespace(root)
      assertEquals(ns.depFor(left.nameVersion, common), first.nameVersion)
      assertEquals(ns.depFor(right.nameVersion, common), second.nameVersion)
      assertEquals(root.depFor(common), None)
      val gen = new ClangGen(ns)
      val pick = Identifier.Name("pick")
      val oldSymbol = gen.generatedName(first.nameVersion, common, pick).name
      val newSymbol = gen.generatedName(second.nameVersion, common, pick).name
      assertNotEquals(oldSymbol, newSymbol)
      val nativeAlias = gen.ExternalResolver.nativeBindings(
        List(
          (
            (first.nameVersion, common, Identifier.Name("native_value")),
            gen.ExternalResolver.NativeBinding(
              HashValue[Algo.Sha256]("a" * 64),
              "native.h",
              Some(oldSymbol)
            )
          )
        )
      )
      assert(
        nativeAlias.left.toOption.exists(
          _.display.render(80).contains("emitted Bosatsu value")
        ),
        oldSymbol
      )
      val rendered = gen
        .renderMain(rootName, Identifier.Name("main"), Code.Ident("run_main"))
        .fold(e => fail(e.display.render(80)), _.render(120))
      assert(rendered.contains(oldSymbol), oldSymbol)
      assert(rendered.contains(newSymbol), newSymbol)

      // Both aliases disappear. Only the looping pick survives as a first-class
      // value in App, which cannot resolve Shared/Api from its own scope.
      val callbacks = Identifier.Name("callbacks")
      val shaken = ns.treeShake(Set(rootName -> callbacks))
      val compiled = shaken.compiled
      assertEquals(compiled(first.nameVersion)(common).map(_._1), List(pick))
      assertEquals(compiled(second.nameVersion)(common), Nil)
      assertEquals(compiled(left.nameVersion)(PackageName.parts("Left")), Nil)
      assertEquals(compiled(right.nameVersion)(PackageName.parts("Right")), Nil)
      val code = new ClangGen(shaken)
        .renderMain(rootName, callbacks, Code.Ident("run_main"))
        .fold(e => fail(e.display.render(80)), _.render(120))
      assert(code.contains(oldSymbol), code)
      assert(!code.contains(newSymbol), code)
      assert(code.contains("bsts_glob_Shared_l_Api_l_native__value("), code)
    }
  }

  test("mixed composition canonicalizes embedded library Predef") {
    val name = Name("embedded")
    val version = Version(1, 0, 0)
    val packageName = PackageName.parts("Demo/Library")
    val pm = typeCheck(
      "package Demo/Library\nfrom Bosatsu/Predef import add\nexport answer\nanswer = add(1, 2)\n",
      List(Package.interfaceOf(PackageMap.predefCompiled))
    )
    val pack = pm.toMap(packageName)
    val library = DecodedLibrary[Algo.Blake3](
      name,
      version,
      HashValue[Algo.Blake3]("0" * 64),
      proto.Library(name = name.name),
      List(Package.interfaceOf(pack)),
      PackageMap.fromIterable(List(PackageMap.predefCompiled, pack))
    )
    val mixed = LocalRuntime.CheckedMixed[Unit](
      SortedMap.empty,
      SortedMap.empty,
      SortedMap.empty,
      None,
      SortedMap((name -> version) -> library)(using libraryIdentityOrdering),
      SortedMap.empty,
      SortedMap.empty(using PackageBindings.packageOwnerOrdering),
      SortedMap.empty(using PackageBindings.packageOwnerOrdering),
      SortedSet.empty[Unit](using Ordering.Unit),
      None,
      Nil,
      Some(HashValue[Algo.Sha256]("0" * 64))
    )
    Par.withEC {
      import MixedCompilationSource.compilationSource
      val ns = CompilationSource.namespace(mixed)
      assertEquals(
        ns.externals.valuesIterator.count(_.contains(PackageName.PredefName)),
        1
      )
    }
  }

  test(
    "mixed compilation dispatches roots and preserves each loose member's library scope"
  ) {
    type Library = DecodedLibraryWithDeps[Algo.Blake3]
    val predef = Package.interfaceOf(PackageMap.predefCompiled)

    def library(name: String, version: Version, source: String): Library = {
      val packageMap = typeCheck(source, predef :: Nil)
      val packageName = packageMap.toMap.keysIterator.next()
      val pack = packageMap.toMap(packageName)
      val iface = Package.interfaceOf(pack)
      val raw = proto.Library(
        name = name,
        descriptor = Some(proto.LibDescriptor(version = Some(version.toProto))),
        exportedIfaces = List(ProtoConverter.interfaceToProto(iface).get),
        internalPackages = List(ProtoConverter.packageToProto(pack).get)
      )
      val bytes = raw.toByteArray
      val decoded = DecodedLibrary[Algo.Blake3](
        Name(name),
        version,
        Algo.hashBytes[Algo.Blake3](bytes),
        proto.Library.parseFrom(bytes),
        List(iface),
        PackageMap.fromIterable(List(pack))
      )
      DecodedLibraryWithDeps(decoded, SortedMap.empty)
    }

    val api = PackageName.parts("Shared", "Api")
    val firstVersion = Version(1, 0, 0)
    val secondVersion = Version(2, 0, 0)
    val firstBase = library(
      "shared",
      firstVersion,
      "package Shared/Api\nexport pick, Shape()\n" +
        "enum Shape: Tag(value: Int)\ndef pick(i: Int) -> Int: i\n"
    )
    val exposureOnly = PackageName.parts("Shared/Hidden")
    val hiddenPack = typeCheck(
      "package Shared/Hidden\nexport Token()\nstruct Token(value: Int)\n",
      predef :: Nil
    ).toMap(exposureOnly)
    val first = firstBase.copy(lib =
      firstBase.lib.copy(
        implementations = PackageMap.fromIterable(
          firstBase.lib.implementations.toMap.valuesIterator.toList :+ hiddenPack
        )
      )
    )
    val second = library(
      "shared",
      secondVersion,
      "package Shared/Api\nexport pick, Shape()\n" +
        "enum Shape: Tag(flag: Bool, value: Int)\n" +
        "def pick(flag: Bool) -> Int: 2 if flag else 0\n"
    )
    val firstIface = first.lib.interfaces.find(_.name == api).get
    val secondIface = second.lib.interfaces.find(_.name == api).get

    val one = PackageName.parts("Demo/One")
    val two = PackageName.parts("Demo/Two")
    val cross = PackageName.parts("Demo/Cross")
    val onePack = typeCheck(
      "package Demo/One\nfrom Shared/Api import Shape, Tag, pick\nexport result, main\n" +
        "result = match Tag(1):\n  case Tag(value): pick(value)\n" +
        "main = result\ntests = TestSuite(\"one\", [Assertion(result.eq_Int(1), \"ok\")])\n",
      predef :: firstIface :: Nil
    ).toMap(one)
    val twoPack = typeCheck(
      "package Demo/Two\nfrom Shared/Api import Shape, Tag, pick\nexport result, main\n" +
        "result = match Tag(True, 2):\n  case Tag(flag, _): pick(flag)\n" +
        "main = result\ntests = TestSuite(\"two\", [Assertion(result.eq_Int(2), \"ok\")])\n",
      predef :: secondIface :: Nil
    ).toMap(two)
    val crossPack = typeCheck(
      "package Demo/Cross\nfrom Demo/One import result\nexport main\nmain = result\n",
      predef :: Package.interfaceOf(onePack) :: Nil
    ).toMap(cross)

    def binding(
        member: PackageName,
        name: PackageName,
        owner: PackageBindings.Scope
    ) =
      PackageBindings.CheckedBinding[Unit](
        PackageBindings.BindingKey(PackageBindings.Scope.Member(member), name),
        PackageBindings.PackageOwner(owner, name),
        None,
        Vector(PackageBindings.Scope.Member(member), owner)
      )
    val firstLibraryScope = PackageBindings.Scope.Library(first.nameVersion)
    val exposedBinding = PackageBindings.CheckedBinding[Unit](
      PackageBindings.BindingKey(firstLibraryScope, exposureOnly),
      PackageBindings.PackageOwner(firstLibraryScope, exposureOnly),
      None,
      Vector(firstLibraryScope)
    )

    val localImplementations = SortedMap.from(
      List(onePack, twoPack, crossPack).map(pack => pack.name -> pack)
    )
    val memberContexts = SortedMap.from(
      List(
        one -> List(
          binding(one, api, firstLibraryScope),
          exposedBinding
        ),
        two -> List(
          binding(two, api, PackageBindings.Scope.Library(second.nameVersion))
        ),
        cross -> List(binding(cross, one, PackageBindings.Scope.Member(one)))
      )
    )
    val libraries = SortedMap.from(
      List(first, second).map(lib => lib.nameVersion -> lib.lib)
    )(using
      libraryIdentityOrdering
    )
    val mixed = LocalRuntime.CheckedMixed[Unit](
      localImplementations,
      memberContexts,
      SortedMap.empty,
      None,
      libraries,
      SortedMap.empty,
      SortedMap.empty(using PackageBindings.packageOwnerOrdering),
      SortedMap.empty(using PackageBindings.packageOwnerOrdering),
      SortedSet.empty[Unit](using Ordering.Unit),
      None,
      Nil,
      Some(HashValue[Algo.Sha256]("0" * 64))
    )

    Par.withEC {
      import MixedCompilationSource.compilationSource
      val ns = CompilationSource.namespace(mixed)
      val oneKey = MixedScopeKey.LooseMember(one)
      val twoKey = MixedScopeKey.LooseMember(two)
      val crossKey = MixedScopeKey.LooseMember(cross)
      val firstKey = MixedScopeKey.Library(first.nameVersion)
      val secondKey = MixedScopeKey.Library(second.nameVersion)
      val main = Identifier.Name("main")
      val pick = Identifier.Name("pick")

      assertEquals(ns.depFor(ns.rootKey, one), oneKey)
      assertEquals(ns.depFor(ns.rootKey, two), twoKey)
      assertEquals(ns.depFor(ns.rootKey, cross), crossKey)
      assertEquals(ns.depFor(oneKey, one), oneKey)
      assertEquals(ns.depFor(oneKey, api), firstKey)
      assertEquals(ns.depFor(oneKey, exposureOnly), firstKey)
      assert(
        MixedCompilationSource
          .typeEnvForMember(mixed, one, exposureOnly)
          .isDefined
      )
      assertEquals(ns.depFor(twoKey, api), secondKey)
      assertEquals(ns.depFor(crossKey, one), oneKey)
      assertEquals(
        ns.mainValues(_.sameAs(Type.IntType)).keySet,
        Set(one, two, cross)
      )
      assertEquals(ns.testEntries.keySet, Set(one, two))
      assertEquals(ns.rootPackages.toList, List(one, two, cross).sorted)
      assertNotEquals(ns.identOf(firstKey, api), ns.identOf(secondKey, api))
      assertEquals(ns.identOf(oneKey, one), one.parts)

      val noInlining = ns.compiledWithMatchlessOptions(
        LocalPassOptions.Default,
        enableGlobalInlining = false
      )
      assert(noInlining(firstKey)(api).exists(_._1 == pick))
      assert(noInlining(secondKey)(api).exists(_._1 == pick))

      val noLocalPasses = ns.compiledWithMatchlessOptions(
        LocalPassOptions.None,
        enableGlobalInlining = false
      )
      assert(noLocalPasses(firstKey)(api).exists(_._1 == pick))
      assert(noLocalPasses(secondKey)(api).exists(_._1 == pick))

      val reordered = mixed.copy(
        localImplementations =
          SortedMap.from(localImplementations.toList.reverse),
        memberContexts = SortedMap.from(memberContexts.toList.reverse),
        decodedLibraries = SortedMap.from(libraries.toList.reverse)(using
          libraryIdentityOrdering
        )
      )
      val reorderedNamespace = CompilationSource.namespace(reordered)
      assertEquals(reorderedNamespace.depFor(oneKey, api), firstKey)
      assertEquals(reorderedNamespace.depFor(twoKey, api), secondKey)
      assertEquals(
        reorderedNamespace
          .compiledWithMatchlessOptions(
            LocalPassOptions.None,
            enableGlobalInlining = false
          )
          .iterator
          .map { case (key, packages) => key -> packages.keySet }
          .toMap,
        noLocalPasses.iterator.map { case (key, packages) =>
          key -> packages.keySet
        }.toMap
      )

      val crossOnly = ns.treeShake(Set(cross -> (main: Identifier)))
      assertEquals(crossOnly.depFor(oneKey, exposureOnly), firstKey)
      val shaken = crossOnly.compiledWithMatchlessOptions(
        LocalPassOptions.Default,
        enableGlobalInlining = false
      )
      assert(shaken(oneKey)(one).exists(_._1 == Identifier.Name("result")))
      assert(shaken(firstKey)(api).exists(_._1 == pick))
      assert(!shaken(secondKey)(api).exists(_._1 == pick))

      val bothRoots =
        ns.treeShake(Set(one -> (main: Identifier), two -> (main: Identifier)))
      val both = bothRoots.compiledWithMatchlessOptions(
        LocalPassOptions.Default,
        enableGlobalInlining = true
      )
      assert(both(firstKey)(api).nonEmpty)
      assert(both(secondKey)(api).nonEmpty)
      val emitted = bothRoots.compiled
      assertEquals(emitted(oneKey)(one).map(_._1), List(main))
      assertEquals(emitted(twoKey)(two).map(_._1), List(main))
      assertEquals(emitted(firstKey)(api), Nil)
      assertEquals(emitted(secondKey)(api), Nil)

      val gen = new ClangGen(ns)
      assertNotEquals(
        gen.generatedName(firstKey, api, pick),
        gen.generatedName(secondKey, api, pick)
      )

      val missingLibrary = mixed.copy(
        decodedLibraries = SortedMap.empty(using libraryIdentityOrdering)
      )
      intercept[CliException.Basic] {
        CompilationSource.namespace(missingLibrary)
      }
    }
  }

  test("mixed tree shaking uses typed globals for deep scoped reachability") {
    val predef = Package.interfaceOf(PackageMap.predefCompiled)
    val api = PackageName.parts("Shared", "Api")
    val firstVersion = Version(1, 0, 0)
    val secondVersion = Version(2, 0, 0)

    def library(version: Version, value: Int): DecodedLibrary[Algo.Blake3] = {
      val compiled = typeCheck(
        s"package Shared/Api\nexport pick\npick = $value\n",
        List(predef)
      ).toMap(api)
      val iface = Package.interfaceOf(compiled)
      val protoLibrary = proto.Library(
        name = "shared",
        descriptor = Some(proto.LibDescriptor(version = Some(version.toProto))),
        exportedIfaces = List(ProtoConverter.interfaceToProto(iface).get),
        internalPackages = List(ProtoConverter.packageToProto(compiled).get)
      )
      val bytes = protoLibrary.toByteArray
      DecodedLibrary[Algo.Blake3](
        Name("shared"),
        version,
        Algo.hashBytes[Algo.Blake3](bytes),
        proto.Library.parseFrom(bytes),
        List(iface),
        PackageMap.fromIterable(List(compiled))
      )
    }

    val first = library(firstVersion, 10)
    val second = library(secondVersion, 20)
    val firstIdentity = Name("shared") -> firstVersion
    val secondIdentity = Name("shared") -> secondVersion
    val firstIface = first.interfaces.find(_.name == api).get
    val secondIface = second.interfaces.find(_.name == api).get
    val selectedMember = PackageName.parts("Deep", "Main")
    val otherMember = PackageName.parts("Other", "Main")
    val result = Identifier.Name("result")
    val source = (packageName: PackageName) =>
      s"package ${packageName.parts.toList.mkString("/")}\nfrom Shared/Api import pick\n" +
        "export result\nresult = add(pick, 1)\n"
    val selectedBase = typeCheck(
      source(selectedMember),
      List(predef, firstIface)
    ).toMap(selectedMember)
    val otherPack = typeCheck(source(otherMember), List(predef, secondIface))
      .toMap(otherMember)
    val zero: TypedExpr[Region] =
      TypedExpr.Literal(Lit.fromInt(0), Type.IntType, Region.empty)
    val selectedExpr = selectedBase.lets.find(_._1 == result).get._3
    val deep = (0 until 20000).foldLeft(selectedExpr) { (in, index) =>
      TypedExpr.Let(
        Identifier.synthetic(s"deep_$index"),
        zero,
        in,
        RecursionKind.NonRecursive,
        Region.empty
      )
    }
    val selectedPack = selectedBase.mapProgram { case (program, imports) =>
      (
        program.copy(lets = List((result, RecursionKind.NonRecursive, deep))),
        imports
      )
    }
    val roots = Set(selectedMember -> (result: Identifier))
    assertEquals(
      PackageMap
        .treeShake(PackageMap.fromIterable(List(selectedPack)), roots)
        .toMap(selectedMember)
        .lets
        .map(_._1),
      List(result)
    )

    val firstKey = MixedScopeKey.Library(firstIdentity)
    val secondKey = MixedScopeKey.Library(secondIdentity)
    val selectedKey = MixedScopeKey.LooseMember(selectedMember)
    val otherKey = MixedScopeKey.LooseMember(otherMember)
    val predefKey = MixedScopeKey.Predef

    def binding(member: PackageName, owner: PackageBindings.Scope) =
      PackageBindings.CheckedBinding[Unit](
        PackageBindings.BindingKey(PackageBindings.Scope.Member(member), api),
        PackageBindings.PackageOwner(owner, api),
        None,
        Vector(PackageBindings.Scope.Member(member), owner)
      )

    val mixed = LocalRuntime.CheckedMixed[Unit](
      SortedMap(selectedMember -> selectedPack, otherMember -> otherPack),
      SortedMap(
        selectedMember -> List(
          binding(selectedMember, PackageBindings.Scope.Library(firstIdentity))
        ),
        otherMember -> List(
          binding(otherMember, PackageBindings.Scope.Library(secondIdentity))
        )
      ),
      SortedMap.empty,
      None,
      SortedMap(
        firstIdentity -> first,
        secondIdentity -> second
      )(using libraryIdentityOrdering),
      SortedMap.empty,
      SortedMap.empty(using PackageBindings.packageOwnerOrdering),
      SortedMap.empty(using PackageBindings.packageOwnerOrdering),
      SortedSet.empty[Unit](using Ordering.Unit),
      None,
      Nil,
      Some(HashValue[Algo.Sha256]("0" * 64))
    )

    Par.withEC {
      import MixedCompilationSource.compilationSource
      val namespace = CompilationSource.namespace(mixed)
      type Ref = (MixedScopeKey, PackageName, Identifier)
      given Ordering[Ref] = Ordering.Tuple3(using
        MixedScopeKey.ordering,
        summon[Ordering[PackageName]],
        summon[Ordering[Identifier]]
      )
      val typedPackages
          : Map[MixedScopeKey, Map[PackageName, Package.Typed[Any]]] = Map(
        selectedKey -> Map(selectedMember -> selectedPack),
        otherKey -> Map(otherMember -> otherPack),
        firstKey -> Map(api -> first.implementations.toMap(api)),
        secondKey -> Map(api -> second.implementations.toMap(api)),
        predefKey -> Map(PackageName.PredefName -> PackageMap.predefCompiled)
      )
      val ownerByRef = Map(
        (selectedKey, selectedMember) -> selectedKey,
        (selectedKey, api) -> firstKey,
        (selectedKey, PackageName.PredefName) -> predefKey,
        (otherKey, otherMember) -> otherKey,
        (otherKey, api) -> secondKey,
        (otherKey, PackageName.PredefName) -> predefKey,
        (firstKey, api) -> firstKey,
        (firstKey, PackageName.PredefName) -> predefKey,
        (secondKey, api) -> secondKey,
        (secondKey, PackageName.PredefName) -> predefKey,
        (predefKey, PackageName.PredefName) -> predefKey
      )
      val rootOwner =
        Map(selectedMember -> selectedKey, otherMember -> otherKey)
      val typedBindings: Set[Ref] = typedPackages.iterator.flatMap {
        case (scope, packages) =>
          packages.iterator.flatMap { case (packageName, pack) =>
            pack.lets.iterator.map { case (name, _, _) =>
              (scope, packageName, name: Identifier)
            }
          }
      }.toSet

      def oracle(roots: Set[(PackageName, Identifier)]): Set[Ref] = {
        def dependencies(ref: Ref): List[Ref] = ref match {
          case (scope, packageName, bindable: Identifier.Bindable) =>
            typedPackages
              .get(scope)
              .flatMap(_.get(packageName))
              .flatMap(_.program._1.getLet(bindable))
              .toList
              .flatMap(_._2.globals)
              .map { case (dependency, name) =>
                val owner = ownerByRef.getOrElse(
                  (scope, dependency),
                  fail(s"missing oracle owner for $scope -> $dependency")
                )
                (owner, dependency, name)
              }
          case _ => Nil
        }
        val scopedRoots = roots.toList.map { case (packageName, name) =>
          (rootOwner(packageName), packageName, name)
        }
        Dag.transitiveSet(scopedRoots)(dependencies)
      }

      def retained(
          namespace: CompilationNamespace[MixedScopeKey]
      ): Set[Ref] =
        namespace
          .compiledWithMatchlessOptions(
            LocalPassOptions.None,
            enableGlobalInlining = false
          )
          .iterator
          .flatMap { case (scope, packages) =>
            packages.iterator.flatMap { case (packageName, lets) =>
              lets.iterator.map { case (name, _) =>
                (scope, packageName, name: Identifier)
              }
            }
          }
          .toSet

      val rootCases = List(
        Set.empty[(PackageName, Identifier)],
        Set(selectedMember -> (result: Identifier)),
        Set(otherMember -> (result: Identifier)),
        Set(
          selectedMember -> (result: Identifier),
          otherMember -> (result: Identifier)
        )
      )
      rootCases.foreach { selectedRoots =>
        val shaken = namespace.treeShake(selectedRoots)
        assertEquals(
          retained(shaken),
          oracle(selectedRoots).intersect(typedBindings)
        )
      }

      val shaken = namespace.treeShake(roots)
      val compiled = shaken.compiledWithMatchlessOptions(
        LocalPassOptions.None,
        enableGlobalInlining = false
      )
      assert(compiled(selectedKey)(selectedMember).exists(_._1 == result))
      assert(compiled(firstKey)(api).exists(_._1 == Identifier.Name("pick")))
      assert(!compiled(secondKey)(api).exists(_._1 == Identifier.Name("pick")))
      assert(
        shaken
          .externals(predefKey)(PackageName.PredefName)
          .exists(_._1 == Identifier.Name("add"))
      )
      assert(
        oracle(roots).contains(
          (predefKey, PackageName.PredefName, Identifier.Name("add"))
        )
      )
    }
  }

  test("clang gen avoids cross-library helper calls after Matchless inlining") {
    val predefIface = Package.interfaceOf(PackageMap.predefCompiled)
    val helperPackName = PackageName.parts("Helper", "Bool")
    val rootPackName = PackageName.parts("Root", "Main")
    val mainName = Identifier.Name("main")

    val helperSrc =
      """package Helper/Bool
        |
        |export choose
        |
        |def choose(flag: Bool, on_true: Int) -> Int:
        |  if flag:
        |    on_true
        |  else:
        |    0
        |""".stripMargin

    val helperPm = typeCheck(helperSrc, predefIface :: Nil)
    val helperPack = helperPm.toMap(helperPackName)
    val helperIface = Package.interfaceOf(helperPack)

    val rootSrc =
      """package Root/Main
        |
        |from Helper/Bool import choose
        |
        |def expensive(i: Int) -> Int:
        |  if False:
        |    0
        |  else:
        |    i
        |
        |main = choose(False, expensive(1))
        |""".stripMargin

    val rootPm = typeCheck(rootSrc, predefIface :: helperIface :: Nil)

    val helperVersion = Version(1, 0, 0)
    val rootVersion = Version(1, 0, 0)

    val helperLib = DecodedLibrary[Algo.Blake3](
      name = Name("helper"),
      version = helperVersion,
      hashValue = HashValue[Algo.Blake3]("00"),
      protoLib = proto.Library(
        name = "helper",
        descriptor =
          Some(proto.LibDescriptor(version = Some(helperVersion.toProto)))
      ),
      interfaces = helperIface :: Nil,
      implementations = helperPm
    )

    val rootLib = DecodedLibrary[Algo.Blake3](
      name = Name("root"),
      version = rootVersion,
      hashValue = HashValue[Algo.Blake3]("00"),
      protoLib = proto.Library(
        name = "root",
        descriptor =
          Some(proto.LibDescriptor(version = Some(rootVersion.toProto)))
      ),
      interfaces = Nil,
      implementations = rootPm
    )

    val helperDl = DecodedLibraryWithDeps(helperLib, SortedMap.empty)
    val rootDl =
      DecodedLibraryWithDeps(
        rootLib,
        SortedMap(helperDl.nameVersion -> helperDl)
      )

    Par.withEC {
      ClangGen(rootDl).renderMain(
        rootPackName,
        mainName,
        Code.Ident("run_main")
      ) match {
        case Right(doc) =>
          val rendered = doc.render(120)
          val mainFn =
            extractCFunction(rendered, "bsts_glob_Root_l_Main_l_main")
          assertEquals(
            mainFn.contains("bsts_glob_Helper_l_Bool_l_choose"),
            false,
            mainFn
          )
        case Left(err) =>
          fail(err.display.render(80))
      }
    }
  }

  test("clang gen emits bsts_test_run_prog for ProgTest entries") {
    val predefIface = Package.interfaceOf(PackageMap.predefCompiled)

    val progSrc =
      """package Bosatsu/Prog
        |
        |export Prog(), ProgTest(), pure
        |
        |enum Prog[e, a]:
        |  Pure(get: a)
        |
        |def pure[a](a: a) -> forall e. Prog[e, a]:
        |  Pure(a)
        |
        |struct ProgTest(test_fn: List[String] -> Prog[String, Test])
        |""".stripMargin

    val progPm = typeCheck(progSrc, predefIface :: Nil)
    val progPack = progPm.toMap(PackageName.parts("Bosatsu", "Prog"))
    val progIface = Package.interfaceOf(progPack)

    val rootSrc =
      """package Root/Main
        |
        |from Bosatsu/Prog import ProgTest, pure
        |
        |tests = ProgTest(_ -> pure(Assertion(True, "ok")))
        |""".stripMargin

    val rootPm = typeCheck(rootSrc, predefIface :: progIface :: Nil)

    val progVersion = Version(1, 0, 0)
    val rootVersion = Version(1, 0, 0)

    val progLib = DecodedLibrary[Algo.Blake3](
      name = Name("prog"),
      version = progVersion,
      hashValue = HashValue[Algo.Blake3]("00"),
      protoLib = proto.Library(
        name = "prog",
        descriptor =
          Some(proto.LibDescriptor(version = Some(progVersion.toProto)))
      ),
      interfaces = progIface :: Nil,
      implementations = progPm
    )

    val rootLib = DecodedLibrary[Algo.Blake3](
      name = Name("root"),
      version = rootVersion,
      hashValue = HashValue[Algo.Blake3]("00"),
      protoLib = proto.Library(
        name = "root",
        descriptor =
          Some(proto.LibDescriptor(version = Some(rootVersion.toProto)))
      ),
      interfaces = Nil,
      implementations = rootPm
    )

    val progDl = DecodedLibraryWithDeps(progLib, SortedMap.empty)
    val rootDl =
      DecodedLibraryWithDeps(
        rootLib,
        SortedMap(progDl.nameVersion -> progDl)
      )

    Par.withEC {
      val values = rootDl.lib.implementations.testEntries.toList
        .collect { case (pn, Right(entry)) =>
          (pn, entry)
        }
        .sortBy(_._1)
      ClangGen(rootDl).renderTests(values) match {
        case Right(doc) =>
          val rendered = doc.render(120)
          assert(rendered.contains("bsts_test_run_prog"), rendered)
          assert(rendered.contains("static BValue bsts_c_t_test"), rendered)
          assert(rendered.contains("BSTS_STATIC_FN_INIT(1,"), rendered)
          assert(
            rendered.contains("return BSTS_VALUE_FROM_PTR(&bsts_c_fn_"),
            rendered
          )
          assert(
            rendered.contains("_Static_assert(BSTS_RUNTIME_ABI == 3,"),
            rendered
          )
          val gcInit = rendered.indexOf("BSTS_GC_INIT();")
          val initStatics = rendered.indexOf("init_statics();")
          val freeStatics = rendered.indexOf("atexit(free_statics);")
          val runProg = rendered.indexOf("bsts_test_run_prog")
          assert(gcInit >= 0, rendered)
          assert(initStatics > gcInit, rendered)
          assert(freeStatics > initStatics, rendered)
          assert(runProg > freeStatics, rendered)
        case Left(err) =>
          fail(err.display.render(80))
      }
    }
  }

  test("clang gen emits Main initialization before Prog runner") {
    val predefIface = Package.interfaceOf(PackageMap.predefCompiled)
    val rootPackName = PackageName.parts("Root", "Main")
    val mainName = Identifier.Name("main")

    val rootSrc =
      """package Root/Main
        |
        |main = 0
        |""".stripMargin

    val rootPm = typeCheck(rootSrc, predefIface :: Nil)
    val rootVersion = Version(1, 0, 0)
    val rootLib = DecodedLibrary[Algo.Blake3](
      name = Name("root"),
      version = rootVersion,
      hashValue = HashValue[Algo.Blake3]("00"),
      protoLib = proto.Library(
        name = "root",
        descriptor = Some(
          proto.LibDescriptor(version = Some(rootVersion.toProto))
        )
      ),
      interfaces = Nil,
      implementations = rootPm
    )
    val rootDl =
      DecodedLibraryWithDeps(rootLib, SortedMap.empty)

    Par.withEC {
      ClangGen(rootDl).renderMain(
        rootPackName,
        mainName,
        Code.Ident("bsts_Bosatsu_Prog_run_main")
      ) match {
        case Right(doc) =>
          val rendered = doc.render(120)
          assert(
            rendered.contains("_Static_assert(BSTS_RUNTIME_ABI == 3,"),
            rendered
          )
          val gcInit = rendered.indexOf("BSTS_GC_INIT();")
          val initStatics = rendered.indexOf("init_statics();")
          val freeStatics = rendered.indexOf("atexit(free_statics);")
          val mainValue = rendered.indexOf("BValue main_value =")
          val runMain = rendered.indexOf(
            "return bsts_Bosatsu_Prog_run_main(",
            mainValue
          )
          assert(gcInit >= 0, rendered)
          assert(initStatics > gcInit, rendered)
          assert(freeStatics > initStatics, rendered)
          assert(mainValue > freeStatics, rendered)
          assert(runMain > mainValue, rendered)
        case Left(err) =>
          fail(err.display.render(80))
      }
    }
  }

  test("clang gen includes Bosatsu/Prog black_box external when referenced") {
    val predefIface = Package.interfaceOf(PackageMap.predefCompiled)

    val progSrc =
      """package Bosatsu/Prog
        |
        |export Prog(), ProgTest(), pure, black_box, await
        |
        |external type Prog[e: +*, a: +*]
        |
        |external def pure[a](a: a) -> forall e. Prog[e, a]
        |external def flat_map[e, a, b](prog: Prog[e, a], fn: a -> Prog[e, b]) -> Prog[e, b]
        |external def black_box[a](a: a) -> forall e. Prog[e, Unit]
        |
        |def await(p, fn): p.flat_map(fn)
        |
        |struct ProgTest(test_fn: List[String] -> Prog[String, Test])
        |""".stripMargin

    val progPm = typeCheck(progSrc, predefIface :: Nil)
    val progPack = progPm.toMap(PackageName.parts("Bosatsu", "Prog"))
    val progIface = Package.interfaceOf(progPack)

    val rootSrc =
      """package Root/Main
        |
        |from Bosatsu/Prog import ProgTest, pure, black_box, await
        |
        |tests = ProgTest(_ ->
        |  black_box("probe").await(_ -> pure(Assertion(True, "ok")))
        |)
        |""".stripMargin

    val rootPm = typeCheck(rootSrc, predefIface :: progIface :: Nil)

    val progVersion = Version(1, 0, 0)
    val rootVersion = Version(1, 0, 0)

    val progLib = DecodedLibrary[Algo.Blake3](
      name = Name("prog"),
      version = progVersion,
      hashValue = HashValue[Algo.Blake3]("00"),
      protoLib = proto.Library(
        name = "prog",
        descriptor =
          Some(proto.LibDescriptor(version = Some(progVersion.toProto)))
      ),
      interfaces = progIface :: Nil,
      implementations = progPm
    )

    val rootLib = DecodedLibrary[Algo.Blake3](
      name = Name("root"),
      version = rootVersion,
      hashValue = HashValue[Algo.Blake3]("00"),
      protoLib = proto.Library(
        name = "root",
        descriptor =
          Some(proto.LibDescriptor(version = Some(rootVersion.toProto)))
      ),
      interfaces = Nil,
      implementations = rootPm
    )

    val progDl = DecodedLibraryWithDeps(progLib, SortedMap.empty)
    val rootDl =
      DecodedLibraryWithDeps(
        rootLib,
        SortedMap(progDl.nameVersion -> progDl)
      )

    Par.withEC {
      val values = rootDl.lib.implementations.testEntries.toList
        .collect { case (pn, Right(entry)) =>
          (pn, entry)
        }
        .sortBy(_._1)
      ClangGen(rootDl).renderTests(values) match {
        case Right(doc) =>
          val rendered = doc.render(120)
          assert(
            rendered.contains("bsts_glob_Bosatsu_l_Prog_l_black__box"),
            rendered
          )
        case Left(err) =>
          fail(err.display.render(80))
      }
    }
  }

  test("clang gen includes Bosatsu/Prog Var externals when referenced") {
    val predefIface = Package.interfaceOf(PackageMap.predefCompiled)
    val progSrc = Predef.loadFileInCompile("test_workspace/Prog.bosatsu")

    val progPm = typeCheck(progSrc, predefIface :: Nil)
    val progPack = progPm.toMap(PackageName.parts("Bosatsu", "Prog"))
    val progIface = Package.interfaceOf(progPack)

    val rootSrc =
      """package Root/Main
        |
        |from Bosatsu/Prog import ProgTest, await, get, modify, new_var, pure, set, swap
        |
        |tests = ProgTest(_ -> (
        |  v <- new_var(0).await()
        |  _ <- set(v, 1).await()
        |  _ <- swap(v, 2).await()
        |  _ <- modify(v, _ -> (3, ())).await()
        |  n <- get(v).await()
        |  pure(Assertion(n matches 3, "ok"))
        |))
        |""".stripMargin

    val rootPm = typeCheck(rootSrc, predefIface :: progIface :: Nil)

    val progVersion = Version(1, 0, 0)
    val rootVersion = Version(1, 0, 0)

    val progLib = DecodedLibrary[Algo.Blake3](
      name = Name("prog"),
      version = progVersion,
      hashValue = HashValue[Algo.Blake3]("00"),
      protoLib = proto.Library(
        name = "prog",
        descriptor =
          Some(proto.LibDescriptor(version = Some(progVersion.toProto)))
      ),
      interfaces = progIface :: Nil,
      implementations = progPm
    )

    val rootLib = DecodedLibrary[Algo.Blake3](
      name = Name("root"),
      version = rootVersion,
      hashValue = HashValue[Algo.Blake3]("00"),
      protoLib = proto.Library(
        name = "root",
        descriptor =
          Some(proto.LibDescriptor(version = Some(rootVersion.toProto)))
      ),
      interfaces = Nil,
      implementations = rootPm
    )

    val progDl = DecodedLibraryWithDeps(progLib, SortedMap.empty)
    val rootDl =
      DecodedLibraryWithDeps(
        rootLib,
        SortedMap(progDl.nameVersion -> progDl)
      )

    Par.withEC {
      val values = rootDl.lib.implementations.testEntries.toList
        .collect { case (pn, Right(entry)) =>
          (pn, entry)
        }
        .sortBy(_._1)
      ClangGen(rootDl).renderTests(values) match {
        case Right(doc) =>
          val rendered = doc.render(120)
          assert(
            rendered.contains("bsts_glob_Bosatsu_l_Prog_l_new__var"),
            rendered
          )
          assert(rendered.contains("bsts_glob_Bosatsu_l_Prog_l_set"), rendered)
          assert(rendered.contains("bsts_glob_Bosatsu_l_Prog_l_swap"), rendered)
          assert(
            rendered.contains("bsts_glob_Bosatsu_l_Prog_l_modify"),
            rendered
          )
          assert(rendered.contains("bsts_glob_Bosatsu_l_Prog_l_get"), rendered)
        case Left(err) =>
          fail(err.display.render(80))
      }
    }
  }

  test(
    "library tree shake keeps dependency scopes used only by MatchGuard constructors"
  ) {
    val predefIface = Package.interfaceOf(PackageMap.predefCompiled)
    val depPackName = PackageName.parts("Dep", "Flag")
    val rootPackName = PackageName.parts("Root", "Main")
    val classifyName = Identifier.Name("classify")

    val depSrc =
      """package Dep/Flag
        |
        |export Flag()
        |
        |enum Flag: Hit, Miss
        |""".stripMargin

    val depPm = typeCheck(depSrc, predefIface :: Nil)
    val depPack = depPm.toMap(depPackName)
    val depIface = Package.interfaceOf(depPack)

    val rootSrc =
      """package Root/Main
        |
        |from Dep/Flag import Hit
        |export classify
        |exposes Dep/Flag
        |
        |def classify(x):
        |  match x:
        |    case _ if x matches Hit: 1
        |    case _: 0
        |""".stripMargin

    val rootPm = typeCheck(rootSrc, predefIface :: depIface :: Nil)

    val depVersion = Version(1, 0, 0)
    val rootVersion = Version(1, 0, 0)

    val depLib = DecodedLibrary[Algo.Blake3](
      name = Name("dep"),
      version = depVersion,
      hashValue = HashValue[Algo.Blake3]("00"),
      protoLib = proto.Library(
        name = "dep",
        descriptor =
          Some(proto.LibDescriptor(version = Some(depVersion.toProto)))
      ),
      interfaces = depIface :: Nil,
      implementations = depPm
    )

    val rootLib = DecodedLibrary[Algo.Blake3](
      name = Name("root"),
      version = rootVersion,
      hashValue = HashValue[Algo.Blake3]("00"),
      protoLib = proto.Library(
        name = "root",
        descriptor =
          Some(proto.LibDescriptor(version = Some(rootVersion.toProto)))
      ),
      interfaces = Nil,
      implementations = rootPm
    )

    val depDl = DecodedLibraryWithDeps(depLib, SortedMap.empty)
    val rootDl =
      DecodedLibraryWithDeps(
        rootLib,
        SortedMap(depDl.nameVersion -> depDl)
      )

    Par.withEC {
      val namespace = CompilationSource.namespace(rootDl)
      assertEquals(namespace.compiled.keySet.size, 2)

      val shaken =
        namespace.treeShake(Set((rootPackName, classifyName)))

      assertEquals(shaken.compiled.keySet.size, 2)

      val empty = namespace.treeShake(Set.empty)
      assert(empty.rootPackages.isEmpty)
      assertEquals(empty.compiled.keys.toList, List(namespace.rootKey))
      assert(empty.compiled(namespace.rootKey).isEmpty)
    }
  }
}
