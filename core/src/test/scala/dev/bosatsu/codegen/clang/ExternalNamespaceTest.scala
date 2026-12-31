package dev.bosatsu.codegen.clang

import dev.bosatsu.matchless.{FromTypedExpr, LocalPassOptions}
import dev.bosatsu.matchless.Syntax.matchless
import cats.Show
import cats.data.NonEmptyList
import dev.bosatsu.codegen.CompilationNamespace
import dev.bosatsu.graph.Toposort
import dev.bosatsu.hashing.{Algo, HashValue}
import dev.bosatsu.rankn.Type
import dev.bosatsu.{Identifier, Package, PackageName, TypeName}
import scala.collection.immutable.{SortedMap, SortedSet}

class ExternalNamespaceTest extends munit.FunSuite {
  private type K = String
  private val root = "root"
  private val packageName = PackageName.parts("Bosatsu", "Prog")
  private val externalName: Identifier.Bindable = Identifier.Name("print")

  private def namespace(
      externalsMap: SortedMap[K, Map[PackageName, List[
        (Identifier.Bindable, Type)
      ]]]
  ): CompilationNamespace[K] =
    namespace(
      externalsMap,
      SortedMap.empty[K, FromTypedExpr.Compiled[K]],
      Vector.empty
    )

  private def namespace(
      externalsMap: SortedMap[K, Map[PackageName, List[
        (Identifier.Bindable, Type)
      ]]],
      compiledValues: SortedMap[K, FromTypedExpr.Compiled[K]],
      layers: Vector[NonEmptyList[(K, PackageName)]]
  ): CompilationNamespace[K] =
    new CompilationNamespace[K] {
      implicit val keyOrder: Ordering[K] = Ordering.String
      val keyShow: Show[K] = Show.show(identity)

      def identOf(k: K, pn: PackageName): NonEmptyList[String] =
        if (k == root) pn.parts else pn.parts.prependList(List(s"_$k"))

      def depFor(src: K, pn: PackageName): K =
        if (pn.isPredef) "predef" else src
      def rootKey: K = root

      def topoSort: Toposort.Result[(K, PackageName)] =
        Toposort.Success(layers)
      def compiled: SortedMap[K, FromTypedExpr.Compiled[K]] =
        compiledValues
      def compiledWithMatchlessOptions(
          localPassOptions: LocalPassOptions,
          enableGlobalInlining: Boolean
      ): SortedMap[K, FromTypedExpr.Compiled[K]] =
        compiled
      def exportedValues(
          packageName: PackageName
      ): Option[Map[Identifier.Bindable, Type]] =
        None
      def exportedTestEntry(
          packageName: PackageName,
          bindable: Identifier.Bindable
      ): Option[Package.TestEntry[Any]] =
        None
      def testEntries: Map[
        PackageName,
        Either[Package.TestDiscoveryError, Package.TestEntry[
          Any
        ]]
      ] =
        Map.empty
      def mainValues(
          mainTypeFn: Type => Boolean
      ): Map[PackageName, (Identifier.Bindable, Type)] = Map.empty
      def externals
          : SortedMap[K, Map[PackageName, List[(Identifier.Bindable, Type)]]] =
        externalsMap
      def treeShake(
          roots: Set[(PackageName, Identifier)]
      ): CompilationNamespace[K] =
        this
      def rootPackages: SortedSet[PackageName] = SortedSet.empty
    }

  private def sha(char: Char): HashValue[Algo.Sha256] =
    HashValue[Algo.Sha256](char.toString * 64)

  test("externals use non-versioned namespace") {
    val dep = "dep_v1"
    val extType = Type.Fun(Type.StrType, Type.UnitType)

    val externalsMap
        : SortedMap[K, Map[PackageName, List[(Identifier.Bindable, Type)]]] =
      SortedMap(dep -> Map(packageName -> List((externalName, extType))))

    val ns = namespace(externalsMap)
    val externalsStub = new ClangGen(ns).generateExternalsStub
    assertEquals(
      externalsStub.keys.toList,
      List("bosatsu_ext_Bosatsu_l_Prog.h")
    )

    val rendered = externalsStub("bosatsu_ext_Bosatsu_l_Prog.h").render(80)
    assert(rendered.contains("bsts_glob_Bosatsu_l_Prog_l_print"))
    assert(!rendered.contains(dep))
  }

  test("supplied stubs leave out the packages the C runtime implements") {
    val extType = Type.Fun(Type.IntType, Type.IntType)
    val nativePackage = PackageName.parts("My", "Native")
    val ns = namespace(
      SortedMap(
        root -> Map(
          PackageName.PredefName -> List((Identifier.Name("add"), extType)),
          packageName -> List((externalName, extType)),
          nativePackage -> List((Identifier.Name("twice"), extType))
        )
      )
    )
    val gen = new ClangGen(ns)

    // The runtime's own header defines add inline: a stub of prototypes
    // beside the generated C would hide it and leave add undefined.
    assertEquals(
      gen.generateExternalsStub.keys.toList,
      List(
        "bosatsu_ext_Bosatsu_l_Predef.h",
        "bosatsu_ext_Bosatsu_l_Prog.h",
        "bosatsu_ext_My_l_Native.h"
      )
    )
    val supplied = gen.generateSuppliedExternalsStub
    assertEquals(supplied.keys.toList, List("bosatsu_ext_My_l_Native.h"))
    assert(
      supplied("bosatsu_ext_My_l_Native.h")
        .render(80)
        .contains("bsts_glob_My_l_Native_l_twice")
    )
  }

  test("native bindings share a C symbol only for one implementation and ABI") {
    val left = "release_1"
    val right = "release_2"
    val extType = Type.Fun(Type.StrType, Type.UnitType)
    val ns = namespace(
      SortedMap(
        left -> Map(packageName -> List(externalName -> extType)),
        right -> Map(packageName -> List(externalName -> extType))
      )
    )
    val gen = new ClangGen(ns)
    val binding = gen.ExternalResolver.NativeBinding(
      sha('a'),
      "native.h",
      Some("shared_print")
    )
    val mappings = List(
      ((left, packageName, externalName), binding),
      ((right, packageName, externalName), binding)
    )
    val generatedHeaders = mappings.permutations.map { permutation =>
      val resolver = gen.ExternalResolver
        .nativeBindings(permutation)
        .fold(error => fail(error.display.render(80)), identity)
      assertEquals(
        resolver(left, packageName, externalName).map(_._2.name),
        Some("shared_print")
      )
      assertEquals(
        resolver(right, packageName, externalName).map(_._2.name),
        Some("shared_print")
      )
      resolver.generateExternalsStub("native.h").render(80)
    }.toList
    assertEquals(generatedHeaders.distinct.size, 1)

    val header = generatedHeaders.head
    assertEquals(header.split("shared_print", -1).length - 1, 1)

    val defaultSymbol = gen.ExternalResolver
      .nativeBindings(
        List(
          (
            (left, packageName, externalName),
            gen.ExternalResolver.NativeBinding(sha('a'), "native.h", None)
          )
        )
      )
      .fold(error => fail(error.display.render(80)), identity)
    assertEquals(
      defaultSymbol(left, packageName, externalName).map(_._2.name),
      Some(gen.generatedName(root, packageName, externalName).name)
    )
  }

  test(
    "native bindings reject equal signatures from distinct implementations"
  ) {
    val left = "release_1"
    val right = "release_2"
    val extType = Type.Fun(Type.StrType, Type.UnitType)
    val ns = namespace(
      SortedMap(
        left -> Map(packageName -> List(externalName -> extType)),
        right -> Map(packageName -> List(externalName -> extType))
      )
    )
    val gen = new ClangGen(ns)
    val mappings = List(
      (
        (left, packageName, externalName),
        gen.ExternalResolver
          .NativeBinding(sha('a'), "native.h", Some("shared_print"))
      ),
      (
        (right, packageName, externalName),
        gen.ExternalResolver
          .NativeBinding(sha('b'), "native.h", Some("shared_print"))
      )
    )

    val result = gen.ExternalResolver.nativeBindings(mappings)
    assert(
      result.left.toOption.exists(
        _.display
          .render(80)
          .contains("distinct verified native implementations")
      )
    )

    val reversed = gen.ExternalResolver.nativeBindings(mappings.reverse)
    assert(
      reversed.left.toOption.exists(
        _.display
          .render(80)
          .contains("distinct verified native implementations")
      )
    )
  }

  test("distinct native implementations can use separate C symbols") {
    val left = "release_1"
    val right = "release_2"
    val extType = Type.Fun(Type.StrType, Type.UnitType)
    val gen = new ClangGen(
      namespace(
        SortedMap(
          left -> Map(packageName -> List(externalName -> extType)),
          right -> Map(packageName -> List(externalName -> extType))
        )
      )
    )

    val resolver = gen.ExternalResolver
      .nativeBindings(
        List(
          (
            (left, packageName, externalName),
            gen.ExternalResolver
              .NativeBinding(sha('a'), "native.h", Some("print_v1"))
          ),
          (
            (right, packageName, externalName),
            gen.ExternalResolver
              .NativeBinding(sha('b'), "native.h", Some("print_v2"))
          )
        )
      )
      .fold(error => fail(error.display.render(80)), identity)

    assertEquals(
      resolver(left, packageName, externalName).map(_._2.name),
      Some("print_v1")
    )
    assertEquals(
      resolver(right, packageName, externalName).map(_._2.name),
      Some("print_v2")
    )
  }

  test(
    "native bindings reject incompatible function types for a shared symbol"
  ) {
    val left = "release_1"
    val right = "release_2"
    val ns = namespace(
      SortedMap(
        left -> Map(
          packageName -> List(
            externalName -> Type.Fun(Type.StrType, Type.UnitType)
          )
        ),
        right -> Map(
          packageName -> List(
            externalName -> Type.Fun(Type.IntType, Type.UnitType)
          )
        )
      )
    )
    val gen = new ClangGen(ns)
    val binding = gen.ExternalResolver.NativeBinding(
      sha('a'),
      "native.h",
      Some("shared_print")
    )

    val result = gen.ExternalResolver.nativeBindings(
      List(
        ((left, packageName, externalName), binding),
        ((right, packageName, externalName), binding)
      )
    )
    assert(
      result.left.toOption.exists(
        _.display
          .render(80)
          .contains("incompatible scoped external declarations")
      )
    )
  }

  test("native ABI checks distinguish same-named types from private scopes") {
    val left = "release_1"
    val right = "release_2"
    val shared = PackageName.parts("Example", "Shared")
    val sharedType =
      Type.const(shared, TypeName(Identifier.Constructor("Value")))
    val extType = Type.Fun(sharedType, Type.UnitType)
    val ns = namespace(
      SortedMap(
        left -> Map(packageName -> List(externalName -> extType)),
        right -> Map(packageName -> List(externalName -> extType))
      )
    )
    val gen = new ClangGen(ns)
    val binding = gen.ExternalResolver.NativeBinding(
      sha('a'),
      "native.h",
      Some("shared_print")
    )

    val result = gen.ExternalResolver.nativeBindings(
      List(
        ((left, packageName, externalName), binding),
        ((right, packageName, externalName), binding)
      )
    )
    assert(
      result.left.toOption.exists(
        _.display
          .render(80)
          .contains("incompatible scoped external declarations")
      )
    )
  }

  test("native providers must match a declaration in their exact scope") {
    val dep = "release_1"
    val extType = Type.Fun(Type.StrType, Type.UnitType)
    val gen = new ClangGen(
      namespace(
        SortedMap(
          dep -> Map(packageName -> List(externalName -> extType))
        )
      )
    )
    val binding = gen.ExternalResolver.NativeBinding(sha('a'), "native.h", None)

    val result = gen.ExternalResolver.nativeBindings(
      List(
        (("different_scope", packageName, externalName), binding)
      )
    )
    assert(
      result.left.toOption.exists(
        _.display.render(80).contains("no external declaration in that scope")
      )
    )

    val noProvider = gen.ExternalResolver
      .nativeBindings(Nil)
      .fold(error => fail(error.display.render(80)), identity)
    assertEquals(noProvider(dep, packageName, externalName), None)
  }

  test("Predef bindings retain the standard runtime resolver") {
    val predefName: Identifier.Bindable = Identifier.Name("print")
    val extType = Type.Fun(Type.StrType, Type.UnitType)
    val gen = new ClangGen(
      namespace(
        SortedMap(
          "predef" -> Map(PackageName.PredefName -> List(predefName -> extType))
        )
      )
    )
    val resolver = gen.ExternalResolver
      .nativeBindings(Nil)
      .fold(error => fail(error.display.render(80)), identity)

    assert(resolver("predef", PackageName.PredefName, predefName).nonEmpty)
  }

  test("explicit native aliases cannot reuse a Predef runtime symbol") {
    val nativePackage = PackageName.parts("Native/Api")
    val nativeName = Identifier.Name("native_value")
    val runtimeName = Identifier.Name("popcount_Int")
    val tpe = Type.Fun(Type.IntType, Type.IntType)
    val gen = new ClangGen(
      namespace(
        SortedMap(
          "native" -> Map(nativePackage -> List(nativeName -> tpe)),
          "predef" -> Map(PackageName.PredefName -> List(runtimeName -> tpe))
        )
      )
    )
    val runtimeSymbol =
      gen.generatedName(root, PackageName.PredefName, runtimeName).name
    val resolved = gen.ExternalResolver.nativeBindings(
      List(
        (
          ("native", nativePackage, nativeName),
          gen.ExternalResolver
            .NativeBinding(sha('a'), "native.h", Some(runtimeSymbol))
        )
      )
    )

    assert(
      resolved.left.toOption.exists(
        _.display.render(80).contains("implicit Predef runtime")
      )
    )
  }

  test("explicit native aliases cannot reuse a loose emitted value symbol") {
    val nativePackage = PackageName.parts("Native/Api")
    val nativeName = Identifier.Name("native_value")
    val valuePackage = PackageName.parts("Demo/Values")
    val valueName = Identifier.Name("retained")
    val tpe = Type.Fun(Type.IntType, Type.IntType)
    val externals = SortedMap(
      "native_left" -> Map(nativePackage -> List(nativeName -> tpe)),
      "native_right" -> Map(nativePackage -> List(nativeName -> tpe))
    )
    val compiled = SortedMap(
      "loose" -> Map(
        valuePackage -> List(
          valueName -> matchless("loose")("1")
        )
      )
    )
    val gen = new ClangGen(
      namespace(
        externals,
        compiled,
        Vector(NonEmptyList.one(("loose", valuePackage)))
      )
    )
    val valueSymbol = gen.generatedName("loose", valuePackage, valueName).name
    val sameProvider = gen.ExternalResolver.NativeBinding(
      sha('a'),
      "native.h",
      Some(valueSymbol)
    )
    val sharedAliases = List(
      (("native_left", nativePackage, nativeName), sameProvider),
      (("native_right", nativePackage, nativeName), sameProvider)
    )
    val outcomes = sharedAliases.permutations.map { mappings =>
      gen.ExternalResolver
        .nativeBindings(mappings)
        .left
        .toOption
        .exists(_.display.render(80).contains("emitted Bosatsu value"))
    }.toList
    assertEquals(outcomes, List(true, true))

    val otherProvider = gen.ExternalResolver.NativeBinding(
      sha('b'),
      "native.h",
      Some(valueSymbol)
    )
    assert(
      gen.ExternalResolver
        .nativeBindings(
          List(
            (("native_left", nativePackage, nativeName), otherProvider)
          )
        )
        .isLeft
    )
  }

  test("effective native symbols cannot collide with generated C") {
    val pack = PackageName.parts("Native", "Api")
    val name = Identifier.Name("native_value")
    val tpe = Type.Fun(Type.IntType, Type.IntType)
    val externals = SortedMap(
      "native" -> Map(pack -> List((name: Identifier.Bindable) -> tpe))
    )
    // A root value and a library value: the library scope gives
    // version-qualified generated names.
    val library = "lib_v1"
    val compiled = SortedMap(
      root -> Map(
        pack -> List((name: Identifier.Bindable) -> matchless(root)("1"))
      ),
      library -> Map(
        pack -> List((name: Identifier.Bindable) -> matchless(library)("2"))
      )
    )
    val gen = new ClangGen(
      namespace(
        externals,
        compiled,
        Vector(NonEmptyList.of((root, pack), (library, pack)))
      )
    )
    val accessor = gen.generatedName(root, pack, name).name
    val libraryAccessor = gen.generatedName(library, pack, name).name
    assertNotEquals(accessor, libraryAccessor)

    def resolve(alias: Option[String]) =
      gen.ExternalResolver.nativeBindings(
        List(
          (
            ("native", pack, name),
            gen.ExternalResolver.NativeBinding(sha('a'), "native.h", alias)
          )
        )
      )

    val occupied: List[Option[String]] = None :: List(
      accessor,
      accessor.replace("bsts_glob_", "bsts_init_"),
      accessor.replace("bsts_glob_", "bsts_stat_"),
      libraryAccessor,
      libraryAccessor.replace("bsts_glob_", "bsts_init_"),
      libraryAccessor.replace("bsts_glob_", "bsts_stat_"),
      "main",
      "_native",
      "__native",
      "bsts_c_t_lifted0",
      "bsts_c_l_tmp1"
    ).map(Some(_))
    occupied.foreach { alias =>
      val message = resolve(alias).left.toOption.map(_.display.render(80))
      assert(
        message.exists(_.contains("already owned by")),
        s"accepted occupied symbol $alias: $message"
      )
    }

    // The default name gets the same check as an explicit alias, so equal
    // effective symbols give the same diagnostic.
    assertEquals(
      resolve(None).left.toOption.map(_.display.render(80)),
      resolve(Some(accessor)).left.toOption.map(_.display.render(80))
    )

    val renamed = resolve(Some("native_value_impl"))
      .fold(error => fail(error.display.render(80)), identity)
    assertEquals(
      renamed("native", pack, name).map(_._2.name),
      Some("native_value_impl")
    )
  }

  test("checked generated names match the names emission writes") {
    val pack = PackageName.parts("Demo", "Values")
    val name = Identifier.Name("cached")
    val externalPack = PackageName.parts("Native", "Api")
    val externalName = Identifier.Name("native_value")
    val tpe = Type.Fun(Type.IntType, Type.IntType)
    // A non-function top-level value is emitted with an accessor, a static
    // cache and an initializer.
    val compiled = SortedMap(
      root -> Map(
        pack -> List(
          (name: Identifier.Bindable) -> matchless(root)("\"cached value\"")
        )
      )
    )
    val gen = new ClangGen(
      namespace(
        SortedMap(
          "native" -> Map(
            externalPack -> List((externalName: Identifier.Bindable) -> tpe)
          )
        ),
        compiled,
        Vector(NonEmptyList.one((root, pack)))
      )
    )
    val rendered = gen
      .renderMain(
        pack,
        name,
        Code.Ident("run_main"),
        gen.ExternalResolver.stdExternals
      )
      .fold(error => fail(error.display.render(80)), _.render(80))
    val accessor = gen.generatedName(root, pack, name).name
    val emitted = List(
      accessor,
      accessor.replace("bsts_glob_", "bsts_stat_"),
      accessor.replace("bsts_glob_", "bsts_init_")
    )
    emitted.foreach { symbol =>
      assert(rendered.contains(symbol), s"missing $symbol in:\n$rendered")
      val rejected = gen.ExternalResolver.nativeBindings(
        List(
          (
            ("native", externalPack, externalName),
            gen.ExternalResolver
              .NativeBinding(sha('a'), "native.h", Some(symbol))
          )
        )
      )
      assert(rejected.isLeft, s"accepted emitted symbol $symbol")
    }
  }
}
