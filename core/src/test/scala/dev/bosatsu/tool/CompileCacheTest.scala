package dev.bosatsu.tool

import cats.{Monad, Parallel}
import cats.data.{Chain, Ior, NonEmptyList}
import cats.syntax.all._
import dev.bosatsu.cache.{CompileCache, FsKey, InferCache, InferPhases}
import dev.bosatsu.graph.CanPromise
import dev.bosatsu.hashing.{Algo, HashValue}
import dev.bosatsu.{
  CompileOptions,
  HasRegion,
  Identifier,
  LocationMap,
  MemoryMain,
  Package,
  PackageError,
  PackageMap,
  PackageName,
  Par,
  ProtoConverter,
  Region,
  TypedExpr
}
import dev.bosatsu.library.{Name, Version}
import munit.FunSuite
import scala.collection.mutable
import scala.collection.immutable.SortedMap

class CompileCacheTest extends FunSuite {
  private type ErrorOr[A] = Either[Throwable, A]
  private type F[A] = MemoryMain.StateF[ErrorOr][A]

  private val platform = MemoryMain.memoryPlatformIO[ErrorOr]
  private val cacheDir = Chain("cache")
  private val cache = CompileCache.filesystem(cacheDir, platform)
  private val sourceCacheDir = Chain("source-cache")

  private given Monad[F] = platform.moduleIOMonad
  private given Parallel[F] = platform.parallelF
  private given CanPromise[F] = platform.canPromiseF

  private val sourceFixture =
    """package Cache/SourceCacheFixture
      |export select
      |def select(opt: Option[Int]) -> Int:
      |  match opt:
      |    case Some(v): v
      |    case None: 0
      |""".stripMargin
  private val sourceFixtureParsed = parsePackage(sourceFixture)

  final private case class FinishCall(
      packageName: PackageName,
      compileOptions: CompileOptions
  )

  final private class CountingPhases extends InferPhases {
    private val calls = mutable.ListBuffer.empty[FinishCall]

    def finishes: List[FinishCall] = calls.toList

    override val id: String = InferPhases.default.id

    override def dependencyInterface(
        pack: Package.Typed[Any]
    ): Package.Interface =
      InferPhases.default.dependencyInterface(pack)

    override def finishPackage(
        pack: Package.Inferred,
        depIfaces: SortedMap[PackageName, Package.Interface],
        compileOptions: CompileOptions
    ): Package.Inferred = {
      calls += FinishCall(pack.name, compileOptions)
      InferPhases.default.finishPackage(pack, depIfaces, compileOptions)
    }
  }

  final private class RecordingCache(
      delegate: InferCache[F, CompileCache.GenerateKeyInput, Package.Compiled] {
        type Key = FsKey
      }
  ) extends InferCache[F, CompileCache.GenerateKeyInput, Package.Compiled] {
    override type Key = FsKey

    private val generatedKeys = mutable.Map.empty[PackageName, FsKey]

    def keys: Map[PackageName, FsKey] = generatedKeys.toMap

    override def generateKey(input: CompileCache.GenerateKeyInput): F[FsKey] =
      delegate.generateKey(input).map { key =>
        generatedKeys.update(input._1, key)
        key
      }

    override def get(key: FsKey): F[Option[Package.Compiled]] =
      delegate.get(key)

    override def put(key: FsKey, value: Package.Compiled): F[Unit] =
      delegate.put(key, value)
  }

  final private case class SourceCacheRun(
      state: MemoryMain.State,
      result: Ior[NonEmptyList[PackageError], PackageMap.Compiled],
      finishes: List[FinishCall],
      keys: Map[PackageName, FsKey]
  )

  private def parsePackage(source: String): Package.Parsed =
    Package.parser.parseAll(source) match {
      case Right(pack) => pack
      case Left(err)   => fail(s"parse failure: $err")
    }

  private def compilePackage(
      source: String,
      depIfaces: List[Package.Interface],
      compileOptions: CompileOptions
  ): Package.Compiled = {
    val parsed = parsePackage(source)
    val checked = Par.noParallelism {
      PackageMap.typeCheckParsed(
        cats.data.NonEmptyList.one((("test", LocationMap(source)), parsed)),
        depIfaces,
        "predef",
        compileOptions
      )
    }

    checked.toOption match {
      case Some(packMap) =>
        packMap.toMap.get(parsed.name).getOrElse {
          fail(s"missing compiled package ${parsed.name}")
        }
      case None =>
        fail(s"typecheck failed: $checked")
    }
  }

  private def runF[A](
      fa: F[A],
      state: MemoryMain.State
  ): (MemoryMain.State, A) =
    fa.run(state) match {
      case Right(value) => value
      case Left(err)    => fail(Option(err.getMessage).getOrElse(err.toString))
    }

  private def compileSourceFixture(
      compileOptions: CompileOptions,
      state: MemoryMain.State
  ): SourceCacheRun = {
    val phases = new CountingPhases
    val cache =
      new RecordingCache(CompileCache.filesystem(sourceCacheDir, platform))
    val source = PackageMap.SourceUnit.fromParsed[F, String](
      "source-cache-fixture",
      LocationMap(sourceFixture),
      sourceFixtureParsed
    )
    val (nextState, result) = runF(
      PackageMap.typeCheckSources[F, String](
        NonEmptyList.one(source),
        Nil,
        "source-cache-predef",
        compileOptions,
        cache,
        phases
      ),
      state
    )
    SourceCacheRun(nextState, result, phases.finishes, cache.keys)
  }

  private def compiledPackages(
      result: Ior[NonEmptyList[PackageError], PackageMap.Compiled]
  ): PackageMap.Compiled =
    result match {
      case Ior.Right(compiled)   => compiled
      case Ior.Both(_, compiled) => compiled
      case Ior.Left(errors)      => fail(s"source compilation failed: $errors")
    }

  private def diagnostics(
      result: Ior[NonEmptyList[PackageError], PackageMap.Compiled]
  ): List[PackageError] =
    result match {
      case Ior.Right(_)        => Nil
      case Ior.Both(errors, _) => errors.toList
      case Ior.Left(errors)    => errors.toList
    }

  private def encodedPackages(
      result: Ior[NonEmptyList[PackageError], PackageMap.Compiled]
  ) =
    compiledPackages(result).toMap.toList.sortBy(_._1).map { case (_, pack) =>
      ProtoConverter
        .packageToProto(pack)
        .fold(
          err => fail(s"failed to encode ${pack.name}: $err"),
          identity
        )
    }

  private def assertEquivalentSourceResults(
      expected: SourceCacheRun,
      actual: SourceCacheRun
  ): Unit = {
    assertEquals(diagnostics(actual.result), diagnostics(expected.result))
    assertEquals(
      encodedPackages(actual.result),
      encodedPackages(expected.result)
    )
  }

  private def compileKey(
      pack: Package.Parsed,
      deps: SortedMap[PackageName, Package.Interface],
      compileOptions: CompileOptions
  ): FsKey = compileKeyWithFingerprint(pack, deps, compileOptions, None)

  private def compileKeyWithFingerprint(
      pack: Package.Parsed,
      deps: SortedMap[PackageName, Package.Interface],
      compileOptions: CompileOptions,
      bindingFingerprint: Option[HashValue[Algo.Blake3]]
  ): FsKey =
    runF(
      cache.generateKey(
        (
          pack.name,
          CompileCache.sourceExprHash(pack),
          deps,
          compileOptions,
          "phase-id",
          bindingFingerprint
        )
      ),
      state = MemoryMain.State.empty
    )._2

  private def version(text: String): Version =
    Version.parser.parseAll(text).toOption.get

  private def checkedBinding(
      referrer: PackageBindings.Scope,
      requiredPackage: PackageName,
      owner: PackageBindings.Scope,
      path: String,
      label: Option[String],
      witnessPath: List[PackageBindings.Scope]
  ): PackageBindings.CheckedBinding[String] = {
    val key = PackageBindings.BindingKey(referrer, requiredPackage)
    PackageBindings.CheckedBinding(
      key,
      PackageBindings.PackageOwner(owner, requiredPackage),
      Some(PackageBindings.InterfaceSource(path, label)),
      witnessPath.toVector
    )
  }

  private def keyPathFor(
      key: FsKey,
      directory: Chain[String] = cacheDir
  ): Chain[String] = {
    val keyHex = CompileCache.keyHashHex(key)
    directory ++ Chain("keys", "blake3", keyHex.take(2), keyHex.drop(2))
  }

  private def casPathFor(
      pack: Package.Compiled,
      directory: Chain[String] = cacheDir
  ): Chain[String] = {
    val outputHex = CompileCache.outputHashHex(pack).getOrElse {
      fail("expected compiled package output hash")
    }
    directory ++ Chain(
      "cas",
      "blake3",
      outputHex.take(2),
      s"${outputHex.drop(2)}.bosatsu_package"
    )
  }

  private def mainExpr(pack: Package.Compiled): TypedExpr[Region] =
    pack.lets
      .collectFirst { case (Identifier.Name("main"), _, expr) =>
        expr
      }
      .getOrElse(fail(s"missing main in ${pack.name}"))

  @annotation.tailrec
  private def stripWrappers(
      expr: TypedExpr[Region]
  ): TypedExpr[Region] =
    expr match {
      case TypedExpr.Generic(_, in)       => stripWrappers(in)
      case TypedExpr.Annotation(in, _, _) => stripWrappers(in)
      case _                              => expr
    }

  test("sourceExprHash ignores statement regions") {
    val sourceA =
      """package Cache/Foo
        |
        |main = 1
        |""".stripMargin
    val sourceB =
      """
        |
        |package Cache/Foo
        |
        |
        |main = 1
        |""".stripMargin

    val packA = parsePackage(sourceA)
    val packB = parsePackage(sourceB)

    assertEquals(
      CompileCache.sourceExprHash(packA),
      CompileCache.sourceExprHash(packB)
    )
  }

  test("sourceExprHash ignores comments and padding statements") {
    val sourceA =
      """package Cache/Foo
        |main = 1
        |""".stripMargin
    val sourceB =
      """package Cache/Foo
        |
        |# this should not affect the hash
        |
        |main = 1
        |""".stripMargin

    val packA = parsePackage(sourceA)
    val packB = parsePackage(sourceB)

    assertEquals(
      CompileCache.sourceExprHash(packA),
      CompileCache.sourceExprHash(packB)
    )
  }

  test("selected binding fingerprint is canonical and excludes provenance") {
    val app = PackageBindings.Scope.Member(PackageName.parse("Cache/App").get)
    val otherApp =
      PackageBindings.Scope.Member(PackageName.parse("Cache/OtherApp").get)
    val api = PackageBindings.Scope.Library(Name("api") -> version("1.0.0"))
    val bridge =
      PackageBindings.Scope.Library(Name("bridge") -> version("1.0.0"))
    val types = PackageBindings.Scope.Library(Name("types") -> version("2.0.0"))
    val otherTypes =
      PackageBindings.Scope.Library(Name("types") -> version("3.0.0"))
    val apiPackage = PackageName.parse("Cache/Api").get
    val typesPackage = PackageName.parse("Cache/Types").get
    val unrelatedPackage = PackageName.parse("Cache/Private").get

    val appBinding = checkedBinding(
      app,
      apiPackage,
      api,
      "api-v1.sig",
      Some("api"),
      List(app, api)
    )
    val exposureBinding = checkedBinding(
      api,
      typesPackage,
      types,
      "types-v2.sig",
      Some("types"),
      List(api, types)
    )
    val sameAppBinding = checkedBinding(
      app,
      apiPackage,
      api,
      "elsewhere/api.sig",
      None,
      List(app, bridge, api)
    )
    val sameExposureBinding = checkedBinding(
      api,
      typesPackage,
      types,
      "elsewhere/types.sig",
      Some("renamed"),
      List(api, bridge, types)
    )
    val unselectedOne = checkedBinding(
      api,
      unrelatedPackage,
      types,
      "private-v2.sig",
      None,
      List(api, types)
    )
    val unselectedTwo = checkedBinding(
      api,
      unrelatedPackage,
      otherTypes,
      "private-v3.sig",
      None,
      List(api, otherTypes)
    )

    val original = PackageBindings.selectedBindingFingerprint(
      List(appBinding, exposureBinding)
    )
    val reorderedAndRelabeled = PackageBindings.selectedBindingFingerprint(
      List(sameExposureBinding, sameAppBinding)
    )
    assertEquals(original, reorderedAndRelabeled)
    assertEquals(
      PackageBindings.selectedBindingFingerprint(
        List(appBinding, exposureBinding, unselectedOne).take(2)
      ),
      PackageBindings.selectedBindingFingerprint(
        List(appBinding, exposureBinding, unselectedTwo).take(2)
      )
    )
    assertNotEquals(
      original,
      PackageBindings.selectedBindingFingerprint(
        List(
          appBinding,
          checkedBinding(
            api,
            typesPackage,
            otherTypes,
            "types-v3.sig",
            None,
            List(api, otherTypes)
          )
        )
      )
    )
    assertNotEquals(
      original,
      PackageBindings.selectedBindingFingerprint(
        List(
          checkedBinding(
            otherApp,
            apiPackage,
            api,
            "api-v1.sig",
            Some("api"),
            List(otherApp, api)
          ),
          exposureBinding
        )
      )
    )
  }

  test("dependency interface changes invalidate the compile key") {
    val consumerSource =
      """package Cache/App
        |from Cache/Dep import dep
        |main = dep
        |""".stripMargin
    val depSourceV1 =
      """package Cache/Dep
        |export dep
        |dep = 1
        |""".stripMargin
    val depSourceV2 =
      """package Cache/Dep
        |export dep, other
        |dep = 1
        |other = True
        |""".stripMargin

    val consumer = parsePackage(consumerSource)
    val depIfaceV1 =
      Package.interfaceOf(
        compilePackage(
          depSourceV1,
          depIfaces = Nil,
          compileOptions = CompileOptions.Default
        )
      )
    val depIfaceV2 =
      Package.interfaceOf(
        compilePackage(
          depSourceV2,
          depIfaces = Nil,
          compileOptions = CompileOptions.Default
        )
      )

    val keyV1 =
      compileKey(
        consumer,
        SortedMap(depIfaceV1.name -> depIfaceV1),
        compileOptions = CompileOptions.Default
      )
    val keyV2 =
      compileKey(
        consumer,
        SortedMap(depIfaceV2.name -> depIfaceV2),
        compileOptions = CompileOptions.Default
      )

    assertNotEquals(
      CompileCache.keyHashHex(keyV1),
      CompileCache.keyHashHex(keyV2)
    )
  }

  test("compile mode and optimize flag invalidate the compile key") {
    val source =
      """package Cache/Foo
        |main = 1
        |""".stripMargin
    val parsed = parsePackage(source)

    val emitKey =
      compileKey(
        parsed,
        deps = SortedMap.empty,
        compileOptions = CompileOptions.Default
      )
    val typecheckKey =
      compileKey(
        parsed,
        deps = SortedMap.empty,
        compileOptions = CompileOptions.TypeCheckOnly
      )
    val noOptimizeKey =
      compileKey(
        parsed,
        deps = SortedMap.empty,
        compileOptions = CompileOptions.NoOptimize
      )

    assertNotEquals(
      CompileCache.keyHashHex(emitKey),
      CompileCache.keyHashHex(typecheckKey)
    )
    assertNotEquals(
      CompileCache.keyHashHex(emitKey),
      CompileCache.keyHashHex(noOptimizeKey)
    )
  }

  test("typed pass profiles invalidate the compile key") {
    val source =
      """package Cache/Foo
        |main = 1
        |""".stripMargin
    val parsed = parsePackage(source)

    val noNormalize =
      compileKey(
        parsed,
        deps = SortedMap.empty,
        compileOptions = CompileOptions.fromDisabledTypedPasses(
          Set(CompileOptions.TypedPass.Normalize),
          CompileOptions.Mode.Emit
        )
      )
    val noDiscardUnused =
      compileKey(
        parsed,
        deps = SortedMap.empty,
        compileOptions = CompileOptions.fromDisabledTypedPasses(
          Set(CompileOptions.TypedPass.DiscardUnused),
          CompileOptions.Mode.Emit
        )
      )

    assertNotEquals(
      CompileCache.keyHashHex(noNormalize),
      CompileCache.keyHashHex(noDiscardUnused)
    )
    assertNotEquals(
      CompileCache.keyHashHex(noNormalize),
      CompileCache.keyHashHex(
        compileKey(
          parsed,
          deps = SortedMap.empty,
          compileOptions = CompileOptions.Default
        )
      )
    )
  }

  test("generateKey hashes dependency interfaces directly") {
    val consumerSource =
      """package Cache/App
        |from Cache/Dep import dep
        |main = dep
        |""".stripMargin
    val depSource =
      """package Cache/Dep
        |export dep
        |dep = 1
        |""".stripMargin

    val consumer = parsePackage(consumerSource)
    val depIface =
      Package.interfaceOf(
        compilePackage(
          depSource,
          depIfaces = Nil,
          compileOptions = CompileOptions.Default
        )
      )
    val isolatedCache = CompileCache.filesystem(cacheDir, platform)
    val directKey =
      runF(
        isolatedCache.generateKey(
          (
            consumer.name,
            CompileCache.sourceExprHash(consumer),
            SortedMap(depIface.name -> depIface),
            CompileOptions.Default,
            "phase-id",
            None
          )
        ),
        state = MemoryMain.State.empty
      )._2

    val helperKey =
      compileKey(
        consumer,
        SortedMap(depIface.name -> depIface),
        compileOptions = CompileOptions.Default
      )

    assertEquals(
      CompileCache.keyHashHex(directKey),
      CompileCache.keyHashHex(helperKey)
    )
    assertEquals(
      directKey.depInterfaces,
      SortedMap(depIface.name -> depIface)
    )
    assertEquals(
      directKey.depInterfaceHashes,
      SortedMap(
        depIface.name -> CompileCache.interfaceHash(depIface).getOrElse {
          fail("failed to compute dependency interface hash")
        }
      )
    )
  }

  test("corrupt links and missing cas entries are treated as cache misses") {
    val source =
      """package Cache/Foo
        |main = 1
        |""".stripMargin
    val parsed = parsePackage(source)
    val compiled =
      compilePackage(
        source,
        depIfaces = Nil,
        compileOptions = CompileOptions.Default
      )
    val key =
      compileKey(
        parsed,
        deps = SortedMap.empty,
        compileOptions = CompileOptions.Default
      )

    val (stateWithCache, _) =
      runF(cache.put(key, compiled), state = MemoryMain.State.empty)
    val (_, initialHit) = runF(cache.get(key), state = stateWithCache)
    assert(initialHit.nonEmpty)

    val keyPath = keyPathFor(key)
    val corruptState = stateWithCache
      .withFile(keyPath, MemoryMain.FileContent.Str("invalid-hash-ident"))
      .getOrElse(fail(s"failed to write corrupt link at $keyPath"))

    val (_, missFromCorruptLink) = runF(cache.get(key), state = corruptState)
    assertEquals(missFromCorruptLink, None)

    val casPath = casPathFor(compiled)
    val missingCasState = stateWithCache.remove(casPath)

    val (_, missFromMissingCas) = runF(cache.get(key), state = missingCasState)
    assertEquals(missFromMissingCas, None)
  }

  test("cached packages with imports decode on warm hits") {
    val depSource =
      """package Cache/Dep
        |export dep
        |dep = 1
        |""".stripMargin
    val appSource =
      """package Cache/App
        |from Cache/Dep import dep
        |main = dep.add(1)
        |""".stripMargin

    val depCompiled =
      compilePackage(
        depSource,
        depIfaces = Nil,
        compileOptions = CompileOptions.Default
      )
    val depIface = Package.interfaceOf(depCompiled)
    val appParsed = parsePackage(appSource)
    val appCompiled =
      compilePackage(
        appSource,
        depIfaces = depIface :: Nil,
        compileOptions = CompileOptions.Default
      )
    val key =
      compileKey(
        appParsed,
        SortedMap.from(appCompiled.imports.map(i => i.pack.name -> i.pack)),
        compileOptions = CompileOptions.Default
      )

    val (stateWithCache, _) =
      runF(cache.put(key, appCompiled), state = MemoryMain.State.empty)
    val (_, warmHit) = runF(cache.get(key), state = stateWithCache)

    assert(warmHit.nonEmpty, "expected warm cache hit for package with imports")
    assertEquals(warmHit, Some(appCompiled))
    assertEquals(
      warmHit.map(pack => HasRegion.region(mainExpr(pack))),
      Some(HasRegion.region(mainExpr(appCompiled)))
    )
  }

  test(
    "selected provider fingerprints distinguish equal signatures in the filesystem cache"
  ) {
    val depSource =
      """package Cache/Dep
        |export dep
        |dep = 1
        |""".stripMargin
    val appSource =
      """package Cache/App
        |from Cache/Dep import dep
        |main = dep.add(1)
        |""".stripMargin

    val depIface = Package.interfaceOf(
      compilePackage(
        depSource,
        depIfaces = Nil,
        compileOptions = CompileOptions.Default
      )
    )
    val appParsed = parsePackage(appSource)
    val appCompiled = compilePackage(
      appSource,
      depIfaces = depIface :: Nil,
      compileOptions = CompileOptions.Default
    )
    val member = PackageBindings.Scope.Member(appParsed.name)
    val providerOne =
      PackageBindings.Scope.Library(Name("provider") -> version("1.0.0"))
    val providerTwo =
      PackageBindings.Scope.Library(Name("provider") -> version("2.0.0"))
    val bindingOne = checkedBinding(
      member,
      depIface.name,
      providerOne,
      "provider-one.sig",
      Some("provider one"),
      List(member, providerOne)
    )
    val bindingTwo = checkedBinding(
      member,
      depIface.name,
      providerTwo,
      "provider-two.sig",
      Some("provider two"),
      List(member, providerTwo)
    )
    val fingerprintOne =
      PackageBindings.selectedBindingFingerprint(List(bindingOne))
    val fingerprintTwo =
      PackageBindings.selectedBindingFingerprint(List(bindingTwo))
    val depInterfaces = SortedMap(depIface.name -> depIface)
    val keyOne = compileKeyWithFingerprint(
      appParsed,
      depInterfaces,
      CompileOptions.Default,
      Some(fingerprintOne)
    )
    val sameContextKey = compileKeyWithFingerprint(
      appParsed,
      depInterfaces,
      CompileOptions.Default,
      Some(fingerprintOne)
    )
    val keyTwo = compileKeyWithFingerprint(
      appParsed,
      depInterfaces,
      CompileOptions.Default,
      Some(fingerprintTwo)
    )

    assertEquals(keyOne.depInterfaceHashes, keyTwo.depInterfaceHashes)
    assertEquals(
      CompileCache.keyHashHex(keyOne),
      CompileCache.keyHashHex(sameContextKey)
    )
    assertNotEquals(
      CompileCache.keyHashHex(keyOne),
      CompileCache.keyHashHex(keyTwo)
    )

    val (stateWithCache, _) =
      runF(cache.put(keyOne, appCompiled), MemoryMain.State.empty)
    val (_, sameContextHit) = runF(cache.get(sameContextKey), stateWithCache)
    val (_, changedProviderMiss) = runF(cache.get(keyTwo), stateWithCache)
    assertEquals(sameContextHit, Some(appCompiled))
    assertEquals(changedProviderMiss, None)
  }

  test("warm hits preserve branch pattern regions") {
    val source =
      """package Cache/Match
        |export select
        |def select(opt: Option[Int]) -> Int:
        |  match opt:
        |    case Some(v): v
        |    case None: 0
        |""".stripMargin

    val parsed = parsePackage(source)
    val compiled =
      compilePackage(
        source,
        depIfaces = Nil,
        compileOptions = CompileOptions.Default
      )
    val key =
      compileKey(
        parsed,
        deps = SortedMap.empty,
        compileOptions = CompileOptions.Default
      )
    val (stateWithCache, _) =
      runF(cache.put(key, compiled), state = MemoryMain.State.empty)
    val (_, warmHit) = runF(cache.get(key), state = stateWithCache)
    val warmPack = warmHit.getOrElse(fail("expected warm cache hit"))

    def patternRegions(
        pack: Package.Compiled
    ): NonEmptyList[Region] =
      pack.lets
        .collectFirst { case (Identifier.Name("select"), _, expr) =>
          expr
        }
        .map(stripWrappers)
        .getOrElse(fail(s"missing select in ${pack.name}")) match {
        case TypedExpr.AnnotatedLambda(_, body, _) =>
          stripWrappers(body) match {
            case TypedExpr.Match(_, branches, _) =>
              branches.map(_.patternRegion)
            case other =>
              fail(s"expected select body to be a match expression, got $other")
          }
        case other =>
          fail(s"expected select to be a lambda, got $other")
      }

    val originalRegions = patternRegions(compiled)
    assert(originalRegions.exists(r => !r.eqv(Region.empty)))
    assertEquals(patternRegions(warmPack), originalRegions)
  }

  test(
    "source compilation finishes cold packages and skips all finishing on warm runs"
  ) {
    val profiles = List(
      CompileOptions.Default,
      CompileOptions.TypeCheckOnly,
      CompileOptions.NoOptimize
    )
    val expectedPackages =
      List(PackageName.PredefName, sourceFixtureParsed.name).sorted

    profiles.foreach { compileOptions =>
      val cold = compileSourceFixture(compileOptions, MemoryMain.State.empty)
      assertEquals(cold.finishes.map(_.packageName).sorted, expectedPackages)
      assertEquals(cold.finishes.length, expectedPackages.length)
      assert(
        cold.finishes.forall { call =>
          call.compileOptions.mode == compileOptions.mode &&
          call.compileOptions.enabledTypedPasses == compileOptions.enabledTypedPasses
        },
        s"unexpected finish options for $compileOptions: ${cold.finishes}"
      )
      assertEquals(cold.keys.keySet, expectedPackages.toSet)
      assertEquals(diagnostics(cold.result), Nil)

      val warm = compileSourceFixture(compileOptions, cold.state)
      assertEquals(warm.finishes, Nil)
      assertEquivalentSourceResults(cold, warm)
    }
  }

  test(
    "source compilation recovers from corrupt links and missing cas entries"
  ) {
    val compileOptions = CompileOptions.Default
    val cold = compileSourceFixture(compileOptions, MemoryMain.State.empty)
    val coldPackages = compiledPackages(cold.result)
    val predef = coldPackages.toMap.getOrElse(
      PackageName.PredefName,
      fail("cold source compilation omitted Predef")
    )
    val fixtureKey = cold.keys.getOrElse(
      sourceFixtureParsed.name,
      fail("cold source compilation omitted the fixture cache key")
    )
    val corruptLinkState = cold.state
      .withFile(
        keyPathFor(fixtureKey, sourceCacheDir),
        MemoryMain.FileContent.Str("invalid-hash-ident")
      )
      .getOrElse(fail("failed to corrupt the fixture cache link"))
    val recoveredLink = compileSourceFixture(compileOptions, corruptLinkState)
    assertEquals(
      recoveredLink.finishes,
      List(FinishCall(sourceFixtureParsed.name, compileOptions))
    )
    assertEquivalentSourceResults(cold, recoveredLink)

    val warmAfterLinkRecovery =
      compileSourceFixture(compileOptions, recoveredLink.state)
    assertEquals(warmAfterLinkRecovery.finishes, Nil)
    assertEquivalentSourceResults(cold, warmAfterLinkRecovery)

    val missingPredefCasState =
      cold.state.remove(casPathFor(predef, sourceCacheDir))
    val recoveredCas =
      compileSourceFixture(compileOptions, missingPredefCasState)
    assertEquals(
      recoveredCas.finishes,
      List(FinishCall(PackageName.PredefName, compileOptions))
    )
    assertEquivalentSourceResults(cold, recoveredCas)

    val warmAfterCasRecovery =
      compileSourceFixture(compileOptions, recoveredCas.state)
    assertEquals(warmAfterCasRecovery.finishes, Nil)
    assertEquivalentSourceResults(cold, warmAfterCasRecovery)
  }

  test("old schema entries are ignored after the cache schema bump") {
    val source =
      """package Cache/Foo
        |main = 1
        |""".stripMargin
    val parsed = parsePackage(source)
    val compiled =
      compilePackage(
        source,
        depIfaces = Nil,
        compileOptions = CompileOptions.Default
      )
    val currentKey =
      compileKey(
        parsed,
        deps = SortedMap.empty,
        compileOptions = CompileOptions.Default
      )
    val oldKey = currentKey.copy(schemaVersion = 1)
    val outputHex = CompileCache.outputHashHex(compiled).getOrElse {
      fail("expected compiled package output hash")
    }
    val oldState = MemoryMain.State.empty
      .withFile(
        casPathFor(compiled),
        MemoryMain.FileContent.Packages(List(compiled))
      )
      .getOrElse(fail("failed to seed legacy cas entry"))
      .withFile(
        keyPathFor(oldKey),
        MemoryMain.FileContent.Str(outputHex)
      )
      .getOrElse(fail("failed to seed legacy key entry"))

    val (_, miss) = runF(cache.get(currentKey), state = oldState)
    assertEquals(miss, None)
  }
}
