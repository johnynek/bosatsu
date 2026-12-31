package dev.bosatsu

import _root_.bosatsu.{TypedAst => proto}
import cats.{Id, Show}
import cats.data.{Ior, NonEmptyList}
import dev.bosatsu.rankn.Type
import org.scalacheck.{Arbitrary, Gen}
import org.scalacheck.Prop.forAll

class PrecompiledPredefTest extends munit.ScalaCheckSuite with ParTest {
  private val modes = List(
    CompileOptions.Mode.Emit,
    CompileOptions.Mode.TypeCheckOnly
  )

  private val byteArrays: Gen[List[Byte]] =
    Gen.frequency(
      1 -> Gen.const(List.empty[Byte]),
      1 -> Gen.const(
        List[Byte](
          Byte.MinValue,
          (-1).toByte,
          0.toByte,
          1.toByte,
          Byte.MaxValue
        )
      ),
      8 -> Gen.choose(0, 128).flatMap { size =>
        Gen.listOfN(size, Arbitrary.arbitrary[Byte])
      }
    )

  private def chunksFor(mode: CompileOptions.Mode): List[String] =
    mode match {
      case CompileOptions.Mode.Emit          => PrecompiledPredefData.emit
      case CompileOptions.Mode.TypeCheckOnly =>
        PrecompiledPredefData.typeCheckOnly
    }

  private def sourceCompiled(mode: CompileOptions.Mode): Package.Compiled =
    Package.toCompiled(PackageMap.predefInferredForMode(mode))

  private def protoFor(mode: CompileOptions.Mode): proto.Package =
    ProtoConverter.packageToProto(sourceCompiled(mode)).get

  private def protos(
      packages: PackageMap.Compiled
  ): List[proto.Package] =
    packages.toMap.values.toList.map(ProtoConverter.packageToProto(_).get)

  private def protoHex(packageProto: proto.Package): List[String] =
    List(Show[Bytes].show(Bytes.fromMessage(packageProto)))

  private def decodeHex(chunks: List[String]): Bytes =
    PrecompiledPredef.decodeHex(chunks).fold(message => fail(message), identity)

  private def parsePackage(source: String): Package.Parsed =
    Package.parser
      .parseAll(source)
      .fold(
        error => fail(s"parse failure: $error"),
        identity
      )

  private def implicitPredefImportNames(
      mode: CompileOptions.Mode
  ): List[Identifier] = {
    val parsed = parsePackage(
      """package Precompiled/ImportSurface
        |main = 1
        |""".stripMargin
    )
    val source = PackageMap.SourceUnit.fromParsedWithoutLocation[Id, String](
      ("import-surface", parsed)
    )
    val effective = PackageMap.effectivePredefSources(
      NonEmptyList.one(source),
      Nil,
      "predef",
      mode
    )
    assert(effective.usesInternalPredefSource)
    val consumer =
      effective.sourceUnits.find(_.packageName == parsed.name).getOrElse {
        fail("effective sources omitted the import-surface fixture")
      }
    val predefImports =
      consumer.imports.filter(_.pack == PackageName.PredefName)
    assertEquals(predefImports.length, 1)
    predefImports.head.items.toList.map(_.originalName)
  }

  private def splitHex(hex: String, boundaries: List[Int]): List[String] = {
    val points =
      (List(0, hex.length) ++ boundaries.filter(b =>
        b > 0 && b < hex.length
      )).distinct.sorted
    points.zip(points.drop(1)).map { case (from, until) =>
      hex.substring(from, until)
    }
  }

  private val snapshotPartitions: Gen[(CompileOptions.Mode, List[String])] =
    Gen.oneOf(modes).flatMap { mode =>
      val hex = chunksFor(mode).mkString
      Gen.listOfN(24, Gen.choose(0, hex.length)).map { boundaries =>
        (mode, splitHex(hex, boundaries))
      }
    }

  private def assertInternalFailure(
      mode: CompileOptions.Mode,
      chunks: List[String]
  ): String = {
    val error = intercept[IllegalStateException] {
      PrecompiledPredef.decode(mode, chunks)
    }
    val message = error.getMessage
    assert(message.contains("internal error"), message)
    assert(message.contains(mode.toString), message)
    message
  }

  property("hexadecimal decoding round-trips bounded byte arrays") {
    forAll(byteArrays) { values =>
      val expected = Bytes.copyFromArray(values.toArray)
      val decoded = decodeHex(List(Show[Bytes].show(expected)))
      assert(decoded.sameBytes(expected))
    }
  }

  property("hexadecimal decoding is invariant under chunk boundaries") {
    forAll(byteArrays) { values =>
      val expected = Bytes.copyFromArray(values.toArray)
      val hex = Show[Bytes].show(expected)
      val splitAtEveryCharacter =
        List("") ::: hex.iterator.map(_.toString).toList ::: List("")
      val unevenChunks = hex.grouped(5).toList
      assert(decodeHex(splitAtEveryCharacter).sameBytes(expected))
      assert(decodeHex(unevenChunks).sameBytes(expected))
    }
  }

  property(
    "bundled Predef exports survive randomized serialized chunk boundaries"
  ) {
    forAll(snapshotPartitions) { case (mode, chunks) =>
      val expected = sourceCompiled(mode).exports.map(_.name).distinct.sorted
      val actual =
        PrecompiledPredef
          .decode(mode, chunks)
          .exports
          .map(_.name)
          .distinct
          .sorted
      assertEquals(actual, expected)
    }
  }

  test("bundled snapshots match independently source-compiled packages") {
    modes.foreach { mode =>
      val source = sourceCompiled(mode)
      val expectedProto = ProtoConverter.packageToProto(source).get
      val expectedBytes = Bytes.fromMessage(expectedProto)
      val bundledBytes = decodeHex(chunksFor(mode))
      assert(
        bundledBytes.sameBytes(expectedBytes),
        s"snapshot differs for $mode"
      )

      val decoded = PackageMap.predefCompiledForMode(mode)
      val reencoded =
        Bytes.fromMessage(ProtoConverter.packageToProto(decoded).get)
      assert(
        reencoded.sameBytes(expectedBytes),
        s"re-encoded snapshot differs for $mode"
      )
      assertEquals(Package.interfaceOf(decoded), Package.interfaceOf(source))
    }
  }

  test(
    "compiled handles preserve mode exports and the emit-compatible handle"
  ) {
    val emit = PackageMap.predefCompiledForMode(CompileOptions.Mode.Emit)
    val typeCheckOnly =
      PackageMap.predefCompiledForMode(CompileOptions.Mode.TypeCheckOnly)
    val emitExports = emit.exports.map(_.name.sourceCodeRepr)
    val typeCheckExports = typeCheckOnly.exports.map(_.name.sourceCodeRepr)

    assert(!emitExports.contains("todo"), emitExports.toString)
    assert(typeCheckExports.contains("todo"), typeCheckExports.toString)
    assertEquals(
      ProtoConverter.packageToProto(PackageMap.predefCompiled).get,
      ProtoConverter.packageToProto(emit).get
    )
  }

  test("implicit Predef imports match the expanded source export surface") {
    modes.foreach { mode =>
      val expected = sourceCompiled(mode).exports.map(_.name).distinct.sorted
      val actual = implicitPredefImportNames(mode)
      assertEquals(actual, expected)
      assertEquals(actual, actual.distinct.sorted)

      val names = actual.iterator.map(_.sourceCodeRepr).toSet
      assert(
        List("Option", "Some", "None", "Tuple1", "Fn1").forall(names.contains)
      )
      assertEquals(
        names.contains("todo"),
        mode == CompileOptions.Mode.TypeCheckOnly
      )
    }
  }

  test(
    "explicit Predef interfaces supply imports and protobuf decode dependencies"
  ) {
    val customName = Identifier.Name("custom_predef")
    val sourcePredef = Package.interfaceOf(
      PackageMap.predefCompiledForMode(CompileOptions.Mode.Emit)
    )
    val explicitPredef = sourcePredef.copy(
      exports = sourcePredef.exports :+ ExportedName.Binding(
        customName,
        Referant.Value(Type.IntType)
      )
    )
    assert(
      !PackageMap
        .predefCompiledForMode(CompileOptions.Mode.Emit)
        .exports
        .exists(
          _.name == customName
        )
    )

    val consumerSource =
      """package Precompiled/ExplicitConsumer
        |export main
        |main = custom_predef
        |""".stripMargin
    val parsedConsumer = parsePackage(consumerSource)
    val sourceUnit =
      PackageMap.SourceUnit.fromParsedWithoutLocation[Id, String](
        ("explicit-consumer", parsedConsumer)
      )
    val effective = PackageMap.effectivePredefSources(
      NonEmptyList.one(sourceUnit),
      explicitPredef :: Nil,
      "predef",
      CompileOptions.Mode.Emit
    )
    assert(!effective.usesInternalPredefSource)
    assertEquals(
      effective.sourceUnits.count(_.packageName == PackageName.PredefName),
      0
    )
    val consumerSourceUnit = effective.sourceUnits
      .find(
        _.packageName == parsedConsumer.name
      )
      .getOrElse(fail("effective sources omitted the explicit consumer"))
    val injected = consumerSourceUnit.imports
      .find(_.pack == PackageName.PredefName)
      .getOrElse(
        fail("explicit Predef interface did not add an implicit import")
      )
    val injectedNames = injected.items.toList.map(_.originalName)
    assertEquals(
      injectedNames,
      explicitPredef.exports.map(_.name).distinct.sorted
    )
    assert(injectedNames.contains(customName))

    val checked = PackageMap.typeCheckParsed(
      NonEmptyList.one(
        (("explicit-consumer", LocationMap(consumerSource)), parsedConsumer)
      ),
      explicitPredef :: Nil,
      "predef",
      CompileOptions.Default
    )
    val compiledMap = checked match {
      case Ior.Right(compiled) => compiled
      case Ior.Both(errors, _) =>
        fail(s"explicit Predef consumer had diagnostics: $errors")
      case Ior.Left(errors) => fail(s"explicit Predef consumer failed: $errors")
    }
    assert(!compiledMap.toMap.contains(PackageName.PredefName))
    val consumer = compiledMap.toMap.getOrElse(
      parsedConsumer.name,
      fail("explicit Predef consumer was not compiled")
    )
    val consumerProto = ProtoConverter
      .packageToProto(consumer)
      .fold(
        err => fail(s"failed to serialize explicit Predef consumer: $err"),
        identity
      )

    val bundledFallback = ProtoConverter
      .packagesFromProto(
        Nil,
        consumerProto :: Nil
      )
      .fold(
        err => fail(s"failed to decode through bundled Predef fallback: $err"),
        identity
      )
    val fallbackConsumer =
      bundledFallback._2.find(_.name == parsedConsumer.name).getOrElse {
        fail("bundled fallback decode omitted the explicit Predef consumer")
      }
    val fallbackPredefImport = fallbackConsumer.imports
      .find(_.pack.name == PackageName.PredefName)
      .getOrElse(fail("bundled fallback decode omitted its Predef import"))
    assert(!fallbackPredefImport.pack.exports.exists(_.name == customName))

    val decoded = ProtoConverter
      .packagesFromProto(
        Nil,
        consumerProto :: Nil,
        explicitPredef :: Nil
      )
      .fold(
        err => fail(s"failed to decode with explicit Predef: $err"),
        identity
      )
    val decodedConsumer =
      decoded._2.find(_.name == parsedConsumer.name).getOrElse {
        fail("decoded packages omitted the explicit Predef consumer")
      }
    val decodedPredefImport = decodedConsumer.imports
      .find(_.pack.name == PackageName.PredefName)
      .getOrElse(fail("decoded consumer omitted its explicit Predef import"))
    assert(
      decodedPredefImport.items.toList.exists(_.originalName == customName)
    )
    assert(decodedPredefImport.pack.exports.exists(_.name == customName))
  }

  test(
    "the shared built-in Predef compiles to the same package as its source"
  ) {
    val name = PackageName.parts("Precompiled", "SharedPredef")
    val source =
      s"""package ${name.asString}
         |export main
         |main = [1, 2].foldl_List(0, (x, y) -> x.add(y))
         |""".stripMargin
    val consumer =
      (("consumer", LocationMap(source)), parsePackage(source))
    val options = List(
      CompileOptions.Default,
      CompileOptions.NoOptimize,
      CompileOptions.TypeCheckOnly
    )

    options.foreach { opts =>
      val shared = PackageMap.typeCheckParsed(
        NonEmptyList.one(consumer),
        Nil,
        "predef",
        opts
      )
      // Here Predef is an ordinary source package, inferred for this compile.
      val fromSource = PackageMap.resolveThenInfer(
        PackageMap
          .withPredefA("predef", List(("consumer", consumer._2)), opts.mode),
        Nil,
        opts
      )
      (shared, fromSource) match {
        case (Ior.Right(left), Ior.Right(right)) =>
          assertEquals(
            left.toMap.keysIterator.toList,
            List(PackageName.PredefName, name)
          )
          assertEquals(protos(left), protos(right), opts.toString)
        case other => fail(s"$opts: $other")
      }
    }
  }

  test("a source package named Bosatsu/Predef is compiled, not replaced") {
    val source =
      """package Bosatsu/Predef
        |export Only(), only_here
        |struct Only
        |only_here = Only
        |""".stripMargin
    PackageMap.resolveThenInfer(
      List(("custom", parsePackage(source))),
      Nil,
      CompileOptions.Default
    ) match {
      case Ior.Right(compiled) =>
        assertEquals(
          compiled.toMap(PackageName.PredefName).lets.map(_._1),
          List(Identifier.Name("only_here"))
        )
      case other => fail(other.toString)
    }
  }

  test("malformed hexadecimal content reports a mode-specific internal error") {
    assert(
      assertInternalFailure(CompileOptions.Mode.Emit, List("0")).contains("odd")
    )
    assert(
      assertInternalFailure(CompileOptions.Mode.TypeCheckOnly, List("xz"))
        .contains(
          "hexadecimal"
        )
    )
  }

  test("malformed protobuf content reports a mode-specific internal error") {
    assert(
      assertInternalFailure(CompileOptions.Mode.Emit, List("80"))
        .contains("protobuf")
    )
  }

  test("unexpected package identity reports a mode-specific internal error") {
    val valid = protoFor(CompileOptions.Mode.Emit)
    val packageNameIndex = valid.packageName - 1
    val wrongName = valid.copy(
      strings = valid.strings.updated(packageNameIndex, "Other/Package")
    )
    val message =
      assertInternalFailure(CompileOptions.Mode.Emit, protoHex(wrongName))
    assert(message.contains("Other/Package"), message)
  }

  test("imported package data reports a mode-specific internal error") {
    val valid = protoFor(CompileOptions.Mode.TypeCheckOnly)
    val withImport = valid.copy(
      imports = valid.imports :+ proto.Imports(
        packageName = valid.packageName,
        names = Nil
      )
    )
    val message = assertInternalFailure(
      CompileOptions.Mode.TypeCheckOnly,
      protoHex(withImport)
    )
    assert(message.contains("imports"), message)
  }
}
