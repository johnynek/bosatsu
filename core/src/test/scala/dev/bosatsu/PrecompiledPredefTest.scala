package dev.bosatsu

import _root_.bosatsu.{TypedAst => proto}
import cats.Show
import org.scalacheck.{Arbitrary, Gen}
import org.scalacheck.Prop.forAll

class PrecompiledPredefTest extends munit.ScalaCheckSuite {
  private val modes = List(
    CompileOptions.Mode.Emit,
    CompileOptions.Mode.TypeCheckOnly
  )

  private val byteArrays: Gen[List[Byte]] =
    Gen.frequency(
      1 -> Gen.const(List.empty[Byte]),
      1 -> Gen.const(
        List[Byte](Byte.MinValue, (-1).toByte, 0.toByte, 1.toByte, Byte.MaxValue)
      ),
      8 -> Gen.choose(0, 128).flatMap { size =>
        Gen.listOfN(size, Arbitrary.arbitrary[Byte])
      }
    )

  private def chunksFor(mode: CompileOptions.Mode): List[String] =
    mode match {
      case CompileOptions.Mode.Emit          => PrecompiledPredefData.emit
      case CompileOptions.Mode.TypeCheckOnly => PrecompiledPredefData.typeCheckOnly
    }

  private def sourceCompiled(mode: CompileOptions.Mode): Package.Compiled =
    Package.toCompiled(PackageMap.predefInferredForMode(mode))

  private def protoFor(mode: CompileOptions.Mode): proto.Package =
    ProtoConverter.packageToProto(sourceCompiled(mode)).get

  private def protoHex(packageProto: proto.Package): List[String] =
    List(Show[Bytes].show(Bytes.fromMessage(packageProto)))

  private def decodeHex(chunks: List[String]): Bytes =
    PrecompiledPredef.decodeHex(chunks).fold(message => fail(message), identity)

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
      val splitAtEveryCharacter = List("") ::: hex.iterator.map(_.toString).toList ::: List("")
      val unevenChunks = hex.grouped(5).toList
      assert(decodeHex(splitAtEveryCharacter).sameBytes(expected))
      assert(decodeHex(unevenChunks).sameBytes(expected))
    }
  }

  test("bundled snapshots match independently source-compiled packages") {
    modes.foreach { mode =>
      val source = sourceCompiled(mode)
      val expectedProto = ProtoConverter.packageToProto(source).get
      val expectedBytes = Bytes.fromMessage(expectedProto)
      val bundledBytes = decodeHex(chunksFor(mode))
      assert(bundledBytes.sameBytes(expectedBytes), s"snapshot differs for $mode")

      val decoded = PackageMap.predefCompiledForMode(mode)
      val reencoded =
        Bytes.fromMessage(ProtoConverter.packageToProto(decoded).get)
      assert(reencoded.sameBytes(expectedBytes), s"re-encoded snapshot differs for $mode")
      assertEquals(Package.interfaceOf(decoded), Package.interfaceOf(source))
    }
  }

  test("compiled handles preserve mode exports and the emit-compatible handle") {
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

  test("malformed hexadecimal content reports a mode-specific internal error") {
    assert(assertInternalFailure(CompileOptions.Mode.Emit, List("0")).contains("odd"))
    assert(
      assertInternalFailure(CompileOptions.Mode.TypeCheckOnly, List("xz")).contains(
        "hexadecimal"
      )
    )
  }

  test("malformed protobuf content reports a mode-specific internal error") {
    assert(
      assertInternalFailure(CompileOptions.Mode.Emit, List("80")).contains("protobuf")
    )
  }

  test("unexpected package identity reports a mode-specific internal error") {
    val valid = protoFor(CompileOptions.Mode.Emit)
    val packageNameIndex = valid.packageName - 1
    val wrongName = valid.copy(
      strings = valid.strings.updated(packageNameIndex, "Other/Package")
    )
    val message = assertInternalFailure(CompileOptions.Mode.Emit, protoHex(wrongName))
    assert(message.contains("Other/Package"), message)
  }

  test("imported package data reports a mode-specific internal error") {
    val valid = protoFor(CompileOptions.Mode.TypeCheckOnly)
    val withImport = valid.copy(
      imports = valid.imports :+ proto.Imports(packageName = valid.packageName, names = Nil)
    )
    val message = assertInternalFailure(
      CompileOptions.Mode.TypeCheckOnly,
      protoHex(withImport)
    )
    assert(message.contains("imports"), message)
  }
}
