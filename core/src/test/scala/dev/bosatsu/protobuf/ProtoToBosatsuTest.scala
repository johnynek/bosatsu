package dev.bosatsu.protobuf

import cats.data.NonEmptyChain
import cats.syntax.all._
import com.google.protobuf.descriptor.{
  DescriptorProto,
  EnumDescriptorProto,
  EnumValueDescriptorProto,
  FieldDescriptorProto,
  FileDescriptorProto,
  OneofDescriptorProto
}
import dev.bosatsu.{PackageName, Par, Predef, TestUtils}
import dev.bosatsu.protobuf.ProtoDescriptorModel.{
  Cardinality,
  EnumModel,
  EnumValueModel,
  FieldModel,
  FieldType,
  MessageModel,
  OneofFieldModel,
  OneofModel,
  ProtoFileModel,
  ScalarType,
  Syntax
}
import scala.concurrent.duration.DurationInt

private[protobuf] object ProtoTestSources {
  val wire: List[String] = List(
    Predef.loadFileInCompile("test_workspace/Char.bosatsu"),
    Predef.loadFileInCompile("test_workspace/Bosatsu/Array.bosatsu"),
    Predef.loadFileInCompile("test_workspace/List.bosatsu"),
    Predef.loadFileInCompile("test_workspace/Option.bosatsu"),
    Predef.loadFileInCompile("test_workspace/Properties.bosatsu"),
    Predef.loadFileInCompile("test_workspace/Float64.bosatsu"),
    Predef.loadFileInCompile("test_workspace/Int64.bosatsu"),
    Predef.loadFileInCompile("test_workspace/Rand.bosatsu"),
    Predef.loadFileInCompile("test_workspace/Nat.bosatsu"),
    Predef.loadFileInCompile("test_workspace/BinNat.bosatsu"),
    Predef.loadFileInCompile("test_workspace/Bosatsu/Bytes.bosatsu"),
    Predef.loadFileInCompile("test_workspace/Bosatsu/Proto/Wire.bosatsu")
  )
}

class ProtoToBosatsuTest extends munit.FunSuite {
  override val munitTimeout = 2.minutes

  private def assertGeneratedCodeCompiles(
      generated: Vector[ProtoToBosatsu.GeneratedFile]
  ): Unit =
    Par.noParallelism {
      TestUtils.testInferred(
        ProtoTestSources.wire ++ generated.map(_.content),
        generated.head.packageName.asString,
        (_, _) => ()
      )
    }

  test("logical proto paths have the same package names as the Gazelle index") {
    val examples = List(
      "book.proto" -> "Proto/Book",
      "demo/v1/user_profile.proto" -> "Proto/Demo/V1/UserProfile",
      "3d/httpServer/API-v1.proto" -> "Proto/T3d/HttpServer/ApiV1",
      "___/n2Data.proto" -> "Proto/Value/N2Data"
    )
    examples.foreach { case (file, pkg) =>
      assertEquals(ProtoNaming.filePackage(file).asString, pkg)
    }
  }

  test(
    "separate proto_library actions keep type names stable and alias conflicting imports"
  ) {
    val message = DescriptorProto.defaultInstance.withName("Item")
    val left = FileDescriptorProto.defaultInstance
      .withSyntax("proto3")
      .withName("left.proto")
      .withPackage("left")
      .withMessageType(
        Vector(
          message.withField(
            Vector(
              FieldDescriptorProto.defaultInstance
                .withName("name")
                .withNumber(1)
                .withType(FieldDescriptorProto.Type.TYPE_STRING)
            )
          )
        )
      )
    val right = left.withName("right.proto").withPackage("right")
    val wrapper = left
      .withName("wrapper.proto")
      .withPackage("wrapper")
      .withDependency(Vector(left.getName, right.getName))
      .withMessageType(
        Vector(message.withField(Vector("left", "right").zipWithIndex.map {
          case (name, idx) =>
            FieldDescriptorProto.defaultInstance
              .withName(name)
              .withNumber(idx + 1)
              .withType(FieldDescriptorProto.Type.TYPE_MESSAGE)
              .withTypeName(s".$name.Item")
        }))
      )
    val dependencies = Vector(left, right)
    val generated = CodeGenerator
      .generateFiles(Vector(wrapper), dependencies)
      .fold(err => fail(err.mkString_("\n")), identity)
    assertEquals(generated.size, 1)
    val source = generated.head.content
    assert(source.contains("Item as Item2"), source)
    assert(source.contains("encode_Item as encode_Item3"), source)
    val together = CodeGenerator
      .generateFiles(wrapper +: dependencies.reverse, Vector.empty)
      .fold(err => fail(err.mkString_("\n")), identity)
    assertEquals(together.last, generated.head)
    assertGeneratedCodeCompiles(together)
    val collision = CodeGenerator.generateFiles(
      Vector(left),
      Vector(right.withName("LEFT.proto"))
    )
    assertEquals(
      collision.left.toOption,
      Some(
        NonEmptyChain.one(
          "multiple proto files map to Proto/Left: LEFT.proto, left.proto"
        )
      )
    )
  }

  test(
    "schema types, variants and synthetic cases share one PascalCase namespace"
  ) {
    val mode = EnumDescriptorProto.defaultInstance
      .withName("Mode")
      .withValue(
        Vector("UNKNOWN", "MODE_ACTIVE", "MODEL").zipWithIndex.map {
          case (name, idx) =>
            EnumValueDescriptorProto.defaultInstance
              .withName(name)
              .withNumber(idx)
        }
      )
    val payload = DescriptorProto.defaultInstance
      .withName("Payload")
      .withNestedType(
        Vector(DescriptorProto.defaultInstance.withName("BodyText"))
      )
      .withOneofDecl(
        Vector(OneofDescriptorProto.defaultInstance.withName("body"))
      )
      .withField(Vector("text", "not_set").zipWithIndex.map {
        case (name, idx) =>
          FieldDescriptorProto.defaultInstance
            .withName(name)
            .withNumber(idx + 1)
            .withType(FieldDescriptorProto.Type.TYPE_STRING)
            .withOneofIndex(0)
      })
    val file = FileDescriptorProto.defaultInstance
      .withSyntax("proto3")
      .withName("payload.proto")
      .withEnumType(Vector(mode))
      .withMessageType(
        Vector(
          payload,
          DescriptorProto.defaultInstance.withName("PayloadBodyText2")
        )
      )
    val generated = CodeGenerator
      .generateFiles(Vector(file), Vector.empty)
      .fold(err => fail(err.mkString_("\n")), identity)
    val source = generated.head.content
    assert(source.contains("ModeUnknown(value: Int64)"), source)
    assert(source.contains("case ModeUnknown2:"), source)
    assert(source.contains("case ModeActive:"), source)
    assert(source.contains("case ModeModel:"), source)
    assert(source.contains("enum PayloadBody:"), source)
    assert(source.contains("PayloadBodyText3("), source)
    assert(source.contains("PayloadBodyNotSet2("), source)
    assertGeneratedCodeCompiles(generated)
  }

  test("wire rejects malformed numbers and preserves all 64 bits") {
    TestUtils.runBosatsuTest(
      ProtoTestSources.wire :+
        Predef.loadFileInCompile(
          "test_workspace/Bosatsu/Proto/WireTest.bosatsu"
        ),
      "Bosatsu/Proto/WireTest",
      64
    )
  }

  test("schema types cannot shadow the generated numeric types") {
    assertEquals(ProtoNaming.flattenedTypeName(List("Int64")), "ProtoInt64")
    assertEquals(ProtoNaming.flattenedTypeName(List("Float64")), "ProtoFloat64")
    assertEquals(
      ProtoNaming.flattenedTypeName(List("Entry", "Int64")),
      "EntryInt64"
    )
  }

  test("render emits enums, oneofs, maps, and codecs") {
    val pkg = PackageName.parts("Proto", "Config", "V1")

    val modeEnum =
      EnumModel(
        protoName = "Mode",
        bosatsuName = "Mode",
        packageName = pkg,
        unknownCaseName = "ModeUnknown",
        values = Vector(
          EnumValueModel("MODE_UNSPECIFIED", "ModeUnspecified", 0),
          EnumValueModel("MODE_ACTIVE", "ModeActive", 1)
        )
      )

    val endpointMessage =
      MessageModel(
        protoName = "Endpoint",
        bosatsuName = "Endpoint",
        packageName = pkg,
        fields = Vector(
          FieldModel(
            protoName = "host",
            bosatsuName = "host",
            number = 1,
            cardinality = Cardinality.Singular,
            fieldType = FieldType.Scalar(ScalarType.StringType),
            packed = false
          ),
          FieldModel(
            protoName = "port",
            bosatsuName = "port",
            number = 2,
            cardinality = Cardinality.Singular,
            fieldType = FieldType.Scalar(ScalarType.UInt32Type),
            packed = false
          ),
          FieldModel(
            protoName = "encode_int64",
            bosatsuName = "encode_int64",
            number = 4,
            cardinality = Cardinality.Optional,
            fieldType = FieldType.Scalar(ScalarType.Int32Type),
            packed = false
          ),
          FieldModel(
            protoName = "if_Some",
            bosatsuName = "if_Some",
            number = 3,
            cardinality = Cardinality.Singular,
            fieldType = FieldType.Scalar(ScalarType.StringType),
            packed = false
          )
        ),
        oneofs = Vector.empty
      )

    val appTransportOneof =
      OneofModel(
        protoName = "transport",
        bosatsuFieldName = "transport",
        bosatsuTypeName = "AppConfigTransport",
        notSetCaseName = "AppConfigTransportNotSet",
        fields = Vector(
          OneofFieldModel(
            protoName = "unix_socket",
            bosatsuCaseName = "AppConfigTransportUnixSocket",
            number = 6,
            fieldType = FieldType.Scalar(ScalarType.StringType)
          ),
          OneofFieldModel(
            protoName = "endpoint",
            bosatsuCaseName = "AppConfigTransportEndpoint",
            number = 7,
            fieldType = FieldType.MessageRef(pkg, "Endpoint")
          )
        )
      )

    val appConfigMessage =
      MessageModel(
        protoName = "AppConfig",
        bosatsuName = "AppConfig",
        packageName = pkg,
        fields = Vector(
          FieldModel(
            protoName = "name",
            bosatsuName = "name",
            number = 1,
            cardinality = Cardinality.Singular,
            fieldType = FieldType.Scalar(ScalarType.StringType),
            packed = false
          ),
          FieldModel(
            protoName = "weights",
            bosatsuName = "weights",
            number = 2,
            cardinality = Cardinality.Repeated,
            fieldType = FieldType.Scalar(ScalarType.SInt32Type),
            packed = true
          ),
          FieldModel(
            protoName = "labels",
            bosatsuName = "labels",
            number = 3,
            cardinality = Cardinality.Repeated,
            fieldType = FieldType.MapEntry(
              ScalarType.StringType,
              FieldType.Scalar(ScalarType.StringType)
            ),
            packed = false
          ),
          FieldModel(
            protoName = "mode",
            bosatsuName = "mode",
            number = 4,
            cardinality = Cardinality.Singular,
            fieldType = FieldType.EnumRef(pkg, "Mode"),
            packed = false
          ),
          FieldModel(
            protoName = "ratio",
            bosatsuName = "ratio",
            number = 5,
            cardinality = Cardinality.Singular,
            fieldType = FieldType.Scalar(ScalarType.FloatType),
            packed = false
          )
        ),
        oneofs = Vector(appTransportOneof)
      )

    val model =
      ProtoFileModel(
        fileName = "config_v1.proto",
        protoPackage = Some("config.v1"),
        bosatsuPackage = pkg,
        outputFilePath = "Proto/Config/V1.bosatsu",
        syntax = Syntax.Proto3,
        enums = Vector(modeEnum),
        messages = Vector(endpointMessage, appConfigMessage)
      )

    val rendered = ProtoToBosatsu.renderAll(Vector(model))
    assertEquals(rendered.length, 1)

    val content = rendered.head.content
    assert(content.contains("package Proto/Config/V1"), content)
    assert(content.contains("from Bosatsu/Bytes import "), content)
    assert(content.contains("string_to_utf8_Bytes"), content)
    assert(content.contains("utf8_Bytes_to_String"), content)
    assert(!content.contains("from Bosatsu/Option import "), content)
    assert(content.contains("Mode()"), content)
    assert(content.contains("AppConfig()"), content)
    assert(content.contains("AppConfigTransport()"), content)
    assert(content.contains("enum Mode:"), content)
    assert(content.contains("ModeUnknown(value: Int64)"), content)
    assert(content.contains("from Bosatsu/Num/Int64 import "), content)
    assert(
      content.contains("exposes Bosatsu/Bytes, Bosatsu/Num/Int64"),
      content
    )
    assert(content.contains("port: Int64"), content)
    assert(content.contains("encode_int64: Option[Int64]"), content)
    assert(content.contains("weights: List[Int64]"), content)
    assert(content.contains("ratio: Float64"), content)
    assert(content.contains("enum AppConfigTransport:"), content)
    assert(content.contains("AppConfigTransportNotSet"), content)
    assert(content.contains("struct AppConfig("), content)
    assert(content.contains("labels: List[(String, String)]"), content)
    assert(content.contains("def encode_AppConfig"), content)
    assert(content.contains("def decode_AppConfig"), content)
    assert(content.contains("def encode_map_entry_labels"), content)
    assert(content.contains("def decode_map_entry_labels"), content)
    assertGeneratedCodeCompiles(rendered)
  }

  test("a singular bytes field is omitted when its Int64 length is zero") {
    val pkg = PackageName.parts("Proto", "Blob", "V1")

    val blobMessage =
      MessageModel(
        protoName = "Blob",
        bosatsuName = "Blob",
        packageName = pkg,
        fields = Vector(
          FieldModel(
            protoName = "payload",
            bosatsuName = "payload",
            number = 1,
            cardinality = Cardinality.Singular,
            fieldType = FieldType.Scalar(ScalarType.BytesType),
            packed = false
          )
        ),
        oneofs = Vector.empty
      )

    val model =
      ProtoFileModel(
        fileName = "blob.proto",
        protoPackage = Some("blob.v1"),
        bosatsuPackage = pkg,
        outputFilePath = "Proto/Blob/V1.bosatsu",
        syntax = Syntax.Proto3,
        enums = Vector.empty,
        messages = Vector(blobMessage)
      )

    val rendered = ProtoToBosatsu.renderAll(Vector(model))
    assertEquals(rendered.length, 1)

    // length_Bytes returns an Int64, so the generated test for an empty
    // field compares Int64 values. Running the codec checks that the
    // generated package type-checks against Bosatsu/Bytes and that the test
    // omits exactly the empty payload.
    val blobTest =
      """package BlobTest
        |
        |from Proto/Blob/V1 import Blob, encode_Blob, decode_Blob
        |from Bosatsu/Bytes import (
        |  Bytes, cmp_Bytes, empty_Bytes, int_List_to_Bytes, length_Bytes,
        |)
        |from Bosatsu/Num/Int64 import eq_Int64, int_low_bits_to_Int64 as i64
        |
        |def round_trips(payload: Bytes) -> Bool:
        |  match decode_Blob(encode_Blob(Blob(payload))):
        |    case Some(Blob(found)): cmp_Bytes(found, payload) matches EQ
        |    case None: False
        |
        |tests = TestSuite("Blob", [
        |  Assertion(
        |    eq_Int64(length_Bytes(encode_Blob(Blob(empty_Bytes))), i64(0)),
        |    "an empty bytes field is omitted"),
        |  Assertion(
        |    eq_Int64(length_Bytes(encode_Blob(Blob(int_List_to_Bytes([0])))), i64(3)),
        |    "a one-byte payload is written with its key and length"),
        |  Assertion(round_trips(empty_Bytes), "an empty payload round trips"),
        |  Assertion(round_trips(int_List_to_Bytes([1, 2, 3])), "a payload round trips"),
        |])
        |""".stripMargin

    TestUtils.runBosatsuTest(
      ProtoTestSources.wire ++ rendered.map(_.content) :+ blobTest,
      "BlobTest",
      4
    )
  }

  test("renderAll is deterministic and includes cross-package codec imports") {
    val sharedPkg = PackageName.parts("Proto", "Shared")
    val appPkg = PackageName.parts("Proto", "App")

    val sharedEnum =
      EnumModel(
        protoName = "Kind",
        bosatsuName = "Kind",
        packageName = sharedPkg,
        unknownCaseName = "KindUnknown",
        values = Vector(
          EnumValueModel("KIND_UNSPECIFIED", "KindUnspecified", 0),
          EnumValueModel("KIND_A", "KindA", 1)
        )
      )

    val childMessage =
      MessageModel(
        protoName = "Child",
        bosatsuName = "Child",
        packageName = sharedPkg,
        fields = Vector(
          FieldModel(
            protoName = "id",
            bosatsuName = "id",
            number = 1,
            cardinality = Cardinality.Singular,
            fieldType = FieldType.Scalar(ScalarType.UInt64Type),
            packed = false
          )
        ),
        oneofs = Vector.empty
      )

    val usesSharedMessage =
      MessageModel(
        protoName = "UsesShared",
        bosatsuName = "UsesShared",
        packageName = appPkg,
        fields = Vector(
          FieldModel(
            protoName = "child",
            bosatsuName = "child",
            number = 1,
            cardinality = Cardinality.Optional,
            fieldType = FieldType.MessageRef(sharedPkg, "Child"),
            packed = false
          ),
          FieldModel(
            protoName = "kind",
            bosatsuName = "kind",
            number = 2,
            cardinality = Cardinality.Singular,
            fieldType = FieldType.EnumRef(sharedPkg, "Kind"),
            packed = false
          )
        ),
        oneofs = Vector.empty
      )

    val appFile =
      ProtoFileModel(
        fileName = "app.proto",
        protoPackage = Some("app"),
        bosatsuPackage = appPkg,
        outputFilePath = "Proto/App.bosatsu",
        syntax = Syntax.Proto3,
        enums = Vector.empty,
        messages = Vector(usesSharedMessage)
      )

    val sharedFile =
      ProtoFileModel(
        fileName = "shared.proto",
        protoPackage = Some("shared"),
        bosatsuPackage = sharedPkg,
        outputFilePath = "Proto/Shared.bosatsu",
        syntax = Syntax.Proto3,
        enums = Vector(sharedEnum),
        messages = Vector(childMessage)
      )

    val rendered = ProtoToBosatsu.renderAll(Vector(sharedFile, appFile))
    assertEquals(
      rendered.map(_.outputFilePath),
      Vector("Proto/App.bosatsu", "Proto/Shared.bosatsu")
    )

    val appContent = rendered.head.content
    assert(appContent.contains("from Proto/Shared import "), appContent)
    assert(appContent.contains("Child"), appContent)
    assert(appContent.contains("Kind"), appContent)
    assert(appContent.contains("encode_Child"), appContent)
    assert(appContent.contains("decode_Child"), appContent)
    assert(appContent.contains("encode_enum_Kind"), appContent)
    assert(appContent.contains("decode_enum_Kind"), appContent)
    assertGeneratedCodeCompiles(rendered)
  }
}
