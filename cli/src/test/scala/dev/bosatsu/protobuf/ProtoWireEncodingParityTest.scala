package dev.bosatsu.protobuf

import com.google.protobuf.{ByteString, Descriptors, DynamicMessage}
import com.google.protobuf.DescriptorProtos.{
  DescriptorProto,
  FieldDescriptorProto,
  FieldOptions,
  FileDescriptorProto
}
import com.google.protobuf.DescriptorProtos.FieldDescriptorProto.{Label, Type}
import com.google.protobuf.compiler.plugin.CodeGeneratorRequest
import com.google.protobuf.descriptor.FileDescriptorProto as ScalaFileDescriptor
import dev.bosatsu.TestUtils
import scala.concurrent.duration.DurationInt

class ProtoWireEncodingParityTest extends munit.FunSuite {
  override val munitTimeout = 2.minutes

  private def field(name: String, number: Int, kind: Type) =
    FieldDescriptorProto
      .newBuilder()
      .setName(name)
      .setNumber(number)
      .setLabel(Label.LABEL_OPTIONAL)
      .setType(kind)

  private def repeated(name: String, number: Int, kind: Type, packed: Boolean) =
    field(name, number, kind)
      .setLabel(Label.LABEL_REPEATED)
      .setOptions(FieldOptions.newBuilder().setPacked(packed))

  // Use the same schema for the Java oracle and the actual protoc plugin.
  private val file = FileDescriptorProto
    .newBuilder()
    .setName("config_v1.proto")
    .setPackage("config.v1")
    .setSyntax("proto3")
    .addMessageType(
      DescriptorProto
        .newBuilder()
        .setName("SimpleConfig")
        .addField(field("name", 1, Type.TYPE_STRING))
        .addField(field("bits", 2, Type.TYPE_UINT32))
        .addField(repeated("weights", 3, Type.TYPE_SINT32, packed = true))
        .addField(field("ratio", 4, Type.TYPE_FLOAT))
        .addField(field("epsilon", 5, Type.TYPE_DOUBLE))
        .addField(field("count", 6, Type.TYPE_UINT64))
        .addField(field("change", 7, Type.TYPE_SINT64))
        .addField(field("offset", 8, Type.TYPE_INT32))
        .addField(repeated("words", 9, Type.TYPE_FIXED64, packed = false))
        .addField(repeated("samples", 10, Type.TYPE_SFIXED32, packed = true))
        .addField(field("data", 11, Type.TYPE_BYTES))
        .addField(field("total", 12, Type.TYPE_INT64))
        .addField(field("mask", 13, Type.TYPE_FIXED32))
        .addField(field("delta", 14, Type.TYPE_SFIXED64))
    )
    .build()

  private val descriptor =
    Descriptors.FileDescriptor
      .buildFrom(file, Array.empty)
      .getMessageTypes
      .get(0)

  private def named(name: String): Descriptors.FieldDescriptor =
    Option(descriptor.findFieldByName(name))
      .getOrElse(fail(s"missing field $name"))

  private def byteList(message: DynamicMessage): String =
    message.toByteArray.iterator.map(_ & 0xff).mkString("[", ", ", "]")

  test(
    "generated codecs round trip protobuf-java bytes and normalize mixed packing"
  ) {
    val request = CodeGeneratorRequest.defaultInstance
      .withProtoFile(Vector(ScalaFileDescriptor.parseFrom(file.toByteArray)))
      .withFileToGenerate(Vector(file.getName))
    val response = ProtocPluginMain.generateResponse(request)
    assertEquals(response.error, None)
    val generated = response.file.head.getContent

    val message = DynamicMessage
      .newBuilder(descriptor)
      .setField(named("name"), "api")
      // Later numeric fields must not shadow the accumulated "bits" field.
      .setField(named("bits"), Int.box(-1))
      .addRepeatedField(named("weights"), Int.box(-1))
      .addRepeatedField(named("weights"), Int.box(0))
      .addRepeatedField(named("weights"), Int.box(7))
      .setField(named("ratio"), Float.box(-0.0f))
      .setField(named("epsilon"), Double.box(-0.0d))
      .setField(named("count"), Long.box(-1L))
      .setField(named("change"), Long.box(Long.MinValue))
      .setField(named("offset"), Int.box(-1))
      .addRepeatedField(named("words"), Long.box(Long.MinValue))
      .addRepeatedField(named("words"), Long.box(1L))
      .addRepeatedField(named("samples"), Int.box(Int.MinValue))
      .addRepeatedField(named("samples"), Int.box(7))
      .setField(named("data"), ByteString.copyFromUtf8("payload"))
      .setField(named("total"), Long.box(Long.MaxValue))
      .setField(named("mask"), Int.box(-1))
      .setField(named("delta"), Long.box(Long.MinValue))
      .build()

    // Split weights across two packed chunks and a single value, then
    // pack two words despite packed=false. Compare with Java's re-encoding.
    val mixed = List(
      26, 2, 1, 0, 24, 14, 26, 2, 3, 4, 74, 16, 1, 0, 0, 0, 0, 0, 0, 0, 2, 0, 0,
      0, 0, 0, 0, 0
    )
    val canonical =
      DynamicMessage.parseFrom(descriptor, mixed.map(_.toByte).toArray)
    val checks =
      s"""package Proto/Check
         |from Bosatsu/Bytes import int_List_to_Bytes, bytes_to_Int_List
         |from Bosatsu/List import eq_List
         |from Proto/Config/V1 import encode_SimpleConfig, decode_SimpleConfig
         |
         |def check(data, expected):
         |  match decode_SimpleConfig(int_List_to_Bytes(data)):
         |    case Some(value): eq_List(eq_Int)(bytes_to_Int_List(encode_SimpleConfig(value)), expected)
         |    case None: False
         |
         |java_bytes = ${byteList(message)}
         |tests = TestSuite("protobuf-java", [
         |  Assertion(check(java_bytes, java_bytes), "generated round trip"),
         |  Assertion(check(${mixed.mkString("[", ", ", "]")}, ${byteList(
          canonical
        )}), "mixed packing"),
         |  Assertion(check([], []), "implicit defaults"),
         |  Assertion(decode_SimpleConfig(int_List_to_Bytes([26, 1, 128])) matches None, "bad packed varint"),
         |])
         |""".stripMargin

    TestUtils.runBosatsuTest(
      ProtoTestSources.wire ++ List(generated, checks),
      "Proto/Check",
      4
    )
  }
}
