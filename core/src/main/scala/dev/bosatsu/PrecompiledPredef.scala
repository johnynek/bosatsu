package dev.bosatsu

import _root_.bosatsu.{TypedAst => proto}
import scala.util.Try

private[bosatsu] object PrecompiledPredef {
  private def fail(
      mode: CompileOptions.Mode,
      detail: String,
      cause: Option[Throwable] = None
  ): Nothing = {
    val message =
      s"internal error: invalid bundled Predef for mode $mode: $detail"
    cause match {
      case Some(error) => throw new IllegalStateException(message, error)
      case None        => throw new IllegalStateException(message)
    }
  }

  private def hexDigit(char: Char): Int =
    if (char >= '0' && char <= '9') char - '0'
    else if (char >= 'a' && char <= 'f') char - 'a' + 10
    else if (char >= 'A' && char <= 'F') char - 'A' + 10
    else -1

  private[bosatsu] def decodeHex(
      chunks: List[String]
  ): Either[String, Bytes] = {
    val hex = chunks.mkString
    if ((hex.length & 1) != 0)
      Left("hexadecimal content has an odd number of digits")
    else {
      val decoded = new Array[Byte](hex.length / 2)
      var index = 0
      var error: Option[String] = None
      while (index < decoded.length && error.isEmpty) {
        val offset = index * 2
        val high = hexDigit(hex.charAt(offset))
        val low = hexDigit(hex.charAt(offset + 1))
        if (high < 0)
          error = Some(s"invalid hexadecimal character at offset $offset")
        else if (low < 0)
          error = Some(s"invalid hexadecimal character at offset ${offset + 1}")
        else decoded(index) = ((high << 4) | low).toByte
        index += 1
      }

      error match {
        case Some(message) => Left(message)
        case None          => Right(Bytes.unsafeFromArray(decoded))
      }
    }
  }

  private[bosatsu] def decode(
      mode: CompileOptions.Mode,
      chunks: List[String]
  ): Package.Compiled = {
    val bytes = decodeHex(chunks).fold(
      message => fail(mode, message),
      identity
    )
    val packageProto =
      Try(proto.Package.parseFrom(bytes.unsafeReadOnlyView)).fold(
        error => fail(mode, "invalid protobuf package", Some(error)),
        identity
      )

    val packageName = ProtoConverter.pname(packageProto)
    if (packageName != PackageName.PredefName.asString)
      fail(
        mode,
        s"expected ${PackageName.PredefName.asString}, found $packageName"
      )
    if (packageProto.imports.nonEmpty)
      fail(mode, "bundled package must not declare imports")

    val (ifaces, packages) = ProtoConverter
      .packagesFromProto(
        ifaces = Nil,
        packs = List(packageProto),
        dependencyIfaces = Nil
      )
      .fold(
        error => fail(mode, "could not decode protobuf package", Some(error)),
        identity
      )

    if (ifaces.nonEmpty)
      fail(mode, s"expected no decoded interfaces, found ${ifaces.size}")

    packages match {
      case pack :: Nil if pack.name == PackageName.PredefName => pack
      case _                                                  =>
        fail(
          mode,
          s"expected one decoded ${PackageName.PredefName.asString} package"
        )
    }
  }

  def load(mode: CompileOptions.Mode): Package.Compiled = {
    val chunks = mode match {
      case CompileOptions.Mode.Emit          => PrecompiledPredefData.emit
      case CompileOptions.Mode.TypeCheckOnly =>
        PrecompiledPredefData.typeCheckOnly
    }
    decode(mode, chunks)
  }
}
