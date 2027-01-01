package dev.bosatsu

import _root_.bosatsu.{TypedAst => proto}
import cats.data.{Ior, NonEmptyList}
import dev.bosatsu.IorMethods.IorExtension
import scala.util.{Failure, Success, Try}

/** What the tests of `Int64Intrinsics` and `RecursionTrustedTypes` share:
  * type-checking sources, and artifacts that take the name of a core package.
  */
trait CoreDeclarationGuardHelpers { self: munit.FunSuite =>
  protected def typeCheckResult(
      srcs: List[String],
      ifaces: List[Package.Interface]
  ): Ior[NonEmptyList[PackageError], PackageMap.Compiled] = {
    val parsed = srcs.zipWithIndex.map { case (src, idx) =>
      ((s"test$idx", LocationMap(src)), Parser.unsafeParse(Package.parser, src))
    }
    Par.noParallelism {
      PackageMap.typeCheckParsed(
        NonEmptyList.fromListUnsafe(parsed),
        ifaces,
        "<predef>",
        CompileOptions.Default
      )
    }
  }

  protected def typeCheck(
      srcs: List[String],
      ifaces: List[Package.Interface]
  ): PackageMap.Compiled =
    typeCheckResult(srcs, ifaces).strictToValidated.fold(
      errs => fail(errs.toList.mkString("typecheck failed: ", "\n", "")),
      identity
    )

  // Compile `src`, which declares `package <name>`, under another package
  // name, then rename it in the encoded artifact, as an older compiler could
  // have produced.
  protected def renamedArtifacts(
      name: PackageName,
      src: String
  ): (proto.Interface, proto.Package) = {
    val declared = s"package ${name.asString}"
    assert(src.contains(declared), src)
    val fakeName = "Fake/" + name.asString
    val pack = typeCheck(src.replace(declared, s"package $fakeName") :: Nil, Nil)
      .toMap(PackageName.parse(fakeName).get)
    def rename(strings: Seq[String]): Seq[String] =
      strings.map(s => if (s == fakeName) name.asString else s)
    val iface = ProtoConverter.interfaceToProto(Package.interfaceOf(pack)).get
    val impl = ProtoConverter.packageToProto(pack).get
    (iface.withStrings(rename(iface.strings)), impl.withStrings(rename(impl.strings)))
  }

  protected def assertDecodeRejects[A](
      name: PackageName,
      result: Try[A],
      expected: String
  ): Unit =
    result match {
      case Success(_) => fail(s"expected decode failure containing $expected")
      case Failure(err) =>
        val msg = Option(err.getMessage).getOrElse(err.toString)
        assert(msg.contains(s"${name.asString} must match the core library"), msg)
        assert(msg.contains(expected), msg)
    }
}
