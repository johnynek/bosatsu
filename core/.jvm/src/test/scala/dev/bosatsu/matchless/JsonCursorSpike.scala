package dev.bosatsu.matchless

import cats.data.NonEmptyList
import dev.bosatsu.IorMethods.*
import dev.bosatsu.{
  CompileOptions,
  Identifier,
  LocationMap,
  Package,
  PackageMap,
  PackageName,
  Par,
  Parser
}
import dev.bosatsu.codegen.clang.{ClangGen, Code}
import java.nio.file.{Files, Paths}

/** Compile the checked-in JSON parser and its dependencies to C. */
object JsonCursorSpike {
  def main(args: Array[String]): Unit = Par.noParallelism {
    val root = Paths.get(args(0)).resolve("test_workspace")
    val dir = Paths.get(args(1))
    val json = "Bosatsu/Json.bosatsu"
    val dependencies =
      List("Option", "Char", "Float64", "Bosatsu/Lazy", "Bosatsu/Eval")
        .map(name => s"$name.bosatsu")
    val out = Files.createDirectories(dir)
    val source = Files.readString(root.resolve(json))
    val inputs = NonEmptyList(json, dependencies).map { path =>
      val src =
        if (path == json) source else Files.readString(root.resolve(path))
      ((path, LocationMap(src)), Parser.unsafeParse(Package.parser, src))
    }
    val pm = PackageMap
      .typeCheckParsed(inputs, Nil, "<predef>", CompileOptions.Default)
      .strictToValidated
      .fold(errs => sys.error(errs.toList.mkString("\n")), identity)
    val c = ClangGen(pm)
      .renderMain(
        PackageName.parts("Bosatsu", "Json"),
        Identifier.Name("string_to_Json"),
        Code.Ident("run_main")
      )
      .fold(err => sys.error(err.toString), _.render(120))
    val _ = Files.writeString(out.resolve("Json.bosatsu"), source)
    val _ = Files.writeString(out.resolve("parser.c"), c)
  }
}
