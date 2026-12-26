package dev.bosatsu.matchless

import cats.data.NonEmptyList
import dev.bosatsu.IorMethods.*
import dev.bosatsu.{CompileOptions, Identifier, LocationMap, Package, PackageMap, PackageName, Par, Parser}
import dev.bosatsu.codegen.clang.{ClangGen, Code}
import java.nio.file.{Files, Paths}

/** Compile the real JSON module and a separate whitespace experiment.
  * Run in a fresh JVM per flag via scripts/json_cursor_spike.py.
  */
object JsonCursorSpike {
  private val trim = """def drop_ws(s: String) -> String:
  loop s:
    case " ${tail}" | "\t${tail}" | "\n${tail}" | "\r${tail}":
      drop_ws(tail)
    case _:
      s

"""

  def main(args: Array[String]): Unit = Par.noParallelism {
    val root = Paths.get(args(0)).resolve("test_workspace")
    val dir = Paths.get(args(1))
    val json = "Bosatsu/Json.bosatsu"
    val dependencies = List("Option", "Char", "Float64", "Bosatsu/Lazy", "Bosatsu/Eval")
      .map(name => s"$name.bosatsu")
    val source = Files.readString(root.resolve(json))
    val from = source.indexOf("def drop_ws(")
    val until = source.indexOf("def take_digits(", from)
    require(from >= 0 && until > from)
    val trimmed = source.substring(0, from) + trim + source.substring(until)

    def compile(name: String, text: String): Unit = {
      val out = Files.createDirectories(dir.resolve(name))
      val inputs = NonEmptyList(json, dependencies).map { path =>
        val src = if (path == json) text else Files.readString(root.resolve(path))
        ((path, LocationMap(src)), Parser.unsafeParse(Package.parser, src))
      }
      val pm = PackageMap.typeCheckParsed(inputs, Nil, "<predef>", CompileOptions.Default)
        .strictToValidated.fold(errs => sys.error(errs.toList.mkString("\n")), identity)
      val c = ClangGen(pm).renderMain(
        PackageName.parts("Bosatsu", "Json"),
        Identifier.Name("parse_Json"),
        Code.Ident("run_main")
      ).fold(err => sys.error(err.toString), _.render(120))
      val _ = Files.writeString(out.resolve("Json.bosatsu"), text)
      val _ = Files.writeString(out.resolve("parser.c"), c)
    }

    compile("original", source)
    compile("trim", trimmed)
  }
}
