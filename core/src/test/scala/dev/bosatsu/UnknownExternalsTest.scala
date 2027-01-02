package dev.bosatsu

import cats.data.{Chain, NonEmptyList}
import dev.bosatsu.IorMethods.IorExtension
import dev.bosatsu.codegen.{CompilationSource, MatchlessTranspiler}
import dev.bosatsu.codegen.clang.{ClangGen, Code}
import dev.bosatsu.codegen.python.PythonTranspiler
import dev.bosatsu.matchless.PassOptions
import dev.bosatsu.rankn.Type
import dev.bosatsu.tool.{CliException, ExitCode, Output, ShowSelection, ShowSupport}

/** The type checker and the decoder give every external a type, so no source
  * or file can reach these errors. A package built by hand can.
  */
class UnknownExternalsTest extends munit.FunSuite {
  private type Result[A] = Either[Throwable, A]
  private val platformIO = MemoryMain[Result].platformIO
  private val demo = PackageName.parts("Demo")
  private val seed = Identifier.Name("seed")
  private val answer = Identifier.Name("answer")

  private val checked: PackageMap.Typed[Any] = {
    val source =
      """package Demo
        |export answer
        |external seed: Int
        |answer = seed
        |""".stripMargin
    val parsed = Parser.unsafeParse(Package.parser, source)
    Par.noParallelism {
      PackageMap
        .typeCheckParsed(
          NonEmptyList.one((("test", LocationMap(source)), parsed)),
          Nil,
          "<predef>",
          CompileOptions.Default
        )
        .strictToValidated
        .fold(errs => fail(errs.toList.mkString("\n")), PackageMap.toAnyTyped(_))
    }
  }

  private val names: NonEmptyList[Identifier.Bindable] =
    NonEmptyList.of(Identifier.Name("mystery"), Identifier.Backticked("a/b"))
  private val malformed: PackageMap.Typed[Any] = {
    val pack = checked.toMap(demo)
    val (program, imports) = pack.program
    checked + pack.copy(program =
      (program.copy(externalDefs = program.externalDefs ::: names.toList), imports)
    )
  }
  private val unknown = Package.UnknownExternals(demo, names)
  private val message = "no type for external definitions in Demo: mystery, `a/b`"
  private val commandError = Left(CliException.Basic(message, ExitCode.Error))

  test("external definitions are all typed, or the ones without a type are named") {
    assertEquals(checked.toMap(demo).typedExternals, Right(List(seed -> Type.IntType)))
    assertEquals(checked.allExternals.map(_(demo)), Right(List(seed -> Type.IntType)))
    assertEquals(malformed.toMap(demo).typedExternals, Left(unknown))
    assertEquals(malformed.allExternals, Left(unknown))
    assertEquals(unknown.message, message)
  }

  test("the C generator reports externals without a type") {
    Par.noParallelism {
      val gen = ClangGen(malformed)
      val expected = Left(ClangGen.Error.UnknownExternals(unknown))
      assertEquals(gen.renderMain(demo, answer, Code.Ident("run_main")), expected)
      assertEquals(gen.renderTests(Nil), expected)
      assertEquals(gen.generateSuppliedExternalsStub, expected)
      assertEquals(gen.ExternalResolver.nativeBindings(Nil), expected)
      assertEquals(expected.value.display.render(80), message)
    }
  }

  test("Python, bundles and show report externals without a type as command errors") {
    Par.noParallelism {
      val out = Chain("out")
      val python = PythonTranspiler.Arguments(Nil, Nil, out, platformIO)
      assertEquals(
        PythonTranspiler.renderAll(malformed, python).runA(MemoryMain.State.empty),
        commandError
      )

      val bundle = MatchlessTranspiler.Arguments(
        mains = List(demo -> None),
        entries = EntryPoints.default,
        format = None,
        output = out,
        platformIO = platformIO
      )
      assertEquals(
        MatchlessTranspiler
          .renderFiles(malformed, List(demo), bundle)
          .runA(MemoryMain.State.empty),
        commandError
      )

      val request = ShowSupport.Request(
        selection = ShowSelection.Request(Nil, Nil, Nil, externalsOnly = false),
        mode = ShowSupport.Mode.Ir(Output.ShowIr.Matchless),
        compileOptions = CompileOptions.Default,
        matchlessPassOptions = PassOptions.Default,
        packageNamesOnly = false,
        validateTypedExpr = false
      )
      val packs = List(malformed.toMap(demo))
      val shown = request.output(packs, Nil, json = false, Option.empty[Chain[String]])(
        ShowSupport.matchlessForShow[Unit](
          packs,
          request,
          CompilationSource.namespace(malformed)
        )
      )
      assertEquals(shown, commandError)
    }
  }
}
