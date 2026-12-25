package dev.bosatsu

import dev.bosatsu.matchless.{
  Expr as MatchlessExpr,
  LocalPassOptions,
  FromTypedExpr
}
import cats.{Order, Show}
import cats.data.{Chain, Ior, NonEmptyList, Validated, ValidatedNec}
import java.nio.file.{Files, Paths}
import dev.bosatsu.cache.{CompileCache, InferCache, InferPhases}
import dev.bosatsu.rankn._
import dev.bosatsu.tool.Output
import munit.Assertions.{assertEquals, fail}
import IorMethods.IorExtension
import scala.collection.mutable
import scala.collection.immutable.SortedMap

import cats.syntax.all._

object TestUtils {

  type TypeValidationError = TypeValidator.TypeValidationError

  def assertValid[A](te: TypedExpr[A]): Unit =
    TypeValidator.assertValid(te)

  /** `te` as it is read back after being written. A package stores the type an
    * annotation widens to and never its proof, so a round trip gives the same
    * tree with every annotation's evidence unrecorded.
    */
  def unrecorded[A](te: TypedExpr[A]): TypedExpr[A] =
    te.traverseUp[cats.Id] {
      case TypedExpr.Annotation(term, tpe, _) =>
        TypedExpr.Annotation(term, tpe, TypedExpr.SubtypeEvidence.Unrecorded)
      case other => other
    }

  def unrecordedPackage[A](pack: Package.Typed[A]): Package.Typed[A] = {
    val (program, imports) = pack.program
    val lets = program.lets.map { case (name, rec, te) =>
      (name, rec, unrecorded(te))
    }
    pack.copy(program = (program.copy(lets = lets), imports))
  }

  def validateTypes[A](
      te: TypedExpr[A],
      names: Map[TypedExpr.Name[A], Type],
      env: TypeEnv[Kind.Arg]
  ): ValidatedNec[TypeValidationError, Unit] =
    // a tree built by hand or read from a package need not have its proofs
    TypeValidator.validateTypes(te, names, env, TypeValidator.Evidence.Searched)

  /** Like validateTypes, for a tree that inference or a rewrite has just built:
    * every annotation has to carry its proof.
    */
  def validateRecorded[A](
      te: TypedExpr[A],
      names: Map[TypedExpr.Name[A], Type],
      env: TypeEnv[Kind.Arg]
  ): ValidatedNec[TypeValidationError, Unit] =
    TypeValidator.validateTypes(te, names, env, TypeValidator.Evidence.Recorded)

  def validatePackageMap[A](
      pm: PackageMap.Typed[A],
      stage: String
  ): ValidatedNec[TypeValidationError, Unit] =
    TypeValidator.validatePackageMap(pm, stage, TypeValidator.Evidence.Recorded)

  // The package maps tests check were compiled in the test, so every
  // annotation in them has to carry its proof.
  def assertPackageMapTypeConnections[A](
      pm: PackageMap.Typed[A],
      stage: String
  ): Unit =
    TypeValidator.assertPackageMapTypeConnections(
      pm,
      stage,
      TypeValidator.Evidence.Recorded
    )

  def assertRewritePipelineTypeConnections[A: cats.Eq](
      unoptimized: PackageMap.Typed[A]
  ): Unit =
    TypeValidator.assertRewritePipelineTypeConnections(unoptimized)

  private def normalizeWithRewriteValidation(
      pack: PackageName,
      fullTypeEnv: TypeEnv[Kind.Arg],
      unoptimized: Program[
        TypeEnv[Kind.Arg],
        TypedExpr[Declaration],
        List[Statement]
      ]
  ): Program[TypeEnv[Kind.Arg], TypedExpr[Declaration], List[Statement]] =
    TypeValidator.normalizeWithRewriteValidation(pack, fullTypeEnv, unoptimized)

  type SourceConvertedProgram = Program[
    (TypeEnv[Kind.Arg], ParsedTypeEnv[Option[Kind.Arg]]),
    Expr[Declaration],
    List[Statement]
  ]

  private val predefInterface: Package.Interface =
    Package.interfaceOf(PackageMap.predefCompiled)

  private def importAllPredef[A](
      pack: A
  ): Import[A, NonEmptyList[Referant[Kind.Arg]]] = {
    val items =
      predefInterface.exports
        .groupBy(_.name)
        .iterator
        .map { case (name, exports) =>
          ImportedName.OriginalName(
            name,
            NonEmptyList.fromListUnsafe(exports.map(_.tag))
          )
        }
        .toList

    Import(pack, NonEmptyList.fromListUnsafe(items))
  }

  val predefResolvedImport
      : Import[Package.Interface, NonEmptyList[Referant[Kind.Arg]]] =
    importAllPredef(predefInterface)

  private val predefSourceImport
      : Import[PackageName, NonEmptyList[Referant[Kind.Arg]]] =
    importAllPredef(PackageName.PredefName)

  private def sourceConvertedProgramOf(
      pack: PackageName,
      imports: List[Import[PackageName, NonEmptyList[Referant[Kind.Arg]]]],
      str: String
  ): SourceConvertedProgram = {
    val stmt = statementsOf(str)
    SourceConverter.toProgram(pack, imports, stmt) match {
      case Ior.Right(prog)   => prog
      case Ior.Both(_, prog) => prog
      case Ior.Left(err)     => fail(s"source conversion failed: $err")
    }
  }

  def sourceConvertedProgramOf(
      pack: PackageName,
      str: String
  ): SourceConvertedProgram =
    sourceConvertedProgramOf(pack, Nil, str)

  def sourceConvertedProgramOf(str: String): SourceConvertedProgram =
    sourceConvertedProgramOf(testPackage, str)

  // Converts `str` with all of Predef imported, so names written in the
  // source resolve to the same Predef globals that desugaring emits.
  def sourceConvertedProgramWithPredefOf(str: String): SourceConvertedProgram =
    sourceConvertedProgramOf(testPackage, predefSourceImport :: Nil, str)

  def parsedTypeEnvOf(
      pack: PackageName,
      str: String
  ): ParsedTypeEnv[Option[Kind.Arg]] =

    sourceConvertedProgramOf(pack, str).types._2

  val predefParsedTypeEnv: ParsedTypeEnv[Option[Kind.Arg]] = {
    val p = Package.predefPackage
    val prog = SourceConverter.toProgram(p.name, Nil, p.program) match {
      case Ior.Right(prog)   => prog
      case Ior.Both(_, prog) => prog
      case Ior.Left(err)     => sys.error(err.toString)
    }
    prog.types._2
  }

  def typeEnvOf(pack: PackageName, str: String): TypeEnv[Option[Kind.Arg]] =
    TypeEnv.fromParsed(parsedTypeEnvOf(pack, str))

  def statementsOf(str: String): List[Statement] =
    Parser.unsafeParse(Statement.parser, str)

  val testPackage: PackageName = PackageName.parts("Test")

  // Type check one package of statements against Predef, as Package.inferBody
  // does before loop lowering and normalization, failing on any error.
  private def inferUnoptimized(statement: String): (
      TypeEnv[Kind.Arg],
      Program[TypeEnv[Kind.Arg], TypedExpr[Declaration], List[Statement]]
  ) = {
    val stmts = Parser.unsafeParse(Statement.parser, statement)
    Package
      .inferBodyUnopt(testPackage, predefResolvedImport :: Nil, Nil, stmts)
      .strictToValidated match {
      case Validated.Invalid(errs) =>
        val lm = LocationMap(statement)
        val packMap = Map((testPackage, (lm, statement)))
        val msg = errs.toList
          .map { err =>
            err.message(packMap, LocationMap.Colorize.None)
          }
          .mkString("", "\n==========\n", "\n")
        sys.error("inference failure: " + msg)
      case Validated.Valid(result) =>
        result
    }
  }

  def checkLast[A](
      statement: String
  )(fn: TypedExpr[Declaration] => A): A = {
    val (fullTypeEnv, program) = inferUnoptimized(statement)
    val normalized =
      normalizeWithRewriteValidation(testPackage, fullTypeEnv, program)
    normalized.lets.foreach { case (_, _, te) => assertValid(te) }
    fn(normalized.lets.last._3)
  }

  /** The last let of the statements as type checking leaves it, before
    * normalization.
    */
  def checkLastUnoptimized[A](
      statement: String
  )(fn: TypedExpr[Declaration] => A): A = {
    val (_, program) = inferUnoptimized(statement)
    fn(program.lets.last._3)
  }

  def checkEnvExpr[A](
      statement: String
  )(
      fn: (
          TypeEnv[Kind.Arg],
          List[(Identifier.Bindable, RecursionKind, TypedExpr[Declaration])]
      ) => A
  ): A = {
    val stmts = Parser.unsafeParse(Statement.parser, statement)
    val sourceConverted =
      SourceConverter.toProgram(
        testPackage,
        predefSourceImport :: Nil,
        stmts
      ) match {
        case Ior.Right(prog)   => prog
        case Ior.Both(_, prog) => prog
        case Ior.Left(errs)    =>
          fail(s"source conversion failed: ${errs.toList.mkString(", ")}")
      }

    val Program((importedTypeEnv, parsedTypeEnv0), lets, _, _) = sourceConverted
    val parsedTypeEnv =
      KindFormula.solveShapesAndKinds(importedTypeEnv, parsedTypeEnv0) match {
        case Ior.Right(inferred) =>
          inferred
        case Ior.Both(_, inferred) =>
          inferred
        case Ior.Left(errs) =>
          fail(s"kind inference failed: ${errs.toList.mkString(", ")}")
      }

    val typeEnv = TypeEnv.fromParsed(parsedTypeEnv)
    val fullTypeEnv = importedTypeEnv ++ typeEnv
    val withFqn = fullTypeEnv.referencedPackages.iterator.flatMap { p =>
      fullTypeEnv.localValuesOf(p).iterator.map { case (n, t) =>
        ((Option(p), n), t)
      }
    }.toMap

    val extDefRegions: Map[Identifier.Bindable, Region] =
      stmts.iterator.collect { case ed: Statement.ExternalDef =>
        ed.name -> ed.region
      }.toMap
    val theseExternals =
      parsedTypeEnv.externalDefs.collect {
        case (pack, b, t) if pack == testPackage =>
          val region = extDefRegions.getOrElse(b, Region(0, 1))
          (b, (t, region))
      }.toMap

    val typedLetsEither =
      Infer
        .typeCheckLets(testPackage, lets, theseExternals)
        .runFully(
          withFqn,
          importedTypeEnv.typeConstructors ++ typeEnv.typeConstructors,
          fullTypeEnv.toKindMap,
          fullTypeEnv.allTypeAliases.iterator
            .map(ta => ta.toTypeConst -> ta)
            .toMap
        )
    val typedLets =
      typedLetsEither.fold(
        err => fail(s"type inference failed: $err"),
        identity
      )

    fn(fullTypeEnv, typedLets)
  }

  def checkPackageMap[A](
      statement: String
  )(
      fn: PackageMap.Typed[Declaration] => A
  ): A = {
    val (fullTypeEnv, program) = inferUnoptimized(statement)
    val normalized =
      normalizeWithRewriteValidation(testPackage, fullTypeEnv, program)
    normalized.lets.foreach { case (_, _, te) => assertValid(te) }
    val pack: Package.Typed[Declaration] =
      Package(testPackage, Nil, Nil, (normalized, ImportMap.empty))
    val pm: PackageMap.Typed[Declaration] =
      PackageMap.empty + pack + PackageMap.predefInferred
    assertPackageMapTypeConnections(pm, "optimized")
    fn(pm)
  }

  def checkMatchless[A](
      statement: String
  )(
      fn: Map[
        PackageName,
        List[(Identifier.Bindable, MatchlessExpr[Unit])]
      ] => A
  ): A =
    checkPackageMap(statement) { pm =>
      Par.withEC {
        given Order[Unit] = Order.fromOrdering
        val comp =
          FromTypedExpr.compile((), pm, LocalPassOptions.Default)
        fn(comp)
      }
    }

  def compileFile(path: String, rest: String*)(implicit
      ec: Par.EC
  ): PackageMap.Typed[Any] = {
    def toS(s: String): String =
      new String(Files.readAllBytes(Paths.get(s)), "UTF-8")

    val packNEL =
      NonEmptyList(path, rest.toList)
        .map { s =>
          val str = toS(s)
          val pack = Parser.unsafeParse(Package.parser, str)
          (("", LocationMap(str)), pack)
        }

    val res =
      PackageMap.typeCheckParsed(packNEL, Nil, "", CompileOptions.Default)
    res.left match {
      case Some(err) => sys.error(err.toString)
      case None      => ()
    }

    val pm = res.right.get
    assertPackageMapTypeConnections(pm, "optimized")
    pm
  }

  // Test-only helper for cases that need Declaration-tagged packages after
  // finish phases. Production code should use the compiled artifact boundary.
  def typeCheckParsedInferred[A: Show](
      packs: NonEmptyList[((A, LocationMap), Package.Parsed)],
      ifs: List[Package.Interface],
      predefKey: A,
      compileOptions: CompileOptions
  )(implicit
      cpuEC: Par.EC
  ): Ior[NonEmptyList[PackageError], PackageMap.Inferred] = {
    import Par.F

    val capturedLock = new AnyRef
    val captured = mutable.HashMap.empty[PackageName, Package.Inferred]
    val defaultPhases = InferPhases.default
    val capturePhases = new InferPhases {
      val id: String = defaultPhases.id

      def dependencyInterface(pack: Package.Typed[Any]): Package.Interface =
        defaultPhases.dependencyInterface(pack)

      def finishPackage(
          pack: Package.Inferred,
          depIfaces: SortedMap[PackageName, Package.Interface],
          compileOptions: CompileOptions
      ): Package.Inferred = {
        val finished =
          defaultPhases.finishPackage(pack, depIfaces, compileOptions)
        capturedLock.synchronized {
          captured.update(finished.name, finished)
        }
        finished
      }
    }

    def toInferredMap(compiled: PackageMap.Compiled): PackageMap.Inferred =
      PackageMap(
        SortedMap.from(
          compiled.toMap.keysIterator.map { name =>
            name -> capturedLock.synchronized {
              captured.getOrElse(
                name,
                sys.error(
                  s"invariant violation: missing captured inferred package for $name"
                )
              )
            }
          }
        )
      )

    Par
      .await(
        PackageMap.typeCheckParsed[F, A](
          packs,
          ifs,
          predefKey,
          compileOptions,
          InferCache.noop[F, CompileCache.GenerateKeyInput, Package.Compiled],
          capturePhases
        )
      )
      .map(toInferredMap)
  }

  def makeInputArgs(files: List[(Chain[String], Any)]): List[String] =
    files.flatMap { case (idx, _) =>
      "--input" :: idx.iterator.mkString("/") :: Nil
    }

  private type ErrorOr[A] = Either[Throwable, A]
  private val module = MemoryMain[ErrorOr]

  private def withExplicitPackage(
      packageName: String,
      source: String
  ): String =
    if (source.linesIterator.exists(_.trim.startsWith("package "))) source
    else s"package $packageName\n\n$source"

  def evalTest(packages: List[String], mainPackS: String, expected: Value) = {
    val files = packages.zipWithIndex.map(_.swap).map { case (idx, content) =>
      val packageName = s"Package$idx"
      Chain.one(packageName) -> withExplicitPackage(packageName, content)
    }

    module.runWith(files)(
      "tool" :: "eval" :: "--main" :: mainPackS :: makeInputArgs(files)
    ) match {
      case Right(Output.EvaluationResult(got, _, gotDoc)) =>
        val gv = got.value
        assertEquals(
          gv,
          expected,
          s"${gotDoc.value.render(80)}\n\n$gv != $expected"
        )
      case Right(other) =>
        fail(s"got an unexpected success: $other")
      case Left(err) =>
        module.mainExceptionToString(err) match {
          case Some(msg) => fail(msg)
          case None      => fail(s"got an exception: $err")
        }
    }
  }

  /** Evaluate `main` in a single package (no package line) from its lets as
    * type checking leaves them, without loop lowering or normalization. This is
    * the program the recursion check reasons about.
    */
  def evalUnnormalizedMain(source: String): Value = {
    val (_, program) = inferUnoptimized(source)
    val typed: Package.Typed[Declaration] =
      Package(testPackage, Nil, Nil, (program, ImportMap.empty))
    val pm = PackageMap.empty + typed + PackageMap.predefInferred
    Evaluation(pm, Predef.jvmExternals)
      .evaluateName(testPackage, Identifier.Name("main"))
      .getOrElse(fail("no main in the package"))
      ._1
      .value
  }

  def evalTestJson(
      packages: List[String],
      mainPackS: String,
      expected: Json
  ) = {
    val files = packages.zipWithIndex.map(_.swap).map { case (idx, content) =>
      val packageName = s"Package$idx"
      Chain.one(packageName) -> withExplicitPackage(packageName, content)
    }

    module.runWith(files)(
      "tool" :: "json" :: "write" :: "--main" :: mainPackS :: "--output" :: "-1" :: makeInputArgs(
        files
      )
    ) match {
      case Right(Output.JsonOutput(got, _)) =>
        assertEquals(got, expected, s"$got != $expected")
      case Right(other) =>
        fail(s"got an unexpected success: $other")
      case Left(err) =>
        fail(s"got an exception: $err")
    }
  }

  def runBosatsuTest(
      packages: List[String],
      mainPackS: String,
      assertionCount: Int
  ) = {
    val files = packages.zipWithIndex.map(_.swap).map { case (idx, content) =>
      val packageName = s"Package$idx"
      Chain.one(packageName) -> withExplicitPackage(packageName, content)
    }

    module.runWith(files)(
      "tool" :: "test" :: "--test_package" :: mainPackS :: makeInputArgs(
        files
      )
    ) match {
      case Right(Output.TestOutput(results, _, _)) =>
        results.collect { case (_, Some(t)) => t.value } match {
          case t :: Nil =>
            assertEquals(
              t.assertions,
              assertionCount,
              s"${t.assertions} != $assertionCount"
            )
            val Test.Report(_, failcount, message) =
              Test.report(t, LocationMap.Colorize.None)
            assertEquals(t.failures.map(_.assertions).getOrElse(0), failcount)
            if (failcount > 0) fail(message.render(80))
            else ()
          case other =>
            fail(s"expected exactly one test result, got: $other")
        }
      case Right(other) =>
        fail(s"got an unexpected success: $other")
      case Left(err) =>
        module.mainExceptionToString(err) match {
          case Some(err) =>
            fail(err)
          case None =>
            err.printStackTrace
            fail(err.toString)
        }
    }
  }

  def testInferred(
      packages: List[String],
      mainPackS: String,
      inferredHandler: (PackageMap.Compiled, PackageName) => Unit
  )(implicit ec: Par.EC) = {
    val mainPack = PackageName.parse(mainPackS).get

    val parsed = packages.zipWithIndex.traverse { case (pack, i) =>
      Parser.parse(Package.parser, pack).map { case (lm, parsed) =>
        ((i.toString, lm), parsed)
      }
    }

    val parsedPaths = parsed match {
      case Validated.Valid(vs)     => vs
      case Validated.Invalid(errs) =>
        errs.toList.foreach { p =>
          System.err.println(
            p.showContext(LocationMap.Colorize.None).render(80)
          )
        }
        sys.error("failed to parse") // errs.toString)
    }

    val fullParsed =
      PackageMap
        .withPredefA(("predef", LocationMap("")), parsedPaths)
        .map { case ((path, _), p) => (path, p) }

    PackageMap
      .resolveThenInfer(fullParsed, Nil, CompileOptions.NoOptimize)
      .strictToValidated match {
      case Validated.Valid(unoptimizedPackMap) =>
        assertRewritePipelineTypeConnections(unoptimizedPackMap)
      case Validated.Invalid(errs) =>
        val tes = errs.toList
          .collect { case te: PackageError.TypeErrorIn =>
            te.tpeErr.toString
          }
          .mkString("\n")
        fail(tes + "\n" + errs.toString)
    }

    PackageMap
      .resolveThenInfer(fullParsed, Nil, CompileOptions.Default)
      .strictToValidated match {
      case Validated.Valid(packMap) =>
        assertPackageMapTypeConnections(packMap, "optimized")
        inferredHandler(packMap, mainPack)

      case Validated.Invalid(errs) =>
        val tes = errs.toList
          .collect { case te: PackageError.TypeErrorIn =>
            te.tpeErr.toString
          }
          .mkString("\n")
        fail(tes + "\n" + errs.toString)
    }
  }

  def evalFail(
      packages: List[String]
  )(errFn: PartialFunction[PackageError, Unit])(implicit ec: Par.EC) = {

    val parsed = packages.zipWithIndex.traverse { case (pack, i) =>
      Parser.parse(Package.parser, pack).map { case (lm, parsed) =>
        ((i.toString, lm), parsed)
      }
    }

    val parsedPaths = parsed match {
      case Validated.Valid(vs)     => vs
      case Validated.Invalid(errs) =>
        sys.error(s"parse fail: ${errs}")
    }

    // use parallelism to typecheck
    val withPre =
      PackageMap.withPredefA(("predef", LocationMap("")), parsedPaths)

    val withPrePaths = withPre.map { case ((path, _), p) => (path, p) }
    PackageMap
      .resolveThenInfer(withPrePaths, Nil, CompileOptions.Default)
      .left match {
      case None =>
        fail("expected to fail type checking")

      case Some(errs) if errs.collect(errFn).nonEmpty =>
        // make sure we can print the messages:
        given cats.Show[String] = cats.Show.fromToString
        val sm = PackageMap.buildSourceMap(withPre)
        errs.toList.foreach(_.message(sm, LocationMap.Colorize.None))
        assert(true)
      case Some(errs) =>
        fail(s"failed, but no type errors: $errs")
    }
  }

}
