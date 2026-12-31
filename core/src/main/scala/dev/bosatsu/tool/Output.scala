package dev.bosatsu.tool

import dev.bosatsu.matchless.{Expr, MatchlessEdn, Pass}
import _root_.bosatsu.{TypedAst => proto}
import cats.Eval
import cats.data.{Chain, NonEmptyList}
import cats.implicits.catsKernelOrderingForOrder
import cats.syntax.all._
import dev.bosatsu.{
  BosatsuInt as BInt,
  CompileOptions,
  Bytes,
  Identifier,
  Json,
  Kind,
  Import,
  Package,
  PackageName,
  PackageSignatures,
  PlatformIO,
  PredefImpl,
  ProtoConverter,
  Referant,
  Test,
  Value,
  rankn
}
import org.typelevel.paiges.Doc
import dev.bosatsu.LocationMap.Colorize
import BInt.*

sealed abstract class Output[+Path] {
  final def report[F[_], P >: Path](
      platformIO: PlatformIO[F, P]
  ): F[ExitCode] = {
    import platformIO._

    this match {
      case Output.TestOutput(resMap, color, quiet) =>
        val hasMissing = resMap.exists(_._2.isEmpty)
        // it would be nice to run in parallel, but
        // ToValue is not currently threadsafe
        val totalStart = System.nanoTime()
        val evalTest = resMap.map {
          case (p, Some(evalTest)) =>
            val start = System.nanoTime()
            val result = evalTest.value
            val elapsedNanos = System.nanoTime() - start
            (p, Some((result, elapsedNanos)))
          case (p, None) => (p, None)
        }
        val totalElapsedNanos = System.nanoTime() - totalStart

        val testReport =
          Test.outputForTimed(evalTest, color, totalElapsedNanos, quiet)
        val success = !hasMissing && (testReport.fails == 0)
        val code = if (success) ExitCode.Success else ExitCode.Error
        writeStdout(testReport.doc).as(code)
      case Output.EvaluationResult(_, tpe, resDoc) =>
        val tDoc = rankn.Type.fullyResolvedDocument.document(tpe)
        val doc =
          resDoc.value + (Doc.lineOrEmpty + Doc.text(": ") + tDoc).nested(4)
        writeStdout(doc).as(ExitCode.Success)
      case Output.RunMainResult(runResult) =>
        val run = runResult.value
        val out =
          if (run.stdout.nonEmpty) writeStdout(Doc.text(run.stdout))
          else moduleIOMonad.unit
        val err =
          if (run.stderr.nonEmpty) writeError(Doc.text(run.stderr))
          else moduleIOMonad.unit
        val (exitCode, extraDoc) = Output.mainRunResult(run)
        val extraErr = extraDoc match {
          case Some(doc) => writeError(doc)
          case None      => moduleIOMonad.unit
        }
        (out *> err *> extraErr).as(exitCode)
      case Output.JsonOutput(json, pathOpt) =>
        writeOut(json.toDoc, pathOpt)
          .as(ExitCode.Success)
      case Output.AtomicFileSet(files) =>
        writeFileSetAtomic(files).as(ExitCode.Success)

      case Output.TranspileOut(outs) =>
        outs.toList
          .map { case (p, d) =>
            (p, platformIO.writeDoc(p, d))
          }
          .sortBy(_._1)(using platformIO.pathOrdering)
          .traverse_ { case (_, w) => w }
          .as(ExitCode.Success)

      case Output.PackageGroup(group, implementation, signature) =>
        for {
          bundle <- moduleIOMonad.fromTry(
            PackageSignatures.encode(
              group.members.map(Package.interfaceOf(_))
            )
          )
          requirements <- moduleIOMonad.fromTry(
            PackageSignatures.buildRequirements(group)
          )
          compiled <- moduleIOMonad.fromTry(
            ProtoConverter.packagesToProto(group.members)
          )
          sourceOrigins <- moduleIOMonad.fromTry(
            ProtoConverter.sourceOriginsToProto(
              group.members.map(_.name),
              group.sourceOrigins
            )
          )
          files = List(
            signature -> Bytes.fromMessage(bundle),
            implementation -> Bytes.fromMessage(
              compiled
                .withBuildRequirements(requirements)
                .withSourceOrigins(sourceOrigins)
            )
          )
          _ <- writePackageOutputs(files)
        } yield ExitCode.Success

      case Output.CompileOut(packList, ifout, output) =>
        val ifres = ifout match {
          case None            => moduleIOMonad.unit
          case Some(ifacePath) =>
            val ifs = packList.map(Package.interfaceOf(_))
            writeInterfaces(ifs, ifacePath)
        }
        val out = output.fold(moduleIOMonad.unit)(writePackages(packList, _))

        (ifres *> out).as(ExitCode.Success)

      case Output.ShowOutput(show, output) =>
        val doc = ShowEdn.showDoc(show)
        writeOut(doc, output).as(ExitCode.Success)

      case Output.DepsOutput(depinfo, output, style) =>
        val tupleOrdering = Ordering.Tuple3(using
          platformIO.pathOrdering,
          Ordering[PackageName],
          Ordering.String
        )
        val sortedDepInfo =
          depinfo.sortBy { case (path, pn, fk, _) => (path, pn, fk.name) }(using
            tupleOrdering
          )

        style match {
          case GraphOutput.Json =>
            def toJson(
                dep: (Path, PackageName, FileKind, List[PackageName])
            ): Json =
              Json.JObject(
                ("path", Json.JString(platformIO.pathToString(dep._1))) ::
                  ("package", Json.JString(dep._2.asString)) ::
                  ("kind", Json.JString(dep._3.name)) ::
                  (
                    "dependsOn",
                    Json.JArray(
                      dep._4.map(pn => Json.JString(pn.asString)).toVector
                    )
                  ) ::
                  Nil
              )

            val asJson = Json.JArray(
              sortedDepInfo
                .map(toJson)
                .toVector
            )

            writeOut(asJson.toDoc, output).as(ExitCode.Success)
          case GraphOutput.Dot =>
            def shapeOf(fk: FileKind): String =
              fk match {
                case FileKind.Iface  => "diamond"
                case FileKind.Pack   => "box"
                case FileKind.Source => "circle"
              }

            type Ident = String
            def makeNode(
                idx: Int,
                dep: (Path, PackageName, FileKind, List[PackageName])
            ): (Ident, String) = {
              // C [shape=box, fillcolor=lightgrey, label="Node C"];
              val ident = s"N$idx"
              val decl =
                s"$ident [shape=${shapeOf(dep._3)}, label=\"${dep._2.asString}\"];"
              (ident, decl)
            }
            def makeMissing(idx: Int, pack: PackageName): (Ident, String) = {
              // C [shape=box, fillcolor=lightgrey, label="Node C"];
              val ident = s"N$idx"
              val decl = s"$ident [shape=octogon, label=\"${pack.asString}\"];"
              (ident, decl)
            }

            val knownPacks = sortedDepInfo.map(_._2).toSet
            val allPacks =
              sortedDepInfo.flatMap(dep => dep._2 :: dep._4).distinct.sorted
            val unknownPacks = allPacks.filterNot(knownPacks)
            type NodeMap = Map[PackageName, NonEmptyList[
              (Int, Option[FileKind], String, String)
            ]]
            val depinfoSize = sortedDepInfo.size
            val nodes: NodeMap =
              (sortedDepInfo.zipWithIndex.map { case (dep, idx) =>
                val (ident, nstr) = makeNode(idx, dep)
                (dep._2, (idx, Some(dep._3), ident, nstr))
              } ::: unknownPacks.mapWithIndex { (pn, idx0) =>
                val idx = depinfoSize + idx0
                val (ident, nstr) = makeMissing(idx, pn)
                (pn, (idx, None, ident, nstr))
              })
                .groupByNel(_._1)
                .map { case (k, v) =>
                  (k, v.map(_._2))
                }

            // now NodeMap has everything
            def makeEdge(
                src: PackageName,
                k: FileKind,
                dst: PackageName,
                nm: NodeMap
            ): String = {
              implicit val orderKind: cats.Order[Option[FileKind]] =
                new cats.Order[Option[FileKind]] {
                  def compare(a: Option[FileKind], b: Option[FileKind]) =
                    (a, b) match {
                      case (None, None)                                   => 0
                      case (Some(_), None)                                => -1
                      case (None, Some(_))                                => 1
                      case (Some(FileKind.Iface), Some(FileKind.Iface))   => 0
                      case (Some(FileKind.Iface), Some(_))                => -1
                      case (Some(FileKind.Pack), Some(FileKind.Iface))    => 1
                      case (Some(FileKind.Pack), Some(FileKind.Pack))     => 0
                      case (Some(FileKind.Pack), Some(FileKind.Source))   => -1
                      case (Some(FileKind.Source), Some(FileKind.Source)) => 0
                      case (Some(FileKind.Source), Some(_))               => 1
                    }
                }

              val srcNode = nm(src).find { case (_, sk, _, _) =>
                sk == Some(k)
              }.get
              val dstNode = nm(dst).sortBy(rec => (rec._2, rec._1)).head
              s"${srcNode._3} -> ${dstNode._3};"
            }

            val header = Doc.text("digraph G {")
            val allNodes: List[Doc] = nodes.iterator
              .flatMap { case (_, ns) =>
                ns.map(rec => (rec._1, Doc.text(rec._4))).toList
              }
              .toList
              .sortBy(_._1)
              .map(_._2)
            val nodesDoc = Doc.intercalate(Doc.hardLine, allNodes)
            val edges: List[Doc] =
              sortedDepInfo.flatMap { case (_, pn, k, deps) =>
                deps.map { dep =>
                  Doc.text(makeEdge(pn, k, dep, nodes))
                }
              }
            val edgesDoc = Doc.intercalate(Doc.hardLine, edges)

            val fullDoc =
              header + (Doc.hardLine + nodesDoc + Doc.hardLine + edgesDoc)
                .nested(2) +
                Doc.hardLine + Doc.char('}')

            writeOut(fullDoc, output).as(ExitCode.Success)
        }

      case Output.Basic(doc, out) =>
        writeOut(doc, out).as(ExitCode.Success)

      case Output.AtomicDoc(doc, out) =>
        writeDocAtomic(out, doc).as(ExitCode.Success)

      case Output.Library(lib, path) =>
        writeLibrary(lib, path).as(ExitCode.Success)
      case Output.Many(items) =>
        items.foldM[F, ExitCode](ExitCode.Success) {
          case (code, item) if code.toInt == 0 => item.report(platformIO)
          case (err, _)                        => moduleIOMonad.pure(err)
        }
    }
  }
}
object Output {
  enum ShowIr(val cliName: String) derives CanEqual {
    case TypedExpr extends ShowIr("typedexpr")
    case Matchless extends ShowIr("matchless")
  }
  object ShowIr {
    def fromCliName(name: String): Option[ShowIr] =
      values.find(_.cliName == name)
  }

  sealed trait ShowValue {
    def ir: ShowIr
    def typedPasses: List[CompileOptions.TypedPass]
    def packageNamesOnly: Boolean
  }
  object ShowValue {
    final case class Typed(
        packages: List[Package.Typed[Any]],
        interfaces: List[Package.Interface],
        typedPasses: List[CompileOptions.TypedPass],
        packageNamesOnly: Boolean
    ) extends ShowValue {
      val ir: ShowIr = ShowIr.TypedExpr
    }

    // Packages with different scope types can share a report. Keep the codec
    // and the corresponding scope equality together across that boundary.
    final case class MatchlessPackage[A](
        name: PackageName,
        imports: List[Import[
          Package.Interface,
          NonEmptyList[Referant[Kind.Arg]]
        ]],
        exportedValues: List[Identifier],
        externals: List[Identifier.Bindable],
        defs: List[(Identifier.Bindable, Expr[A])]
    )(using origin: MatchlessEdn.Origin[A], val originEq: cats.Eq[A]) {
      val exprCodec = MatchlessEdn.exprCodec[A]
    }

    final case class Matchless(
        packages: List[MatchlessPackage[?]],
        typedPasses: List[CompileOptions.TypedPass],
        matchlessPasses: List[Pass],
        packageNamesOnly: Boolean
    ) extends ShowValue {
      val ir: ShowIr = ShowIr.Matchless
    }
  }

  case class TestOutput(
      tests: List[(PackageName, Option[Eval[Test]])],
      colorize: Colorize,
      quiet: Boolean
  ) extends Output[Nothing]

  case class EvaluationResult(
      value: Eval[Value],
      tpe: rankn.Type,
      doc: Eval[Doc]
  ) extends Output[Nothing]

  case class RunMainResult(
      run: Eval[PredefImpl.ProgRunResult]
  ) extends Output[Nothing]

  case class JsonOutput[Path](json: Json, output: Option[Path])
      extends Output[Path]

  /** Publish fully serialized immutable bytes through one output transaction.
    */
  case class AtomicFileSet[Path](files: List[(Path, Bytes)])
      extends Output[Path]

  final case class PackageGroup[Path](
      group: CompilerApi.CompiledGroup[Path],
      implementation: Path,
      signature: Path
  ) extends Output[Path]

  case class CompileOut[Path](
      packList: List[Package.Compiled],
      ifout: Option[Path],
      output: Option[Path]
  ) extends Output[Path]

  case class TranspileOut[Path](outs: List[(Path, Doc)]) extends Output[Path]

  case class ShowOutput[Path](
      show: ShowValue,
      output: Option[Path]
  ) extends Output[Path]

  case class DepsOutput[Path](
      depinfo: List[(Path, PackageName, FileKind, List[PackageName])],
      output: Option[Path],
      style: GraphOutput
  ) extends Output[Path]

  case class Basic[Path](toDoc: Doc, output: Option[Path]) extends Output[Path]
  case class AtomicDoc[Path](toDoc: Doc, output: Path) extends Output[Path]
  case class Library[Path](lib: proto.Library, output: Path)
      extends Output[Path]

  case class Many[Path](outputs: Chain[Output[Path]]) extends Output[Path]

  private[bosatsu] def mainRunResult(
      run: PredefImpl.ProgRunResult
  ): (ExitCode, Option[Doc]) = {
    def asExitCode(value: Value): Either[String, ExitCode] =
      value match {
        case Value.ExternalValue(BInt(i)) =>
          Right(ExitCode.fromInt(i.toBigInteger.intValue))
        case other =>
          Left(
            s"expected Main to return an Int exit code, found: ${other.show}"
          )
      }

    run.result match {
      case Left(err) =>
        (
          ExitCode.Error,
          Some(Doc.text(s"Main program raised an uncaught error: ${err.show}"))
        )
      case Right(value) =>
        asExitCode(value) match {
          case Right(code) => (code, None)
          case Left(msg)   => (ExitCode.Error, Some(Doc.text(msg)))
        }
    }
  }

  def many[Path](outs: Output[Path]*): Output[Path] =
    Many(Chain.fromSeq(outs))
}
