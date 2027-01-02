package dev.bosatsu.codegen.python

import cats.data.NonEmptyList
import cats.implicits.catsKernelOrderingForOrder
import com.monovore.decline.{Argument, Opts}
import dev.bosatsu.CollectionUtils.listToUnique
import dev.bosatsu.codegen.{CompilationNamespace, Transpiler}
import dev.bosatsu.tool.{CliException, ExitCode}
import dev.bosatsu.{EntryPoints, Par, Parser, PlatformIO}
import dev.bosatsu.rankn.Type
import org.typelevel.paiges.Doc
import scala.util.Try

import cats.syntax.all._

case object PythonTranspiler extends Transpiler {
  case class Arguments[F[_], P](
      externals: List[P],
      evaluators: List[(Type, (PythonGen.Module, Code.Ident))],
      outDir: P,
      platformIO: PlatformIO[F, P]
  )

  def entryPoints[F[_], P](args: Arguments[F, P]): EntryPoints =
    EntryPoints(None, args.evaluators.map(_._1))

  type Args[F[_], P] = Arguments[F, P]

  // this gives the argument for reading files into strings
  // this is a bit limited, but good enough for now
  def opts[F[_], P](
      platformIO: PlatformIO[F, P]
  ): Opts[F[Transpiler.Optioned[F, P]]] =
    Opts.subcommand("python", "generate python code") {
      implicit val impPathArg: Argument[P] = platformIO.pathArg
      (
        Opts
          .options[P](
            "externals",
            help =
              "external descriptors the transpiler uses to rewrite external defs"
          )
          .orEmpty,
        Opts
          .options[P](
            "evaluators",
            help = "evaluators which run values of certain types"
          )
          .orEmpty,
        Transpiler.outDir
      )
        .mapN { (externals, files, outDir) =>
          import platformIO.moduleIOMonad
          files.traverse(platformIO.readUtf8).flatMap { texts =>
            moduleIOMonad.fromTry(Try {
              val entries = texts.flatMap(Parser.unsafeParse(PythonGen.evaluatorParser, _))
              Transpiler.optioned(this)(Arguments(externals, entries, outDir, platformIO))
            })
          }
        }
    }

  def renderAll[F[_], P, S](
      ns: CompilationNamespace[S],
      args: Args[F, P]
  )(implicit ec: Par.EC): F[List[(P, Doc)]] = {

    import args.platformIO._

    val declaredExternals = moduleIOMonad.fromEither(
      ns.externals.leftMap(unknown => CliException.Basic(unknown.message, ExitCode.Error))
    )
    (args.externals.traverse(readUtf8), declaredExternals).flatMapN { (externals, allExternals) =>
      moduleIOMonad.fromTry(Try {
        val parsedExt =
          externals.map(Parser.unsafeParse(PythonGen.externalParser, _))

        val extMap = listToUnique(
          parsedExt.flatten,
          "expected each package/name to map to just one file"
        )(
          { case (p, b, _, _) => (p, b) },
          { case (_, _, m, f) => (m, f) }
        ).get

        val exts = extMap.keySet
        val intrinsic = PythonGen.intrinsicValues

        val missingExternals =
          allExternals.iterator.flatMap { case (_, pmap) =>
            pmap.iterator.flatMap { case (p, names) =>
              val missing = names.filterNot { case (n, _) =>
                exts((p, n)) || intrinsic.get(p).exists(_(n))
              }

              if (missing.isEmpty) Nil
              else (p, missing.sorted) :: Nil
            }
          }.toList

        if (missingExternals.isEmpty) {
          // PythonGen emits a unittest only for successfully selected tests.
          // Reject discovery errors before starting any module generation.
          ns.testEntries.toList.sortBy(_._1).foreach {
            case (_, Left(error)) => throw CliException.Basic(error.message)
            case (_, Right(_))    => ()
          }
          val entries = entryPoints(args).mainTypes
          ns.entryScope.validate(entries).fold(msg => throw CliException.Basic(msg), identity)
          val typeEvalMap = listToUnique(
            args.evaluators,
            "expected each type to have to just one evaluator"
          )(t => t._1, t => t._2).get

          val evalMap =
            ns.mainValues(entries)
              .view
              .mapValues { case (b, t) =>
                val (m, i) = typeEvalMap(t)
                (b, m, i)
              }
              .toMap

          def toPath(ns: NonEmptyList[String]): P =
            resolve(args.outDir, ns.toList)

          val docs = PythonGen
            .renderAll(ns, extMap, evalMap)
            .iterator
            .flatMap { case (_, packs) =>
              packs.iterator.map { case (_, (path, doc)) =>
                (path.map(_.name), doc)
              }
            }
            .toList

          // python also needs empty __init__.py files in every package directory
          def prefixes[A](
              paths: List[(NonEmptyList[String], A)]
          ): List[(P, Doc)] = {
            val existing = paths.iterator.map(_._1).toSet
            val initPaths = paths.iterator.flatMap { case (path, _) =>
              val parts = path.toList
              (1 until parts.length).iterator.map { i =>
                NonEmptyList.ofInitLast(parts.take(i), "__init__.py")
              }
            }.toSet

            (initPaths -- existing).toList.sorted.map(p =>
              (toPath(p), Doc.empty)
            )
          }

          prefixes(docs) ::: docs.map { case (p, d) => (toPath(p), d) }
        } else {
          // we need to render this nicer
          val missingDoc =
            missingExternals
              .sortBy(_._1)
              .map { case (p, names) =>
                (Doc.text("package") + Doc.lineOrSpace + Doc.text(
                  p.asString
                ) + Doc.lineOrSpace +
                  Doc.char('[') +
                  Doc.intercalate(
                    Doc.comma + Doc.lineOrSpace,
                    names.map { case (b, _) => Doc.text(b.sourceCodeRepr) }
                  ) + Doc.char(']')).nested(4)
              }

          val message = Doc.text(
            "Missing external values:"
          ) + (Doc.line + Doc.intercalate(Doc.line, missingDoc)).nested(4)

          // The packages are well typed; what is missing is something the
          // caller gives, so this is the command's error to report.
          throw CliException.Basic(message.renderTrim(80), ExitCode.Error)
        }
      })
    }
  }
}
