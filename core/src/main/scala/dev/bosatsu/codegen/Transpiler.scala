package dev.bosatsu.codegen

import com.monovore.decline.{Argument, Opts}
import dev.bosatsu.{EntryPoints, PackageMap, PackageName, Par, PlatformIO}
import org.typelevel.paiges.Doc
import scala.annotation.unused

trait Transpiler {
  type Args[F[_], P]

  // this gives the argument for reading files into strings
  // this is a bit limited, but good enough for now
  def opts[F[_], P](plat: PlatformIO[F, P]): Opts[F[Transpiler.Optioned[F, P]]]

  def entryPoints[F[_], P](args: Args[F, P]): EntryPoints

  // return paths to be resolved against the base output path
  def renderAll[F[_], P, S](
      ns: CompilationNamespace[S],
      args: Args[F, P]
  )(implicit ec: Par.EC): F[List[(P, Doc)]]

  // A flat file namespace includes dependencies. Keep the explicit inputs
  // available to backends that discover entry points, as tool test does.
  private[codegen] def renderFiles[F[_], P, A](
      packs: PackageMap.Typed[A],
      @unused inputs: List[(P, PackageName)],
      args: Args[F, P]
  )(implicit ec: Par.EC): F[List[(P, Doc)]] =
    renderAll(packs, args)

  final def renderAll[F[_], P, S](
      ns: S,
      args: Args[F, P]
  )(implicit ec: Par.EC, cs: CompilationSource[S]): F[List[(P, Doc)]] =
    renderAll(cs.namespace(ns), args)
}

object Transpiler {
  def outDir[P: Argument]: Opts[P] =
    Opts.option[P](
      "outdir",
      help = "directory to write all output into"
    )

  def optioned[F[_], P](t: Transpiler)(argsP: t.Args[F, P]): Optioned[F, P] =
    new Optioned[F, P] {
      val transpiler: t.type = t
      val args = argsP
    }

  sealed abstract class Optioned[F[_], P] { self =>
    val transpiler: Transpiler
    def args: transpiler.Args[F, P]
    final def entryPoints: EntryPoints = transpiler.entryPoints(args)
    final def renderFiles[A](
        packs: PackageMap.Typed[A],
        inputs: List[(P, PackageName)]
    )(implicit ec: Par.EC): F[List[(P, Doc)]] =
      transpiler.renderFiles(packs, inputs, args)

    final def renderAll[S](
        ns: S
    )(implicit ec: Par.EC, cs: CompilationSource[S]): F[List[(P, Doc)]] =
      transpiler.renderAll(cs.namespace(ns), args)
  }
}
