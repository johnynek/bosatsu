package dev.bosatsu.codegen

import com.monovore.decline.{Argument, Opts}
import dev.bosatsu.{EntryPoints, Par}
import org.typelevel.paiges.Doc

trait Transpiler {
  type Args[F[_], P]

  def entryPoints[F[_], P](args: Args[F, P]): EntryPoints

  // return paths to be resolved against the base output path
  def renderAll[F[_], P, S](
      ns: CompilationNamespace[S],
      args: Args[F, P]
  )(implicit ec: Par.EC): F[List[(P, Doc)]]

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

    final def renderAll[S](
        ns: S
    )(implicit ec: Par.EC, cs: CompilationSource[S]): F[List[(P, Doc)]] =
      transpiler.renderAll(cs.namespace(ns), args)
  }
}
