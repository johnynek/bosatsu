package dev.bosatsu.tool_command

import cats.syntax.all.*
import com.monovore.decline.Opts
import dev.bosatsu.{Identifier, PackageName, PlatformIO}
import dev.bosatsu.codegen.MatchlessTranspiler
import dev.bosatsu.library.LibraryIdentity
import dev.bosatsu.tool.{BundleFile, MainIdentifier, MixedCompilationSource, Output}

private[bosatsu] object EmitBundleCommand {
  def opts[F[_], P](platform: PlatformIO[F, P]): Opts[F[Output[P]]] = {
    import InspectLibraryCommand.given
    import MainIdentifier.argument
    import platform.{moduleIOMonad, pathArg, showPath}

    val named = Opts.options[(PackageName, Option[Identifier.Bindable])](
      "main", "Package::binding to include as a main"
    ).orEmpty.mapValidated { mains =>
      Either.cond(mains.forall(_._2.nonEmpty), mains, "expected --main Package::binding").toValidatedNel
    }

    Opts.subcommand("emit-bundle", "write a Matchless bundle from declared compiled implementations") {
      (
        ImplementationGraph.opts(platform),
        Opts.options[P]("root-bundle", "compiled implementation group to scan for tests and mains").orEmpty,
        Opts.options[LibraryIdentity]("root-library", "NAME@VERSION exporting named mains").orEmpty,
        named,
        MatchlessTranspiler.types,
        BundleFile.fileType,
        Opts.option[P]("out", "declared Matchless bundle output", "o")
      ).mapN { (graph, bundles, libraries, mains, entries, format, out) =>
        platform.withEC {
          val args = MatchlessTranspiler.Arguments(mains, entries, format, out, platform)
          for {
            data <- graph.load(platform, Nil, out, verifyCoreSources = false)
            (loaded, _) = data
            inputs <- moduleIOMonad.fromEither(MixedCompilationSource.bundleInputs(loaded, bundles, libraries))
            (ns, roots) = inputs
            files <- MatchlessTranspiler.renderRoots(ns, args, roots)
          } yield Output.TranspileOut(files)
        }
      }
    }
  }
}
