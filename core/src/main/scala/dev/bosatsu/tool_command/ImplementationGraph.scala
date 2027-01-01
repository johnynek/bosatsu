package dev.bosatsu.tool_command

import cats.syntax.all.*
import com.monovore.decline.Opts
import dev.bosatsu.PlatformIO
import dev.bosatsu.tool.{InterfaceLabels, LocalRuntime, LocalRuntimeManifest}
import scala.collection.immutable.SortedMap

/** Non-native composition actions read the same checked implementation
  * graph and must protect all of its inputs from output aliasing.
  */
private[tool_command] final case class ImplementationGraph[P](
    file: P,
    labelsFile: Option[P]
) {
  def load[F[_]](
      platform: PlatformIO[F, P],
      inputs: List[P],
      out: P,
      verifyCoreSources: Boolean
  ): F[(LocalRuntime.LoadedMixed[P], SortedMap[P, String])] = {
    import platform.{moduleIOMonad, pathOrdering}
    for {
      manifest <- LocalRuntimeManifest.readForEvaluation(platform, file)
      labels <- labelsFile.traverse(
        InterfaceLabels.readImplementations(platform, _, manifest.packages)
      ).map(_.getOrElse(SortedMap.empty[P, String]))
      loaded <- LocalRuntime.loadMixed(platform, manifest, labels, verifyCoreSources)
      declared = (file :: labelsFile.toList) ::: inputs ::: loaded.checked.declaredInputs.toList
      _ <- OutputPathChecks.checkOutputFiles(platform, declared, out :: Nil)
    } yield (loaded, labels)
  }
}

private[tool_command] object ImplementationGraph {
  def opts[F[_], P](platform: PlatformIO[F, P]): Opts[ImplementationGraph[P]] = {
    import platform.pathArg
    (
      Opts.option[P]("manifest", "declared implementation graph"),
      Opts.option[P]("implementation-labels", "bundle label attribution JSON").orNone
    ).mapN(ImplementationGraph(_, _))
  }
}
