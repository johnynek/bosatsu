package dev.bosatsu.codegen

import dev.bosatsu.matchless.{
  LocalPassOptions,
  FromTypedExpr,
  GlobalInlining
}
import cats.{Order, Show}
import cats.data.NonEmptyList
import dev.bosatsu.{
  Identifier,
  Package,
  PackageName,
  PackageMap,
  Par
}
import dev.bosatsu.graph.Dag
import scala.collection.immutable.{SortedMap, SortedSet}

import cats.syntax.all._

trait CompilationSource[A] { self =>
  type ScopeKey
  def namespace(a: A): CompilationNamespace[ScopeKey]
}

object CompilationSource {

  def apply[A](implicit cs: CompilationSource[A]): CompilationSource[A] {
    type ScopeKey = cs.ScopeKey
  } = cs

  def namespace[A, S](a: A)(implicit
      cs: CompilationSource[A] { type ScopeKey = S }
  ): CompilationNamespace[S] =
    cs.namespace(a)

  // tool check omits the built-in Predef. With only --include there is no
  // source type check to restore it. Respect explicit Predef providers, even
  // an interface without an implementation when inspecting IR.
  def matchlessFiles[A](
      packs: PackageMap.Typed[A],
      interfaces: List[Package.Interface],
      roots: List[PackageName]
  )(implicit ec: Par.EC): CompilationNamespace[Unit] = {
    val available =
      if (packs.toMap.contains(PackageName.PredefName) || interfaces.exists(_.name.isPredef))
        PackageMap.toAnyTyped(packs)
      else PackageMap.toAnyTyped(packs) + PackageMap.predefCompiled

    // Matchless assigns fresh locals per package. Keep all lets in each
    // selected package, but skip lowering unrelated packages altogether.
    val needed = Dag.transitiveSet(roots.distinct) { pn =>
      available.toMap.get(pn).toList.flatMap(_.allImportPacks)
    }
    namespace(PackageMap(available.toMap.filter { case (pn, _) => needed(pn) }))
  }

  implicit def packageMapSrc[A](implicit
      ec: Par.EC
  ): CompilationSource[PackageMap.Typed[A]] { type ScopeKey = Unit } =
    new CompilationSource[PackageMap.Typed[A]] { self =>
      type ScopeKey = Unit

      def namespace(pm: PackageMap.Typed[A]): CompilationNamespace[Unit] =
        namespace(pm, None)

      private def namespace(
          pm: PackageMap.Typed[A],
          emissionRoots: Option[Set[(PackageName, Identifier)]]
      ): CompilationNamespace[Unit] =
        new CompilationNamespace[Unit] {
          implicit val keyOrder: Ordering[ScopeKey] = new Ordering[Unit] {
            def compare(x: Unit, y: Unit): Int = 0
          }
          given Order[ScopeKey] = Order.fromOrdering(using keyOrder)
          val keyShow: Show[ScopeKey] = Show.show(_ => "root")

          def identOf(k: Unit, pn: PackageName): NonEmptyList[String] = pn.parts
          def depFor(src: Unit, pn: PackageName): Unit = ()
          def rootKey: Unit = ()

          override lazy val bundleSource = Some(
            CompilationNamespace.BundleSource[Unit](SortedMap(() -> pm), _ => Nil)
          )

          lazy val topoSort = pm.topoSort.map(p => ((), p))

          def compiledWithMatchlessOptions(
              localPassOptions: LocalPassOptions,
              enableGlobalInlining: Boolean
          ): SortedMap[ScopeKey, FromTypedExpr.Compiled[ScopeKey]] = {
            val raw = FromTypedExpr.compileRaw((), pm)
            if (enableGlobalInlining)
              GlobalInlining.optimize(
                SortedMap(() -> raw),
                topoSort,
                depFor,
                localPassOptions
              )
            else
              SortedMap(() -> FromTypedExpr.cleanup(raw, localPassOptions))
          }

          lazy val compiled = compileForEmission(emissionRoots)

          val entryPackages = PackageMap.toAnyTyped(pm)

          lazy val externals: Either[
            Package.UnknownExternals,
            CompilationNamespace.TypedExternals[ScopeKey]
          ] =
            pm.allExternals.map(typed => SortedMap(() -> typed))

          def treeShake(
              roots: Set[(PackageName, Identifier)]
          ): CompilationNamespace[Unit] =
            self.namespace(PackageMap.treeShake(pm, roots), Some(roots))

          def rootPackages: SortedSet[PackageName] = pm.toMap.keySet
        }
    }
}
