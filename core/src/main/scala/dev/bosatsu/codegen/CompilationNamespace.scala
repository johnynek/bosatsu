package dev.bosatsu.codegen

import dev.bosatsu.matchless.{FromTypedExpr, LocalPassOptions, MatchlessEdn, Name, TreeShake}
import cats.Show
import cats.data.NonEmptyList
import dev.bosatsu.{EntryPoints, Identifier, Package, PackageMap, PackageName}
import dev.bosatsu.rankn.Type
import dev.bosatsu.graph.Toposort
import scala.collection.immutable.{SortedMap, SortedSet}

object CompilationNamespace {
  // Only namespaces with a portable encoding for their scope keys can
  // produce a self-contained bundle. Keep the original metadata for show.
  final case class BundleSource[K](
      packages: SortedMap[K, PackageMap.Typed[Any]],
      dependencies: K => List[K]
  )(using val origin: MatchlessEdn.Origin[K])

  // the external definitions of each package, by the scope it is in
  type TypedExternals[K] =
    SortedMap[K, Map[PackageName, List[(Identifier.Bindable, Type)]]]
}

trait CompilationNamespace[K] {
  def bundleSource: Option[CompilationNamespace.BundleSource[K]] = None

  implicit def keyOrder: Ordering[K]
  def keyShow: Show[K]

  def identOf(k: K, pn: PackageName): NonEmptyList[String]
  def depFor(src: K, pn: PackageName): K
  def rootKey: K

  def isRoot(k: K): Boolean = keyOrder.equiv(k, rootKey)

  def globalIdent(k: K, pn: PackageName): NonEmptyList[String] =
    identOf(depFor(k, pn), pn)

  def topoSort: Toposort.Result[(K, PackageName)]
  def compiled: SortedMap[K, FromTypedExpr.Compiled[K]]
  def compiledWithMatchlessOptions(
      localPassOptions: LocalPassOptions,
      enableGlobalInlining: Boolean
  ): SortedMap[K, FromTypedExpr.Compiled[K]]

  // Inlining and cleanup can remove the last use of a binding that survived
  // the typed pass. Filter only the emission graph, leaving IR inspection
  // at the requested pass settings. None means emit all definitions.
  protected final def compileForEmission(
      roots: Option[Set[(PackageName, Identifier)]]
  ): SortedMap[K, FromTypedExpr.Compiled[K]] = {
    val optimized = compiledWithMatchlessOptions(
      LocalPassOptions.Default,
      enableGlobalInlining = true
    )
    roots match {
      case None => optimized
      case Some(entries) =>
        val scoped = entries.iterator.collect {
          case (pack, name: Identifier.Bindable) =>
            (depFor(rootKey, pack), pack, Name.fromBindable(name))
        }.toList
        TreeShake(optimized, scoped, depFor)
    }
  }

  def entryPackages: PackageMap.Typed[Any]
  protected def entryDependencies: List[Package.Interface] = Nil

  lazy val entryScope: EntryPoints.Scope =
    EntryPoints.forRoot(entryPackages, entryDependencies)

  def exportedValues(
      packageName: PackageName
  ): Option[Map[Identifier.Bindable, Type]] =
    entryPackages.toMap.get(packageName).map(p => Package.exportedValues(p.exports))
  def exportedValueType(
      packageName: PackageName,
      bindable: Identifier.Bindable
  ): Option[Type] =
    exportedValues(packageName).flatMap(_.get(bindable))
  lazy val testEntries = entryPackages.testEntries
  def testValues: Map[PackageName, Identifier.Bindable] =
    testEntries.collect {
      case (pn, Right(Package.TestEntry.PlainTest(bindable, _, _))) =>
        (pn, bindable)
    }
  def mainValues(entries: List[Type]): Map[PackageName, (Identifier.Bindable, Type)] =
    if (entries.isEmpty) Map.empty
    else entryPackages.toMap.iterator.flatMap { case (pn, pack) =>
      if (pn.isPredef) None else entryScope.main(pack, entries).map(pn -> _)
    }.toMap

  def externals
      : Either[Package.UnknownExternals, CompilationNamespace.TypedExternals[K]]
  def treeShake(roots: Set[(PackageName, Identifier)]): CompilationNamespace[K]

  def rootPackages: SortedSet[PackageName]
}
