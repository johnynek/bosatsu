package dev.bosatsu.matchless

import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.PackageName
import dev.bosatsu.graph.Dag
import scala.collection.immutable.{SortedMap, SortedSet}

private[bosatsu] object TreeShake {
  // Keep the leaves as well as definitions for consumers that link externals.
  def reachable[K](
      compiled: SortedMap[K, FromTypedExpr.Compiled[K]],
      roots: List[(K, PackageName, Bindable)],
      depFor: (K, PackageName) => K
  ): SortedSet[(K, PackageName, Bindable)] = {
    given Ordering[K] = compiled.ordering
    type Ref = (K, PackageName, Bindable)
    val byName = compiled.transform { (_, packages) =>
      packages.transform((_, lets) => lets.toMap)
    }

    // Only inspect reachable bodies. Externals are leaves without a body.
    Dag.transitiveSet(roots) { case (scope, pack, name) =>
      byName.get(scope).flatMap(_.get(pack)).flatMap(_.get(name)) match {
        case None => Nil
        case Some(expr) =>
          ExprTraversal.foldNodes(expr, SortedSet.empty[Ref]) {
            // Inlining can move a reference across library versions. Its
            // origin still selects the provider, even if its caller cannot.
            case (deps, Global(from, pn, binding)) =>
              deps + ((depFor(from, pn), pn, binding))
            case (deps, _) => deps
          }
      }
    }
  }

  def apply[K](
      compiled: SortedMap[K, FromTypedExpr.Compiled[K]],
      roots: List[(K, PackageName, Bindable)],
      depFor: (K, PackageName) => K
  ): SortedMap[K, FromTypedExpr.Compiled[K]] = {
    val keep = reachable(compiled, roots, depFor)
    compiled.transform { (scope, packages) =>
      packages.transform { (pack, lets) =>
        lets.filter { case (name, _) => keep((scope, pack, name)) }
      }
    }
  }
}
