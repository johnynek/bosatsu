package dev.bosatsu.tool

import cats.MonadThrow
import cats.syntax.all._
import dev.bosatsu.{PackageName, PlatformIO}
import dev.bosatsu.Json
import dev.bosatsu.tool.PackageBindings.{ScopeMap, Scope as BindingScope}
import scala.collection.immutable.SortedSet
import scala.collection.mutable

/** Structural manifests describe local groups in the loose implementation
  * scope. Imported libraries stay in their verified versioned scopes; treating
  * their private contents as loose groups would reject legal compositions.
  */
private[bosatsu] object GroupGraph {
  final case class Member(
      source: String,
      packageName: PackageName,
      exposes: Option[List[PackageName]]
  )
  final case class Edge[P](label: String, manifest: P)
  final case class Node[P](
      label: String,
      members: List[Member],
      deps: List[Edge[P]]
  )

  final case class LocalGroup[P](file: P, node: Node[P])

  enum View derives CanEqual {
    case Topology, DirectMembers
    private[GroupGraph] lazy val reader = nodeReader(this)
  }

  enum Scope(val depView: View) derives CanEqual {
    case Local extends Scope(View.DirectMembers)
    case Transitive extends Scope(View.Topology)
  }

  private given Json.Reader[Member] = BuildManifest.obj("group member") { from =>
    for {
      _ <- BuildManifest.onlyFields(
        from,
        "group member",
        Set("source", "package", "exposes")
      )
      source <- from.field[String]("source")(using BuildManifest.nonEmpty)
      packageName <- from.field[PackageName]("package")
      exposes <- from.optional[List[PackageName]]("exposes")(using
        Json.Reader.listReader(using summon[Json.Reader[PackageName]])
      )
    } yield Member(source, packageName, exposes)
  }

  private given Json.Reader[Edge[String]] =
    BuildManifest.obj("group dependency") { from =>
      for {
        _ <- BuildManifest.onlyFields(
          from,
          "group dependency",
          Set("label", "manifest")
        )
        label <- from.field[String]("label")(using BuildManifest.nonEmpty)
        manifest <- from.field[String]("manifest")(using BuildManifest.nonEmpty)
      } yield Edge(label, manifest)
    }

  private val nodeFields: Set[String] =
    Set("schema_version", "kind", "label", "members")

  private def nodeReader(view: View): Json.Reader[Node[String]] =
    BuildManifest.obj("group node") { from =>
      for {
        _ <- BuildManifest.version1(from)
        kind <- from.field[String]("kind")
        _ <- Either.cond(
          kind == "group" || (view == View.DirectMembers && kind == "group-members"),
          (),
          (
            s"unsupported graph node kind '$kind' for $view",
            from.j,
            from.path.key("kind")
          )
        )
        // A group-members summary deliberately has no dependency edges.
        _ <- BuildManifest.onlyFields(
          from,
          "group node",
          if (kind == "group") nodeFields + "deps" else nodeFields
        )
        label <- from.field[String]("label")(using BuildManifest.nonEmpty)
        members <- from.field[List[Member]]("members")
        _ <- Either.cond(
          members.nonEmpty,
          (),
          (
            "expected at least one group member",
            from.j,
            from.path.key("members")
          )
        )
        // Local checks stop at the direct groups. Only the full topology may
        // justify traversing an edge or certifying that a group is a leaf.
        deps <-
          if (kind == "group-members") Right(Nil)
          else from.field[List[Edge[String]]]("deps")
      } yield Node(label, members, deps)
    }

  def readNode[F[_], P](
      platform: PlatformIO[F, P],
      file: P,
      view: View
  ): F[Node[P]] = {
    import platform.{moduleIOMonad, showPath}
    BuildManifest.read(platform, file, view.reader).flatMap { node =>
      moduleIOMonad.fromEither(
        node.deps
          .traverse { edge =>
            platform
              .path(edge.manifest)
              .toEither
              .bimap(
                errs =>
                  CliException.Basic(
                    show"invalid dependency path in $file for ${edge.label}: ${errs.toList.mkString(", ")}"
                  ),
                path => Edge(edge.label, path)
              )
          }
          .map(Node(node.label, node.members, _))
      )
    }
  }

  private type Route = List[String]

  private def display(route: Route): String =
    route.reverseIterator.mkString(" -> ")

  final private case class Claim(member: Member, route: Route) {
    def describe: String =
      s"${display(route)} (${member.source}, ${member.packageName.asString})"
  }

  sealed private trait Work[P]
  final private case class Visit[P](edge: Edge[P], parents: Route)
      extends Work[P]
  final private case class Leave[P](file: P) extends Work[P]

  /** Each read is authorized by the command's explicit input list. Edge paths
    * use the same request-relative coordinate system as those arguments. A
    * local action opens the root and its immediate dependencies. A full action
    * opens each reachable manifest once even if many paths lead to it.
    */
  private def validateLocalGraph[F[_], P: Ordering](
      root: P,
      declared: Iterable[P],
      scope: Scope,
      showFile: P => String
  )(
      read: (P, View) => F[Node[P]]
  )(using F: MonadThrow[F]): F[List[LocalGroup[P]]] =
    read(root, View.Topology).flatMap { rootNode =>
      // All mutable state belongs to this execution of the effect. Routes
      // share tails: only render the two full paths when reporting a conflict.
      val allowed = SortedSet.from(declared) + root
      val files = mutable.TreeMap.empty[P, String]
      val labels = mutable.Map.empty[String, (P, Route)]
      val active = mutable.TreeSet.empty[P]
      val sources = mutable.Map.empty[String, Claim]
      val packages = mutable.Map.empty[PackageName, Claim]
      val localGroups = mutable.ListBuffer.empty[LocalGroup[P]]

      def enter(
          file: P,
          node: Node[P],
          parents: Route,
          rest: List[Work[P]]
      ): List[Work[P]] = {
        val route = node.label :: parents
        labels.get(node.label).foreach { case (previous, first) =>
          throw CliException.Basic(
            s"group ${node.label} has two manifests: ${showFile(previous)} via ${display(first)} and " +
              s"${showFile(file)} via ${display(route)}"
          )
        }
        labels.update(node.label, (file, route))
        files.update(file, node.label)
        localGroups += LocalGroup(file, node)
        node.members.foreach { member =>
          if (member.packageName.isPredef)
            throw CliException.Basic(
              s"${display(route)} claims implicit Bosatsu/Predef in ${member.source}"
            )
          val claim = Claim(member, route)
          sources.get(member.source).foreach { prior =>
            throw CliException.Basic(
              s"duplicate source '${member.source}': ${prior.describe} and ${claim.describe}"
            )
          }
          packages.get(member.packageName).foreach { prior =>
            throw CliException.Basic(
              s"duplicate package ${member.packageName.asString}: ${prior.describe} and ${claim.describe}"
            )
          }
          sources.update(member.source, claim)
          packages.update(member.packageName, claim)
        }
        if (parents.isEmpty || scope == Scope.Transitive) {
          active += file
          node.deps.map(Visit(_, route)) ::: Leave(file) :: rest
        } else rest
      }

      def requireLabel(
          expected: String,
          actual: String,
          file: P,
          parents: Route
      ): Unit =
        if (actual != expected)
          throw CliException.Basic(
            s"${display(expected :: parents)} expects group $expected at ${showFile(file)}, found $actual"
          )

      F.catchNonFatal(enter(root, rootNode, Nil, Nil)).flatMap { initial =>
        F.tailRecM[List[Work[P]], List[LocalGroup[P]]](initial) {
          case Nil =>
            if (allowed.size == files.size) F.pure(Right(localGroups.toList))
            else {
              val extra = allowed.iterator
                .filterNot(files.contains)
                .map(showFile)
                .toList
                .sorted
              F.raiseError(
                CliException
                  .Basic(s"unreachable node manifests: ${extra.mkString(", ")}")
              )
            }
          case Leave(file) :: rest =>
            val _ = active.remove(file)
            F.pure(Left(rest))
          case Visit(Edge(label, file), parents) :: rest =>
            files.get(file) match {
              case Some(actual) =>
                F.catchNonFatal {
                  requireLabel(label, actual, file, parents)
                  if (active(file))
                    throw CliException.Basic(
                      s"cyclic group dependency: ${display(label :: parents)}"
                    )
                  Left(rest)
                }
              case None if !allowed(file) =>
                F.raiseError(
                  CliException.Basic(
                    s"missing declared --node ${showFile(file)} for ${display(label :: parents)}"
                  )
                )
              case None =>
                read(file, scope.depView).flatMap { node =>
                  F.catchNonFatal {
                    requireLabel(label, node.label, file, parents)
                    Left(enter(file, node, parents, rest))
                  }
                }
            }
        }
      }
    }

  /** Check a local graph without exposing its collected topology to legacy
    * callers. Membership-only checks retain their existing bounded reads.
    */
  def validate[F[_], P: Ordering](
      root: P,
      declared: Iterable[P],
      scope: Scope,
      showFile: P => String
  )(read: (P, View) => F[Node[P]])(using F: MonadThrow[F]): F[Unit] =
    validateLocalGraph(root, declared, scope, showFile)(read).void

  private def validateMemberClosures[P](
      localGroups: List[LocalGroup[P]],
      checked: PackageBindings.CheckedScopeMap[P],
      memberExposures: Map[PackageName, Option[List[PackageName]]]
  ): Either[String, Unit] = {
    val requiredByMember = checked.scopeMap.dependencies.foldLeft(
      Map.empty[PackageName, Set[PackageName]]
    ) { (acc, dependency) =>
      dependency.from match {
        case BindingScope.Member(member) =>
          acc.updated(
            member,
            acc.getOrElse(member, Set.empty) + dependency.packageName
          )
        case _ => acc
      }
    }
    val requirements = checked.scopeMap.members.toList.map { member =>
      member -> requiredByMember.getOrElse(member, Set.empty)
    }
    val localPackages = localGroups.iterator
      .flatMap(
        _.node.members.iterator.map(_.packageName)
      )
      .toSet
    val closureRequirements = requirements.map { case (member, names) =>
      member -> names.toList
    }
    val requiredExposures = memberExposures.collect {
      case (member, Some(exposures)) => member -> exposures
    }
    for {
      // resolveMemberClosures follows checked public exposures and rejects
      // missing or conflicting owners without requiring a direct scope row.
      closures <- PackageBindings.resolveMemberClosures(
        closureRequirements,
        checked,
        memberExposures,
        builtinPredef = true,
        localPackages = localPackages,
        requiredExposures = requiredExposures
      )
      _ <- PackageBindings.validateDependencyCycles(
        closureRequirements,
        checked,
        closures
      )
    } yield ()
  }

  /** Validate a local topology together with the authenticated imported public
    * index selected for its members. Imported implementation edges are
    * authenticated by LibraryInspection but do not become type-visible without
    * a public exposure.
    */
  def validateMixed[F[_], P: Ordering](
      root: P,
      declared: Iterable[P],
      scope: Scope,
      scopeMap: ScopeMap[P],
      inspectedIndex: PackageBindings.PublicIndex,
      showFile: P => String,
      localInterfaces: List[PackageBindings.LocalInterface[P]]
  )(read: (P, View) => F[Node[P]])(using F: MonadThrow[F]): F[Unit] =
    validateLocalGraph(root, declared, scope, showFile)(read).flatMap {
      localGroups =>
        val rootMembers = localGroups.headOption.toList
          .flatMap(_.node.members.map(_.packageName))
          .sorted(using summon[Ordering[PackageName]])
        val declaredMembers = scopeMap.members.toList
        val memberMatch =
          rootMembers.lengthCompare(declaredMembers.length) == 0 &&
            rootMembers.zip(declaredMembers).forall { case (left, right) =>
              summon[Ordering[PackageName]].compare(left, right) == 0
            }
        if (!memberMatch)
          F.raiseError(
            CliException.Basic(
              "scope-map members do not match the root group membership"
            )
          )
        else
          val memberExposures = localGroups.iterator
            .flatMap(_.node.members.iterator)
            .map { member =>
              member.packageName -> member.exposes
            }
            .toMap
          F.fromEither(
            PackageBindings
              .validateDeclaredBindingsAgainstInspection(
                scopeMap,
                inspectedIndex,
                memberExposures,
                localInterfaces
              )
              .leftMap(CliException.Basic(_))
          ).flatMap { checked =>
            F.fromEither(
              validateMemberClosures(localGroups, checked, memberExposures)
                .leftMap(CliException.Basic(_))
            )
          }
    }
}
