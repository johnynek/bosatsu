package dev.bosatsu

import dev.bosatsu.graph.{CanPromise, Dag, Memoize, Paths, Toposort}
import cats.{Applicative, Foldable, Monad, Parallel, Show}
import cats.data.{
  Ior,
  IorT,
  NonEmptyChain,
  NonEmptyList,
  NonEmptyMap,
  Validated,
  ValidatedNel
}
import scala.collection.immutable.SortedMap
import scala.collection.mutable.ArrayDeque

import Identifier.Constructor
import IorMethods.IorExtension

import rankn.{DataRepr, TypeEnv}
import cats.implicits._
import dev.bosatsu.cache.{CompileCache, InferCache, InferPhases}
import dev.bosatsu.hashing.{Algo, HashValue}
import dev.bosatsu.tool.CliException
import scala.util.hashing.MurmurHash3

case class PackageMap[A, B, C, +D](
    toMap: SortedMap[PackageName, Package[A, B, C, D]]
) {
  def +[D1 >: D](pack: Package[A, B, C, D1]): PackageMap[A, B, C, D1] =
    PackageMap(toMap + (pack.name -> pack))

  def ++[D1 >: D](
      packs: Iterable[Package[A, B, C, D1]]
  ): PackageMap[A, B, C, D1] =
    packs.foldLeft(this: PackageMap[A, B, C, D1])(_ + _)

  def getDataRepr(implicit
      ev: Package[A, B, C, D] <:< Package.Typed[Any]
  ): (PackageName, Constructor) => Option[DataRepr] = { (pname, cons) =>
    toMap
      .get(pname)
      .flatMap { pack =>
        ev(pack).types
          .getConstructor(pname, cons)
          .map(_._1.dataRepr(cons))
      }
  }

  def allExternals(implicit
      ev: Package[A, B, C, D] <:< Package.Typed[Any]
  ): Map[PackageName, List[(Identifier.Bindable, rankn.Type)]] =
    toMap.iterator.map { case (name, pack) =>
      val tpack = ev(pack)
      (
        name,
        tpack.externalDefs.map { n =>
          (
            n,
            tpack.types
              .getExternalValue(name, n)
              .getOrElse(
                sys.error(s"invariant violation, unknown type: $name $n")
              )
          )
        }
      )
    }.toMap

  def testValues(implicit
      ev: Package[A, B, C, D] <:< Package.Typed[Any]
  ): Map[PackageName, Identifier.Bindable] =
    testEntries.collect {
      case (pn, Right(Package.TestEntry.PlainTest(bindable, _, _))) =>
        (pn, bindable)
    }

  def testEntries(implicit
      ev: Package[A, B, C, D] <:< Package.Typed[Any]
  ): Map[PackageName, Either[Package.TestDiscoveryError, Package.TestEntry[
    Any
  ]]] =
    toMap.iterator.flatMap { case (n, pack) =>
      Package.testEntry(ev(pack)) match {
        case Right(Some(entry)) => Iterator.single((n, Right(entry)))
        case Right(None)        => Iterator.empty
        case Left(err)          => Iterator.single((n, Left(err)))
      }
    }.toMap

  def topoSort(implicit
      ev: Package[A, B, C, D] <:< Package.Typed[Any]
  ): Toposort.Result[PackageName] = {

    val packNames = toMap.keys.iterator.toList.sorted

    def nfn(p: PackageName): List[PackageName] =
      toMap.get(p) match {
        case None       => Nil
        case Some(pack) =>
          val tpack = ev(pack)
          tpack.imports.map(_.pack.name).sorted
      }

    Toposort.sort(packNames)(nfn)
  }
}

object PackageMap {

  /** One error per elementary cycle through `loopNodes`, following `deps` only
    * between loop nodes. `fallback` names the package to report when no
    * elementary cycle is found.
    */
  private def loopDependencyErrors(
      loopNodes: List[PackageName],
      deps: PackageName => List[PackageName],
      fallback: PackageName
  ): NonEmptyList[PackageError] = {
    val loopSet = loopNodes.toSet
    def loopDeps(from: PackageName): List[PackageName] =
      if (loopSet(from)) deps(from).filter(loopSet) else Nil
    val cycles = loopNodes.sorted.flatMap { from =>
      Paths.allCycle0(from)(loopDeps).map { path =>
        val reversedPath =
          NonEmptyList.ofInitLast(path.toList.init.reverse, from)
        PackageError.CircularDependency(from, reversedPath)
      }
    }
    NonEmptyList
      .fromList(cycles)
      .getOrElse(
        NonEmptyList.one(
          PackageError.CircularDependency(fallback, NonEmptyList.one(fallback))
        )
      )
  }

  private def circularDependencyCycle(
      err: PackageError.CircularDependency[?, ?, ?]
  ): List[PackageName] = {
    val path = err.path.toList
    val idx = path.indexOf(err.from)
    val nonRepeating =
      if (idx < 0) path.reverse
      else path.take(idx).reverse

    err.from :: nonRepeating ::: (err.from :: Nil)
  }

  private def canonicalCycle(cycle: List[PackageName]): List[PackageName] =
    cycle match {
      case first :: rest =>
        val nodes = first :: rest.dropRight(1)
        val min = nodes.min
        val idx = nodes.indexOf(min)
        val rotated = nodes.drop(idx) ::: nodes.take(idx)
        rotated ::: (rotated.head :: Nil)
      case Nil => Nil
    }

  private def normalizeCircularDependencyErrors(
      errs: NonEmptyList[PackageError]
  ): NonEmptyList[PackageError] = {
    val circularAndOther =
      errs.toList.foldLeft(
        (List.empty[List[PackageName]], List.empty[PackageError])
      ) { case ((cycles, others), err) =>
        err match {
          case circular: PackageError.CircularDependency[?, ?, ?] =>
            (circularDependencyCycle(circular) :: cycles, others)
          case other =>
            (cycles, other :: others)
        }
      }

    val (rawCyclesRev, otherErrsRev) = circularAndOther

    if (rawCyclesRev.isEmpty) errs
    else {
      val canonicalCycles = rawCyclesRev.reverse.map(canonicalCycle)
      val byStart = canonicalCycles.groupBy(_.head)

      val minimalCycles: List[List[PackageName]] = byStart.iterator.flatMap {
        case (_, cycles) =>
          val minSize = cycles.iterator.map(_.size).min
          cycles.filter(_.size == minSize)
      }.toList

      implicit val cycleOrdering: Ordering[List[PackageName]] =
        ListOrdering.onType(PackageName.packageNameOrdering)

      val normalizedCircularErrs: List[PackageError] =
        minimalCycles.distinct.sorted
          .map { cycle =>
            val from = cycle.head
            val path = NonEmptyList.fromListUnsafe(cycle.tail)
            PackageError.CircularDependency(from, path)
          }

      NonEmptyList.fromListUnsafe(
        normalizedCircularErrs ::: otherErrsRev.reverse
      )
    }
  }

  def empty[A, B, C, D]: PackageMap[A, B, C, D] =
    PackageMap(SortedMap.empty)

  def fromIterable[A, B, C, D](
      ps: Iterable[Package[A, B, C, D]]
  ): PackageMap[A, B, C, D] =
    empty[A, B, C, D] ++ ps

  import Package.FixPackage

  type MapF3[A, B, C] = PackageMap[FixPackage[A, B, C], A, B, C]
  type MapF2[A, B] = MapF3[A, A, B]

  /** Where inference gets a source package's program. */
  enum SourceBody[F[_]] {
    case Parsed(load: F[Package.Parsed])

    /** The compiler's own Predef. It is the same program in every compile, so
      * it is inferred once per mode and shared.
      */
    case BuiltinPredef(mode: CompileOptions.Mode)
  }

  final case class SourceUnit[F[_], A](
      sourceKey: A,
      locationMap: LocationMap,
      packageName: PackageName,
      imports: List[Import[PackageName, Unit]],
      exports: List[ExportedName[Unit]],
      exposes: List[List[PackageName]],
      sourceHash: HashValue[Algo.Blake3],
      body: SourceBody[F]
  ) {
    override lazy val hashCode: Int =
      MurmurHash3.caseClassHash(this)
    def withImport(i: Import[PackageName, Unit]): SourceUnit[F, A] =
      copy(imports = i :: imports)
  }
  object SourceUnit {
    def fromParsed[F[_]: Applicative, A](
        sourceKey: A,
        locationMap: LocationMap,
        parsed: Package.Parsed
    ): SourceUnit[F, A] =
      fromBody(
        sourceKey,
        locationMap,
        parsed,
        CompileCache.sourceExprHash(parsed),
        SourceBody.Parsed(Applicative[F].pure(parsed))
      )

    private def fromBody[F[_], A](
        sourceKey: A,
        locationMap: LocationMap,
        parsed: Package.Parsed,
        sourceHash: HashValue[Algo.Blake3],
        body: SourceBody[F]
    ): SourceUnit[F, A] =
      SourceUnit(
        sourceKey = sourceKey,
        locationMap = locationMap,
        packageName = parsed.name,
        imports = parsed.imports,
        exports = parsed.exports,
        exposes = parsed.exposes,
        sourceHash = sourceHash,
        body = body
      )

    def fromParsed[F[_]: Applicative, A](
        parsed: ((A, LocationMap), Package.Parsed)
    ): SourceUnit[F, A] =
      fromParsed(parsed._1._1, parsed._1._2, parsed._2)

    def fromParsedWithoutLocation[F[_]: Applicative, A](
        parsed: (A, Package.Parsed)
    ): SourceUnit[F, A] =
      fromParsed(parsed._1, LocationMap(""), parsed._2)

    def predef[F[_], A](
        predefKey: A,
        mode: CompileOptions.Mode
    ): SourceUnit[F, A] = {
      val builtin = builtinPredefForMode(mode)
      fromBody(
        predefKey,
        LocationMap(""),
        builtin.parsed,
        builtin.sourceHash,
        SourceBody.BuiltinPredef(mode)
      )
    }
  }
  type SourceImp[F[_], A] = PackageMap[
    PackageName,
    Unit,
    Unit,
    (SourceUnit[F, A], ImportMap[PackageName, Unit])
  ]
  type ResolvedSource[F[_], A] = MapF2[
    Unit,
    (SourceUnit[F, A], ImportMap[PackageName, Unit])
  ]
  type Typed[+T] = PackageMap[
    Package.Interface,
    NonEmptyList[Referant[Kind.Arg]],
    Referant[Kind.Arg],
    (
        Program[
          TypeEnv[Kind.Arg],
          TypedExpr[T],
          Any
        ],
        ImportMap[Package.Interface, NonEmptyList[Referant[Kind.Arg]]]
    )
  ]
  type Interface = PackageMap[Nothing, Nothing, Referant[Kind.Arg], Unit]

  type SourceMap = Map[PackageName, (LocationMap, String)]

  // convenience for type inference
  def toAnyTyped[A](p: Typed[A]): Typed[Any] = p

  extension [A](opt: Option[A])
    inline def expect(inline message: => String): A =
      if (opt.isDefined) opt.get
      else sys.error(message)

  def filterLets[A](
      p: Typed[A],
      keep: ((PackageName, Identifier)) => Boolean
  ): Typed[A] = {
    val kept = p.toMap.iterator.map { case (_, pack) =>
      val name = pack.name
      pack.filterLets(nm => keep((name, nm)))
    }.toList

    fromIterable(kept)
  }

  def treeShake[A](
      p: Typed[A],
      roots: Set[(PackageName, Identifier)]
  ): Typed[A] = {
    type Ident = (PackageName, Identifier)

    def dependency(a: Ident): Iterable[Ident] = {
      val (pn, ident) = a
      ident match {
        case b: Identifier.Bindable =>
          p.toMap.get(pn) match {
            case Some(pack) =>
              pack.program._1.getLet(b).toList.flatMap { case (_, expr) =>
                TypedExpr.globalsForCodegen(expr)
              }
            case None => Nil
          }
        case _ => Nil
      }
    }

    val keep = Dag.transitiveSet(roots.toList.sorted)(dependency)
    filterLets(p, keep)
  }

  type Inferred = Typed[Declaration]
  type Compiled = Typed[Region]

  final private[bosatsu] case class ScopedInference[F[_]](
      importsByMember: Map[PackageName, Map[
        PackageName,
        Either[Package.Interface, PackageName]
      ]],
      sourceDependencies: Map[PackageName, List[PackageName]],
      bindingFingerprints: Map[PackageName, HashValue[Algo.Blake3]],
      bindInterfaces: (PackageName, List[Package.Interface]) => F[
        List[Package.Interface]
      ],
      builtinPredef: Boolean
  )

  final private[bosatsu] case class ScopedCompileResult(
      compiled: Compiled,
      publicDependencies: Map[PackageName, List[Package.Interface]]
  )

  /** This builds a DAG of actual packages where on Import the PackageName have
    * been replaced by the Either a Package.Interface (which gives exports only)
    * or this same recursive structure.
    */
  def resolvePackages[A, B, C](
      map: PackageMap[PackageName, A, B, C],
      ifs: List[Package.Interface]
  ): ValidatedNel[PackageError, MapF3[A, B, C]] =
    resolvePackagesWithOwners(map, ifs, None)

  private def sourceCycleError(
      failure: Toposort.Failure[PackageName],
      deps: PackageName => List[PackageName]
  ): PackageError = {
    val cycle = failure.cycleWitness(deps)
    PackageError.CircularDependency(
      cycle.head,
      NonEmptyList.ofInitLast(cycle.tail, cycle.head)
    )
  }

  /** Resolve imports against the owner already selected for each member. Unlike
    * the legacy path, this path does not let a same-named local source or
    * another member's interface override that selection.
    */
  private[bosatsu] def resolvePackagesScoped[A, B, C](
      map: PackageMap[PackageName, A, B, C],
      selectedImports: Map[PackageName, Map[
        PackageName,
        Either[Package.Interface, PackageName]
      ]]
  ): ValidatedNel[PackageError, MapF3[A, B, C]] = {
    // Check selected source edges once, before the legacy import resolver can
    // enumerate elementary cycles for each blocked source.
    def dependencies(name: PackageName): List[PackageName] =
      map
        .toMap(name)
        .imports
        .iterator
        .map(_.pack)
        .filter { dep =>
          map.toMap.contains(dep) && selectedImports
            .get(name)
            .flatMap(_.get(dep))
            .contains(Right(dep))
        }
        .toList
        .sorted
    Toposort.sort(map.toMap.keys)(dependencies) match {
      case failure: Toposort.Failure[PackageName] =>
        sourceCycleError(failure, dependencies).invalidNel
      case _: Toposort.Success[PackageName] =>
        resolvePackagesWithOwners(map, Nil, Some(selectedImports))
    }
  }

  private def resolvePackagesWithOwners[A, B, C](
      map: PackageMap[PackageName, A, B, C],
      ifs: List[Package.Interface],
      selectedImports: Option[Map[PackageName, Map[
        PackageName,
        Either[Package.Interface, PackageName]
      ]]]
  ): ValidatedNel[PackageError, MapF3[A, B, C]] = {
    val packagesByName = map.toMap
    val interfaceMap = ifs.iterator.map(iface => (iface.name, iface)).toMap

    def getImport(
        i: Import[PackageName, A],
        from: PackageName
    ): Either[NonEmptyChain[PackageError], Import[
      Either[Package.Interface, PackageName],
      A
    ]] = {
      def unknown: Either[NonEmptyChain[PackageError], Import[
        Either[Package.Interface, PackageName],
        A
      ]] = Left(
        NonEmptyChain.one(PackageError.UnknownImportPackage(i.pack, from))
      )

      selectedImports match {
        case Some(byMember) =>
          byMember.get(from).flatMap(_.get(i.pack)) match {
            case Some(Left(iface)) if iface.name == i.pack =>
              Right(Import(Left(iface), i.items))
            case Some(Right(sourceName))
                if sourceName == i.pack && packagesByName.contains(
                  sourceName
                ) =>
              Right(Import(Right(sourceName), i.items))
            case _ => unknown
          }
        case None =>
          packagesByName.get(i.pack) match {
            case Some(_) => Right(Import(Right(i.pack), i.items))
            case None    =>
              interfaceMap.get(i.pack) match {
                case Some(iface) => Right(Import(Left(iface), i.items))
                case None        => unknown
              }
          }
      }
    }

    type PackageFix = Package[FixPackage[A, B, C], A, B, C]
    type ErrorOr[A] = Either[NonEmptyChain[PackageError], A]

    // Explicit loops avoid building the deep Kleisli/Eval chains that overflow
    // native-image stacks on the Zafu package graph.
    def traverseList[X, Y](items: List[X])(fn: X => ErrorOr[Y]): ErrorOr[
      List[Y]
    ] = {
      var remaining = items
      var revItems = List.empty[Y]
      var errors: Nullable[NonEmptyChain[PackageError]] = Nullable.empty

      while (remaining.nonEmpty) {
        fn(remaining.head) match {
          case Right(item) =>
            if (errors.isNull) {
              revItems = item :: revItems
            }
          case Left(errs) =>
            errors = Nullable(errors.fold(errs)(_ ++ errs))
        }
        remaining = remaining.tail
      }

      errors.fold(Right(revItems.reverse): ErrorOr[List[Y]])(Left(_))
    }

    val step: PackageName => ErrorOr[PackageFix] =
      Memoize.memoizeDagHashed[PackageName, ErrorOr[PackageFix]] {
        (pname, rec) =>
          val p = packagesByName.get(pname).expect {
            s"invariant violation: missing package definition for $pname"
          }

          val depsOr =
            traverseList(p.imports)(i => getImport(i, pname))

          depsOr match {
            case Right(deps) =>
              // recursing can throw if we don't have a dag. We need to catch each call
              val maybeFns =
                try
                  Some(
                    deps.map { i =>
                      i.pack match {
                        case Right(depName) =>
                          // This recursion can throw if we don't have a dag
                          rec(depName).map { dep =>
                            Import(Package.fix[A, B, C](Right(dep)), i.items)
                          }
                        case Left(iface) =>
                          Right(
                            Import(Package.fix[A, B, C](Left(iface)), i.items)
                          )
                      }
                    }
                  )
                catch {
                  case Memoize.NotDagException(_) =>
                    // we don't have a dag. Fall back to the slow case to find the error
                    None
                }

              maybeFns match {
                case Some(fns) =>
                  // if we never throw, this means we do have a sub-dag we can resolve:
                  traverseList(fns)(identity)
                    .map { imports =>
                      Package(p.name, imports, p.exports, p.program, p.exposes)
                    }
                case None =>
                  // there was a circular dependency error in the transitive set of imports
                  def internalDeps(from: PackageName): List[PackageName] =
                    packagesByName.get(from) match {
                      case None       => Nil
                      case Some(pack) =>
                        pack.imports.iterator
                          .map(_.pack)
                          .filter(packagesByName.contains)
                          .toList
                          .sorted
                    }

                  val reachable =
                    Dag.transitiveSet(pname :: Nil)(internalDeps)
                  val topo = Toposort.sort(reachable)(internalDeps)

                  val circularErrors: NonEmptyChain[PackageError] =
                    NonEmptyChain.fromNonEmptyList(
                      loopDependencyErrors(topo.loopNodes, internalDeps, pname)
                    )

                  Left(circularErrors)
              }
            case err @ Left(_) => err.rightCast
          }
      }

    val all =
      traverseList(packagesByName.keys.toList) { pname =>
        step(pname).map(pname -> _)
      }

    all match {
      case Right(packList) =>
        Validated.valid(PackageMap(SortedMap.from(packList)))
      case Left(nec) =>
        Validated.invalid(normalizeCircularDependencyErrors(nec.toNonEmptyList))
    }
  }

  private def resolveAllSourceUnits[F[_], A: Show](
      ps: List[SourceUnit[F, A]],
      ifs: List[Package.Interface],
      scopedImports: Option[Map[PackageName, Map[
        PackageName,
        Either[Package.Interface, PackageName]
      ]]]
  ): Ior[NonEmptyList[PackageError], ResolvedSource[F, A]] = {
    type SU = SourceUnit[F, A]
    val (nonUnique, unique): (
        SortedMap[PackageName, (SU, NonEmptyList[SU])],
        SortedMap[PackageName, SU]
    ) =
      NonEmptyList.fromList(ps) match {
        case Some(neps) =>
          CollectionUtils
            .uniqueByKey(neps)(_.packageName)
            .fold(
              a => (a.toSortedMap, SortedMap.empty[PackageName, SU]),
              b =>
                (
                  SortedMap.empty[PackageName, (SU, NonEmptyList[SU])],
                  b.toSortedMap
                ),
              (a, b) => (a.toSortedMap, b.toSortedMap)
            )
        case None =>
          (
            SortedMap.empty[PackageName, (SU, NonEmptyList[SU])],
            SortedMap.empty[PackageName, SU]
          )
      }

    def toProg(
        source: SU
    ): (
        Option[PackageError],
        Package[
          PackageName,
          Unit,
          Unit,
          (SU, ImportMap[PackageName, Unit])
        ]
    ) = {
      val (errs0, imap) = ImportMap.fromImports(source.imports) {
        case ((p1, i1), (p2, i2)) =>
          val leftPredef = p1 == PackageName.PredefName
          val rightPredef = p2 == PackageName.PredefName

          if (leftPredef) {
            if (rightPredef) {
              val r1 = i1.isRenamed
              val r2 = i2.isRenamed
              if (r1 && !r2) ImportMap.Unify.Left
              else if (!r1 && r2) ImportMap.Unify.Right
              else if ((i1 === i2) && !r1) ImportMap.Unify.Left
              else ImportMap.Unify.Error
            } else ImportMap.Unify.Right
          } else if (rightPredef) ImportMap.Unify.Left
          else ImportMap.Unify.Error
      }
      val errs =
        NonEmptyList
          .fromList(errs0)
          .map(PackageError.DuplicatedImport(source.packageName, _))

      (
        errs,
        Package(
          source.packageName,
          source.imports,
          source.exports,
          (source, imap),
          source.exposes
        )
      )
    }

    def foldMap(
        m: SortedMap[PackageName, SU]
    ): (List[PackageError], SourceImp[F, A]) = {
      val initPm = PackageMap.empty[
        PackageName,
        Unit,
        Unit,
        (SU, ImportMap[PackageName, Unit])
      ]

      m.foldLeft((List.empty[PackageError], initPm)) {
        case ((errs, pm), (_, source)) =>
          val (lerrs, pp) = toProg(source)
          (lerrs.toList ::: errs, pm + pp)
      }
    }

    val (errs, pmap) = foldMap(unique)
    val res = scopedImports match {
      case Some(selected) => resolvePackagesScoped(pmap, selected)
      case None           => resolvePackages(pmap, ifs)
    }
    val check: Ior[NonEmptyList[PackageError], Unit] =
      errs match {
        case Nil       => Ior.right(())
        case h :: tail => Ior.left(NonEmptyList(h, tail))
      }
    val nuEr: Ior[NonEmptyList[PackageError], Unit] =
      NonEmptyMap.fromMap(nonUnique) match {
        case None       => Ior.right(())
        case Some(nenu) =>
          val paths = nenu.map { case (source, rest) =>
            (source.sourceKey.show, rest.map(_.sourceKey.show))
          }
          Ior.left(
            NonEmptyList.one[PackageError](
              PackageError.DuplicatedPackageError(paths)
            )
          )
      }

    (nuEr, check, res.toIor).parMapN((_, _, r) => r)
  }

  // One node per interface, shared by packages in this compilation. Only the
  // immediate exposed edges are retained. A diamond visits its shared node
  // once, and neither a private dependency nor its hash enters a consumer key.
  final private class InterfaceNode(
      input: Package.Interface,
      edges: => List[InterfaceNode]
  ) {
    val iface: Package.Interface = PackageSignatures.canonical(input)
    lazy val exposed: List[InterfaceNode] = edges
    lazy val types: TypeEnv[Kind.Arg] = iface.exportedTypeEnv
  }

  private def exposureClosure(
      roots: List[InterfaceNode]
  ): SortedMap[PackageName, InterfaceNode] = {
    var result = SortedMap.empty[PackageName, InterfaceNode]
    // Direct imports already resolved to a source must take precedence over
    // a same-named interface encountered through an external exposure.
    val todo = ArrayDeque.from(roots)
    while (todo.nonEmpty) {
      val node = todo.removeHead()
      val name = node.iface.name
      if (!result.contains(name)) {
        result = result.updated(name, node)
        val _ = todo.appendAll(node.exposed)
      }
    }
    result
  }

  private def inferAllSourceUnits[F[_]: Monad: Parallel: CanPromise, A](
      ps: ResolvedSource[F, A],
      externalInterfaces: List[Package.Interface],
      compileOptions: CompileOptions,
      cache: InferCache[F, CompileCache.GenerateKeyInput, Package.Compiled],
      phases: InferPhases,
      scoped: Option[ScopedInference[F]]
  ): F[Ior[NonEmptyList[PackageError], ScopedCompileResult]] = {
    type SourceProgram = (SourceUnit[F, A], ImportMap[PackageName, Unit])
    type ResolvedFix = FixPackage[Unit, Unit, SourceProgram]
    type ResolvedU = Package[
      ResolvedFix,
      Unit,
      Unit,
      SourceProgram
    ]
    type ErrorOr[A1] = Ior[NonEmptyList[PackageError], A1]

    final case class CompiledPack(
        compiled: Package.Compiled,
        api: InterfaceNode,
        publicDependencies: List[Package.Interface]
    )

    val resolvedByName: SortedMap[PackageName, ResolvedU] = ps.toMap

    // Keep import order first: dependency errors combine in this order, so
    // legacy diagnostics are unchanged. Scoped source owners reached only
    // through exposures follow in sorted order.
    def sourceDeps(name: PackageName, pack: ResolvedU): List[PackageName] =
      (pack.imports.iterator
        .flatMap(imp => Package.unfix(imp.pack).toOption.map(_.name))
        .toList
        ::: scoped
          .flatMap(_.sourceDependencies.get(name))
          .getOrElse(Nil)
          .sorted).distinct

    def internalDeps(from: PackageName): List[PackageName] =
      resolvedByName
        .get(from)
        .fold(List.empty[PackageName])(pack =>
          sourceDeps(from, pack).filter(resolvedByName.contains)
        )

    val sourceOrder = Toposort.sort(resolvedByName.keys)(internalDeps)
    val cycleErrors = sourceOrder match {
      case _: Toposort.Success[PackageName]       => None
      case failure: Toposort.Failure[PackageName] =>
        Some(NonEmptyList.one(sourceCycleError(failure, internalDeps)))
    }

    lazy val externalByName: Map[PackageName, InterfaceNode] =
      externalInterfaces.iterator.map { iface =>
        iface.name -> new InterfaceNode(
          iface,
          iface.exposedDepPackages.flatMap(externalByName.get)
        )
      }.toMap

    val inferPack: PackageName => F[ErrorOr[CompiledPack]] =
      Memoize.memoizeDag[F, PackageName, ErrorOr[CompiledPack]] {
        case (packName, recurse) =>
          val pack = resolvedByName.get(packName).expect {
            s"invariant violation: missing resolved package for $packName"
          }
          pack match {
            case Package(nm, imports, exports, (source, imps), exposes) =>
              val depResultsF
                  : F[ErrorOr[SortedMap[PackageName, CompiledPack]]] =
                sourceDeps(nm, pack).foldLeft(
                  Monad[F].pure(
                    Ior.right[NonEmptyList[PackageError], SortedMap[
                      PackageName,
                      CompiledPack
                    ]](SortedMap.empty)
                  )
                ) { (accF, depName) =>
                  val nextF: F[ErrorOr[(PackageName, CompiledPack)]] =
                    recurse(depName)
                      .map(_.map(dep => dep.compiled.name -> dep))
                  (accF, nextF).parMapN { (acc, next) =>
                    (acc, next).parMapN { (deps, dep) =>
                      deps.updated(dep._1, dep._2)
                    }
                  }
                }

              IorT(depResultsF).flatMap { depResults =>
                val sourceApis = sourceDeps(nm, pack).flatMap { name =>
                  depResults.get(name).map(_.api.iface)
                }
                val materializedF = scoped match {
                  case None          => Monad[F].pure(externalInterfaces)
                  case Some(context) => context.bindInterfaces(nm, sourceApis)
                }

                IorT.liftF(materializedF).flatMap { selectedInterfaces =>
                  lazy val scopedExternalByName
                      : Map[PackageName, InterfaceNode] =
                    selectedInterfaces.iterator.map { iface =>
                      val node = new InterfaceNode(
                        iface,
                        iface.exposedDepPackages.map { name =>
                          depResults
                            .get(name)
                            .map(_.api)
                            .orElse(scopedExternalByName.get(name))
                            .getOrElse(
                              throw CliException.Basic(
                                s"missing selected exposure ${name.asString} for ${nm.asString}"
                              )
                            )
                        }
                      )
                      iface.name -> node
                    }.toMap

                  def directNode(resolved: ResolvedFix): InterfaceNode =
                    Package.unfix(resolved) match {
                      case Left(iface) =>
                        scoped match {
                          case Some(_) =>
                            scopedExternalByName.getOrElse(
                              iface.name,
                              throw CliException.Basic(
                                s"missing selected interface ${iface.name.asString} for ${nm.asString}"
                              )
                            )
                          case None => externalByName(iface.name)
                        }
                      case Right(p) => depResults(p.name).api
                    }

                  def inferOnMiss(
                      depIfaces: SortedMap[PackageName, Package.Interface],
                      scope: SortedMap[PackageName, InterfaceNode]
                  ): F[ErrorOr[Package.Compiled]] = {
                    // Import exactly the view that was hashed, including for a source
                    // in this group. Its implementation is only used to explain a
                    // missing private name; it cannot supply a successful import.
                    val inferImports = imps.parTraverse { (from, item) =>
                      val iface = depIfaces(from)
                      val resolved =
                        iface.getImportIface(nm, item).leftMap { err =>
                          depResults
                            .get(from)
                            .flatMap(
                              _.compiled.getImport(nm, item).left.toOption
                            )
                            .getOrElse(err)
                        }
                      Ior.fromEither(
                        resolved.map((iface, _)).leftMap(NonEmptyList.one)
                      )
                    }

                    // Type inference plus assembly is the heaviest
                    // per-package CPU step on a cache miss.
                    def finish(
                        assembled: => ErrorOr[Package.Inferred]
                    ): F[ErrorOr[Package.Compiled]] =
                      summon[CanPromise[F]].compute {
                        assembled.map { asm =>
                          Package.toCompiled(
                            phases.finishPackage(asm, depIfaces, compileOptions)
                          )
                        }
                      }

                    source.body match {
                      case SourceBody.BuiltinPredef(mode) =>
                        finish(builtinPredefForMode(mode).assembled)
                      case SourceBody.Parsed(loadParsed) =>
                        loadParsed.flatMap { parsed =>
                          inferImports.flatTraverse { impMap =>
                            val ilist = impMap.toList(using Package.orderByName)
                            finish {
                              for {
                                (_, program) <- Package.inferBodyUnopt(
                                  nm,
                                  ilist,
                                  exports,
                                  parsed.program,
                                  scope.valuesIterator.foldLeft(
                                    TypeEnv.empty: TypeEnv[Kind.Arg]
                                  )(_ ++ _.types)
                                )
                                asm <- PackageCustoms.assemble(
                                  nm,
                                  ilist,
                                  impMap,
                                  exports,
                                  program,
                                  exposes
                                )
                              } yield asm
                            }
                          }
                        }
                    }
                  }

                  import IorT.liftF

                  val sourceNodes = scoped.toList.flatMap(
                    _.sourceDependencies
                      .getOrElse(nm, Nil)
                      .flatMap(depResults.get)
                      .map(_.api)
                  )
                  val scope = exposureClosure(
                    imports.map(i => directNode(i.pack)) ::: sourceNodes
                  )
                  val depIfaces = scope.map { case (pn, node) =>
                    pn -> node.iface
                  }

                  (for {
                    key <- liftF(
                      cache.generateKey(
                        (
                          nm,
                          source.sourceHash,
                          depIfaces,
                          compileOptions,
                          phases.id,
                          scoped.flatMap(_.bindingFingerprints.get(nm))
                        )
                      )
                    )
                    getRes <- liftF(cache.get(key))
                    res <- getRes match {
                      case Some(hit) =>
                        IorT.rightT[F, NonEmptyList[PackageError]](hit)
                      case None =>
                        // Cache entries store a compiled package only. Writing a
                        // partial success here would erase its diagnostics on a hit.
                        IorT(inferOnMiss(depIfaces, scope).flatTap {
                          case Ior.Right(compiled) => cache.put(key, compiled)
                          case _                   => Monad[F].unit
                        })
                    }
                    api = phases.dependencyInterface(res)
                    // Warn/lax inference may return a package with an invalid
                    // exposes declaration. Such a source cannot grant types
                    // to its consumers merely by leaking them in an export.
                    publicDeps = exposes match {
                      case declared :: Nil =>
                        val names = declared.distinct.sorted
                        if (names == api.exposedDepPackages)
                          names.flatMap(scope.get)
                        else Nil
                      case _ => Nil
                    }
                  } yield CompiledPack(
                    res,
                    new InterfaceNode(api, publicDeps),
                    depIfaces.valuesIterator.toList
                  ))
                }
              }.value
          }
      }

    lazy val allResults: F[SortedMap[PackageName, ErrorOr[CompiledPack]]] =
      resolvedByName.keys.toList
        .parTraverse { packName =>
          inferPack(packName).map(packName -> _)
        }
        .map(SortedMap.from(_))

    def dedupeErrors[A1](res: ErrorOr[A1]): ErrorOr[A1] =
      res.leftMap { errs =>
        NonEmptyList.fromListUnsafe(errs.toList.distinct)
      }

    cycleErrors.fold(allResults.map { resultMap =>
      val missingKeys =
        resolvedByName.keySet.diff(resultMap.keySet).toList.sorted
      if (missingKeys.nonEmpty) {
        sys.error(
          s"invariant violation: missing inference results for: ${missingKeys.mkString(", ")}"
        )
      } else {
        val sequenced =
          resultMap.traverse {
            case Ior.Left(errs) =>
              Ior.both(errs, Option.empty[CompiledPack])
            case Ior.Right(compiledPack) =>
              Ior.right(Some(compiledPack))
            case Ior.Both(errs, compiledPack) =>
              Ior.both(errs, Some(compiledPack))
          }

        dedupeErrors(sequenced)
          .map { entries =>
            val compiledPacks = entries.iterator.collect {
              case (name, Some(compiledPack)) => name -> compiledPack
            }.toList
            ScopedCompileResult(
              PackageMap(SortedMap.from(compiledPacks.map { case (name, pack) =>
                name -> pack.compiled
              })),
              compiledPacks.iterator.map { case (name, pack) =>
                name -> pack.publicDependencies
              }.toMap
            )
          } match {
          case Ior.Both(errs, compiled) if compiled.compiled.toMap.isEmpty =>
            Ior.left(errs)
          case other =>
            other
        }
      }
    })(errors => Monad[F].pure(Ior.left(errors)))
  }

  private def resolveThenInferSourceUnits[F[
      _
  ]: Monad: Parallel: CanPromise, A: Show](
      ps: List[SourceUnit[F, A]],
      ifs: List[Package.Interface],
      compileOptions: CompileOptions,
      cache: InferCache[F, CompileCache.GenerateKeyInput, Package.Compiled],
      phases: InferPhases,
      scoped: Option[ScopedInference[F]]
  ): F[Ior[NonEmptyList[PackageError], ScopedCompileResult]] =
    IorT(
      // Resolving imports and validating the full source graph is pure CPU
      // work over the whole input set, so keep it on the compute pool.
      summon[CanPromise[F]].compute {
        resolveAllSourceUnits(ps, ifs, scoped.map(_.importsByMember))
      }
    )
      .flatMap(resolved =>
        IorT(
          inferAllSourceUnits(
            resolved,
            ifs,
            compileOptions,
            cache,
            phases,
            scoped
          )
        )
      )
      .value

  private def buildSourceMapImpl[F[_]: Foldable, A, B: Show](
      values: F[A]
  )(
      packageNameOf: A => PackageName,
      locationMapOf: A => LocationMap,
      sourceKeyOf: A => B
  ): Map[PackageName, (LocationMap, String)] =
    values.foldLeft(Map.empty[PackageName, (LocationMap, String)]) {
      case (map, value) =>
        map.updated(
          packageNameOf(value),
          (locationMapOf(value), sourceKeyOf(value).show)
        )
    }

  def buildSourceMap[F[_]: Foldable, A: Show](
      parsedFiles: F[((A, LocationMap), Package.Parsed)]
  ): Map[PackageName, (LocationMap, String)] =
    buildSourceMapImpl(parsedFiles)(_._2.name, _._1._2, _._1._1)

  def buildSourceMapFromSources[G[_]: Foldable, F[_], A: Show](
      sources: G[SourceUnit[F, A]]
  ): Map[PackageName, (LocationMap, String)] =
    buildSourceMapImpl(sources)(_.packageName, _.locationMap, _.sourceKey)

  private def withPredefImportsSourceUnits[F[_], A](
      sources: List[SourceUnit[F, A]],
      predefImports: Import[PackageName, Unit]
  ): List[SourceUnit[F, A]] =
    sources.map(_.withImport(predefImports))

  final private[bosatsu] case class EffectiveSourceUnits[F[_], A](
      sourceUnits: List[SourceUnit[F, A]],
      usesInternalPredefSource: Boolean
  )

  // A user-supplied `Bosatsu/Predef` interface suppresses the internal predef
  // source, but we still inject the same implicit import surface either way.
  private[bosatsu] def effectivePredefSources[F[_], A](
      sources: NonEmptyList[SourceUnit[F, A]],
      ifs: List[Package.Interface],
      predefKey: A,
      mode: CompileOptions.Mode
  ): EffectiveSourceUnits[F, A] = {
    val predefIface = ifs.find(_.name == PackageName.PredefName)
    val withPredefImports =
      withPredefImportsSourceUnits(
        sources.toList,
        predefIface.fold(predefImportsForMode(mode))(iface =>
          predefImportsFromExports(iface.exports)
        )
      )

    predefIface match {
      case None =>
        EffectiveSourceUnits(
          SourceUnit.predef(predefKey, mode) :: withPredefImports,
          usesInternalPredefSource = true
        )
      case Some(_) =>
        EffectiveSourceUnits(
          withPredefImports,
          usesInternalPredefSource = false
        )
    }
  }

  def typeCheckSources[F[_]: Monad: Parallel: CanPromise, A: Show](
      sources: NonEmptyList[SourceUnit[F, A]],
      ifs: List[Package.Interface],
      predefKey: A,
      compileOptions: CompileOptions,
      cache: InferCache[F, CompileCache.GenerateKeyInput, Package.Compiled],
      phases: InferPhases
  ): F[Ior[NonEmptyList[PackageError], PackageMap.Compiled]] =
    PackageMap
      .resolveThenInferSourceUnits[F, A](
        effectivePredefSources(
          sources,
          ifs,
          predefKey,
          compileOptions.mode
        ).sourceUnits,
        ifs,
        compileOptions,
        cache,
        phases,
        scoped = None
      )
      .map(_.map(_.compiled))

  private[bosatsu] def typeCheckSourcesScoped[F[
      _
  ]: Monad: Parallel: CanPromise, A: Show](
      sources: NonEmptyList[SourceUnit[F, A]],
      scoped: ScopedInference[F],
      predefKey: A,
      compileOptions: CompileOptions,
      cache: InferCache[F, CompileCache.GenerateKeyInput, Package.Compiled],
      phases: InferPhases
  ): F[Ior[NonEmptyList[PackageError], ScopedCompileResult]] = {
    val effective =
      effectivePredefSources(sources, Nil, predefKey, compileOptions.mode)
    val withPredef = if (scoped.builtinPredef) {
      val imports = scoped.importsByMember.map { case (member, selected) =>
        member -> selected.updated(
          PackageName.PredefName,
          Right(PackageName.PredefName)
        )
      } + (PackageName.PredefName -> Map.empty[
        PackageName,
        Either[Package.Interface, PackageName]
      ])
      scoped.copy(importsByMember = imports)
    } else scoped
    resolveThenInferSourceUnits[F, A](
      effective.sourceUnits,
      Nil,
      compileOptions,
      cache,
      phases,
      Some(withPredef)
    )
  }

  def typeCheckParsed[F[_]: Monad: Parallel: CanPromise, A: Show](
      packs: NonEmptyList[((A, LocationMap), Package.Parsed)],
      ifs: List[Package.Interface],
      predefKey: A,
      compileOptions: CompileOptions,
      cache: InferCache[F, CompileCache.GenerateKeyInput, Package.Compiled],
      phases: InferPhases
  ): F[Ior[NonEmptyList[PackageError], PackageMap.Compiled]] =
    typeCheckSources(
      NonEmptyList.fromListUnsafe(
        packs.toList.map(SourceUnit.fromParsed[F, A])
      ),
      ifs,
      predefKey,
      compileOptions,
      cache,
      phases
    )

  def resolveThenInfer[F[_]: Monad: Parallel: CanPromise, A: Show](
      ps: List[(A, Package.Parsed)],
      ifs: List[Package.Interface],
      compileOptions: CompileOptions,
      cache: InferCache[F, CompileCache.GenerateKeyInput, Package.Compiled],
      phases: InferPhases
  ): F[Ior[NonEmptyList[PackageError], Compiled]] =
    resolveThenInferSourceUnits(
      ps.map(SourceUnit.fromParsedWithoutLocation[F, A]),
      ifs,
      compileOptions,
      cache,
      phases,
      scoped = None
    ).map(_.map(_.compiled))

  def resolveThenInfer[A: Show](
      ps: List[(A, Package.Parsed)],
      ifs: List[Package.Interface],
      compileOptions: CompileOptions
  )(implicit cpuEC: Par.EC): Ior[NonEmptyList[PackageError], Compiled] = {
    import Par.F
    Par.await(
      resolveThenInfer[F, A](
        ps,
        ifs,
        compileOptions,
        InferCache.noop[F, CompileCache.GenerateKeyInput, Package.Compiled],
        InferPhases.default
      )
    )
  }

  def typeCheckParsed[A: Show](
      packs: NonEmptyList[((A, LocationMap), Package.Parsed)],
      ifs: List[Package.Interface],
      predefKey: A,
      compileOptions: CompileOptions
  )(implicit
      cpuEC: Par.EC
  ): Ior[NonEmptyList[PackageError], PackageMap.Compiled] = {
    import Par.F
    Par.await(
      typeCheckParsed[F, A](
        packs,
        ifs,
        predefKey,
        compileOptions,
        InferCache.noop[F, CompileCache.GenerateKeyInput, Package.Compiled],
        InferPhases.default
      )
    )
  }

  private def internalPredefCompileOptions(
      mode: CompileOptions.Mode
  ): CompileOptions =
    mode match {
      case CompileOptions.Mode.Emit          => CompileOptions.Default
      case CompileOptions.Mode.TypeCheckOnly => CompileOptions.TypeCheckOnly
    }

  // The compiler's own Predef in one mode. Its source never changes, so what
  // depends on nothing else is computed once, when it is first needed.
  final private class BuiltinPredef(mode: CompileOptions.Mode) {
    val parsed: Package.Parsed = Package.predefPackageForMode(mode)

    lazy val sourceHash: HashValue[Algo.Blake3] =
      CompileCache.sourceExprHash(parsed)

    // Inferred and assembled, but without the phases that depend on the compile
    // options. Threads waiting for this can hold every thread of the caller's
    // pool, so computing it must not need another.
    lazy val assembled: Ior[NonEmptyList[PackageError], Package.Inferred] =
      Par.noParallelism {
        for {
          (_, program) <- Package.inferBodyUnopt(
            parsed.name,
            Nil,
            parsed.exports,
            parsed.program
          )
          pack <- PackageCustoms.assemble(
            parsed.name,
            Nil,
            ImportMap.empty,
            parsed.exports,
            program,
            parsed.exposes
          )
        } yield pack
      }
  }

  private lazy val builtinPredefEmit: BuiltinPredef =
    new BuiltinPredef(CompileOptions.Mode.Emit)
  private lazy val builtinPredefTypeCheckOnly: BuiltinPredef =
    new BuiltinPredef(CompileOptions.Mode.TypeCheckOnly)

  private def builtinPredefForMode(mode: CompileOptions.Mode): BuiltinPredef =
    mode match {
      case CompileOptions.Mode.Emit          => builtinPredefEmit
      case CompileOptions.Mode.TypeCheckOnly => builtinPredefTypeCheckOnly
    }

  private def compilePredefInferredForMode(
      mode: CompileOptions.Mode
  ): Package.Inferred =
    Par.noParallelism {
      builtinPredefForMode(mode).assembled.strictToValidated match {
        case Validated.Valid(assembled) =>
          InferPhases.default.finishPackage(
            assembled,
            SortedMap.empty,
            internalPredefCompileOptions(mode)
          )
        case Validated.Invalid(errs) =>
          val map = Map(
            PackageName.PredefName -> (
              LocationMap(
                Predef.predefString
              ),
              "<predef>"
            )
          )
          val diagnostics =
            errs.iterator.map(_.message(map, LocationMap.Colorize.None))
          sys.error(
            diagnostics.mkString("failed to compile Predef:\n", "\n", "")
          )
      }
    }

  private lazy val predefInferredEmit: Package.Inferred =
    compilePredefInferredForMode(CompileOptions.Mode.Emit)
  private lazy val predefInferredTypeCheckOnly: Package.Inferred =
    compilePredefInferredForMode(CompileOptions.Mode.TypeCheckOnly)
  private lazy val predefCompiledEmit: Package.Compiled =
    PrecompiledPredef.load(CompileOptions.Mode.Emit)
  private lazy val predefCompiledTypeCheckOnly: Package.Compiled =
    PrecompiledPredef.load(CompileOptions.Mode.TypeCheckOnly)

  // Compile mode changes the internal predef exports (`todo` in type-check
  // mode), so mode must be part of predef cache identity.
  def predefCompiledForMode(mode: CompileOptions.Mode): Package.Compiled =
    mode match {
      case CompileOptions.Mode.Emit          => predefCompiledEmit
      case CompileOptions.Mode.TypeCheckOnly => predefCompiledTypeCheckOnly
    }

  /** Backward compatible runtime predef handle.
    */
  def predefCompiled: Package.Compiled = predefCompiledEmit

  def predefInferredForMode(mode: CompileOptions.Mode): Package.Inferred =
    mode match {
      case CompileOptions.Mode.Emit          => predefInferredEmit
      case CompileOptions.Mode.TypeCheckOnly => predefInferredTypeCheckOnly
    }

  def predefInferred: Package.Inferred = predefInferredEmit

  private def predefImportsFromExports(
      exports: List[ExportedName[Referant[Kind.Arg]]]
  ): Import[PackageName, Unit] = {
    val predefImportList = exports
      .map(_.name)
      .distinct
      .sorted
      .map(ImportedName.OriginalName(_, ()))
    Import(PackageName.PredefName, NonEmptyList.fromList(predefImportList).get)
  }

  private lazy val predefImportsEmit: Import[PackageName, Unit] =
    predefImportsFromExports(predefCompiledEmit.exports)
  private lazy val predefImportsTypeCheckOnly: Import[PackageName, Unit] =
    predefImportsFromExports(predefCompiledTypeCheckOnly.exports)

  private def predefImportsForMode(
      mode: CompileOptions.Mode
  ): Import[PackageName, Unit] =
    mode match {
      case CompileOptions.Mode.Emit          => predefImportsEmit
      case CompileOptions.Mode.TypeCheckOnly => predefImportsTypeCheckOnly
    }

  private def withPredefImportsA[A](
      ps: List[(A, Package.Parsed)],
      predefImports: Import[PackageName, Unit]
  ): List[(A, Package.Parsed)] =
    ps.map { case (a, p) => (a, p.withImport(predefImports)) }

  def withPredef(ps: List[Package.Parsed]): List[Package.Parsed] =
    withPredef(ps, CompileOptions.Mode.Emit)

  def withPredef(
      ps: List[Package.Parsed],
      mode: CompileOptions.Mode
  ): List[Package.Parsed] =
    Package.predefPackageForMode(mode) :: ps.map(
      _.withImport(
        predefImportsForMode(mode)
      )
    )

  def withPredefA[A](
      predefA: A,
      ps: List[(A, Package.Parsed)]
  ): List[(A, Package.Parsed)] =
    withPredefA(predefA, ps, CompileOptions.Mode.Emit)

  def withPredefA[A](
      predefA: A,
      ps: List[(A, Package.Parsed)],
      mode: CompileOptions.Mode
  ): List[(A, Package.Parsed)] =
    (predefA, Package.predefPackageForMode(mode)) :: withPredefImportsA(
      ps,
      predefImportsForMode(mode)
    )

}
