package dev.bosatsu.library

import dev.bosatsu.matchless.{
  Expr,
  LocalPassOptions,
  FromTypedExpr,
  GlobalInlining,
  Name as MatchlessName,
  ToValue
}
import cats.Eval
import cats.Functor
import cats.Order
import cats.implicits._
import dev.bosatsu.graph.Toposort
import dev.bosatsu.hashing.Algo
import dev.bosatsu.rankn.{DefinedType, Type}
import dev.bosatsu.tool.CliException
import dev.bosatsu.{
  EntryPoints,
  Externals,
  FfiCall,
  Identifier,
  Nullable,
  Package,
  PackageMap,
  PackageName,
  Par,
  PredefImpl,
  Test,
  Value,
  ValueToDoc,
  ValueToJson
}
import scala.collection.immutable.{SortedMap, SortedSet}
import scala.collection.mutable.TreeMap

import Identifier.Bindable
import LibraryEvaluation.LookupError

case class LibraryEvaluation[K] private (
    rootScope: K,
    scopes: SortedMap[K, LibraryEvaluation.ScopeData[K]],
    renderScope: K => String,
    externals: Externals,
    scopedExternals: Option[(K, PackageName, Bindable) => Option[FfiCall]]
)(implicit keyOrder: Ordering[K], ec: Par.EC) {
  given Order[K] = Order.fromOrdering(using keyOrder)

  private lazy val topoSort: Toposort.Result[(K, PackageName)] = {
    val allPackages = for {
      (scope, data) <- scopes
      pack <- data.packages.toMap.keySet
    } yield (scope, pack)
    val allPackageSet = SortedSet.from(allPackages)

    Toposort.sort(allPackages) { case (scope, pack) =>
      for {
        data <- scopes.get(scope).toList
        thisPack <- data.packages.toMap.get(pack).toList
        depPack <- thisPack.allImportPacks
        depScope <- data.depForPackage(depPack).toList
        // Interfaces can resolve to a scope even when that scope does not ship
        // an implementation body for this package; only implementation nodes
        // participate in Matchless compilation.
        depNode = (depScope, depPack)
        if allPackageSet(depNode)
      } yield depNode
    }
  }

  private lazy val compiled: SortedMap[K, FromTypedExpr.Compiled[K]] =
    GlobalInlining.optimize(
      scopes.transform { case (scope, data) =>
        FromTypedExpr.compileRaw(scope, data.packages)
      },
      topoSort,
      depFor,
      LocalPassOptions.Default
    )

  private lazy val envCache =
    TreeMap.empty[(K, PackageName), Map[MatchlessName, Eval[Value]]]

  private def packageInScope(
      scope: K,
      pack: PackageName
  ): Option[Package.Typed[Any]] =
    scopes.get(scope).flatMap(_.packages.toMap.get(pack))

  private def depFor(src: K, pn: PackageName): K =
    scopes.get(src).flatMap(_.depForPackage(pn)).getOrElse {
      if (scopedExternals.nonEmpty)
        throw CliException.Basic(s"no checked implementation for ${pn.asString} from ${renderScope(src)}")
      rootScope
    }

  private def externalValue(
      scope: K,
      pn: PackageName,
      name: Bindable,
      tpe: Type
  ): Option[Eval[Value]] =
    scopedExternals
      .fold(externals.toMap.get((pn, name)))(_(scope, pn, name))
      .map(ext => Eval.later(ext.call(tpe)))

  private def externalEnv(
      scope: K,
      pack: Package.Typed[Any]
  ): Map[MatchlessName, Eval[Value]] = {
    val externalNames = pack.externalDefs
    externalNames.iterator.map { n =>
      val tpe = pack.types.getValue(pack.name, n) match {
        case Some(t) => t
        case None    =>
          // $COVERAGE-OFF$
          sys.error(s"from ${pack.name} import unknown external def: $n")
        // $COVERAGE-ON$
      }
      val value = externalValue(scope, pack.name, n, tpe).getOrElse {
        Eval.later(throw CliException.Basic(
          s"no evaluator external for ${pack.name.asString}::${n.sourceCodeRepr} in ${renderScope(scope)}"
        ))
      }
      MatchlessName.fromBindable(n) -> value
    }.toMap
  }

  private def evalLets(
      scope: K,
      packName: PackageName,
      exprs: List[(MatchlessName, Expr[K])]
  ): List[(MatchlessName, Eval[Value])] = {
    val evalFn: (K, PackageName, MatchlessName) => Eval[Value] = {
      (srcScope, p, i) =>
        val targetScope = depFor(srcScope, p)
        if (keyOrder.equiv(targetScope, scope) && p == packName)
          Eval.defer(evaluate(targetScope, p)(i))
        else evaluate(targetScope, p)(i)
    }

    type F[A] = List[(MatchlessName, A)]
    type NamedPair[A] = (MatchlessName, A)
    val ffunc: Functor[F] =
      Functor[List].compose[NamedPair](using Functor[NamedPair])

    ToValue.traverse[F, K](exprs)(evalFn)(using ffunc)
  }

  private def evaluate(
      scope: K,
      packName: PackageName
  ): Map[MatchlessName, Eval[Value]] = {
    val key = (scope, packName)
    val cached = Nullable[Map[MatchlessName, Eval[Value]]](
      envCache.getOrElse[Map[MatchlessName, Eval[Value]] | Null](key, null)
    )
    cached.fold {
      val pack = packageInScope(scope, packName).getOrElse {
        // $COVERAGE-OFF$
        sys.error(
          s"missing package $packName in scope ${renderScope(scope)}"
        )
        // $COVERAGE-ON$
      }
      val lets =
        compiled
          .get(scope)
          .flatMap(_.get(packName))
          .getOrElse(Nil)
      val environment = externalEnv(scope, pack) ++ evalLets(scope, packName, lets)
      envCache.update(key, environment)
      environment
    }(identity)
  }

  private lazy val packageCandidates
      : Map[PackageName, List[(K, Package.Typed[Any])]] =
    scopes.iterator
      .flatMap { case (scope, data) =>
        data.packages.toMap.iterator.map { case (pn, pack) =>
          (pn, (scope, pack))
        }
      }
      .toList
      .groupMap(_._1)(_._2)

  private def selectScopeForEither(
      pn: PackageName
  ): Either[LookupError, K] =
    packageCandidates.get(pn) match {
      case None | Some(Nil) =>
        Left(LookupError.UnknownPackage(pn))
      case Some((scope, _) :: Nil) =>
        Right(scope)
      case Some(scoped) =>
        scoped.find { case (scope, _) =>
          keyOrder.equiv(scope, rootScope)
        } match {
          case Some((scope, _)) => Right(scope)
          case None             =>
            val scopeStrings =
              scoped.iterator.map(_._1).map(renderScope).toSet.toList.sorted
            Left(LookupError.AmbiguousPackage(pn, scopeStrings))
        }
    }

  private def selectScopeFor(
      pn: PackageName
  ): Either[Throwable, K] =
    selectScopeForEither(pn).leftMap(_.toException)

  def isProgMain(scope: K, pn: PackageName, tpe: Type): Boolean =
    packageInScope(scope, pn).exists(pack =>
      EntryPoints.forPackage(pack).accepts(tpe, Type.ProgMainType)
    )

  def evaluateMainEither(
      pn: PackageName
  ): Either[LookupError, (K, Eval[Value], Type)] =
    for {
      scope <- selectScopeForEither(pn)
      pack <- packageInScope(scope, pn).toRight(
        LookupError.PackageUnavailableInScope(pn, renderScope(scope))
      )
      (name, _, te) <- Package
        .mainValue(pack)
        .toRight(
          LookupError.MainNotFound(pn)
        )
      value <- evaluate(scope, pn)
        .get(MatchlessName.fromBindable(name))
        .toRight(
          LookupError.ValueNotEvaluatable(pn, name)
        )
    } yield (scope, value, te.getType)

  def evaluateMain(
      pn: PackageName
  ): Either[Throwable, (K, Eval[Value], Type)] =
    evaluateMainEither(pn).leftMap(_.toException)

  def evaluateMainValue(
      pn: PackageName
  ): Either[Throwable, (Eval[Value], Type)] =
    evaluateMain(pn).map { case (_, value, tpe) =>
      (value, tpe)
    }

  def evaluateNameEither(
      pn: PackageName,
      name: Bindable
  ): Either[LookupError, (K, Eval[Value], Type)] =
    selectScopeForEither(pn).flatMap(evaluateNameInScope(_, pn, name))

  private[bosatsu] def evaluateNameInScope(
      scope: K,
      pn: PackageName,
      name: Bindable
  ): Either[LookupError, (K, Eval[Value], Type)] =
    for {
      pack <- packageInScope(scope, pn).toRight(
        LookupError.PackageUnavailableInScope(pn, renderScope(scope))
      )
      targets = Package.stableValues(pack)
      tpe <- targets
        .get(name)
        .toRight(
          LookupError.ValueNotFound(
            pn,
            name,
            if (pack.externalDefs.contains(name)) LookupError.Unavailable.External
            else
              pack.lets.findLast(_._1 == name) match {
                case Some((_, _, expr)) =>
                  val test = EntryPoints.forPackage(pack).first(expr.getType, EntryPoints.standardTests)
                  LookupError.Unavailable.Private(test)
                case None               => LookupError.Unavailable.Missing
              },
            // The file renderer reports the lookup error directly. The
            // interactive suggestions use its legacy, unqualified codec.
            if (scopedExternals.isEmpty) validJsonValueNames(scope, pack, targets)
            else Nil
          )
        )
      // A directly selected external needs a host implementation. Report
      // missing support at lookup time, before the output forces the value.
      value <-
        if (pack.externalDefs.contains(name))
          externalValue(scope, pn, name, tpe)
            .toRight(LookupError.MissingExternal(pn, name))
        else
          evaluate(scope, pn).get(MatchlessName.fromBindable(name))
            .toRight(LookupError.ValueNotEvaluatable(pn, name))
    } yield (scope, value, tpe)

  def evaluateName(
      pn: PackageName,
      name: Bindable
  ): Either[Throwable, (K, Eval[Value], Type)] =
    evaluateNameEither(pn, name).leftMap(_.toException)

  def evaluateNameValue(
      pn: PackageName,
      name: Bindable
  ): Either[Throwable, (Eval[Value], Type)] =
    evaluateName(pn, name).map { case (_, value, tpe) =>
      (value, tpe)
    }

  private def testEntryValue(
      pn: PackageName
  ): Either[Package.TestDiscoveryError, Option[(Package.TestEntry[Any], Eval[
    Value
  ])]] =
    selectScopeFor(pn).toOption match {
      case None => Right(None)
      case Some(scope) =>
        packageInScope(scope, pn) match {
          case None => Right(None)
          case Some(pack) =>
            Package.testEntry(pack).map(_.flatMap { entry =>
              evaluate(scope, pn).get(MatchlessName.fromBindable(entry.bindable)).map((entry, _))
            })
        }
    }

  def evalTest(
      pn: PackageName
  ): Either[Package.TestDiscoveryError, Option[Eval[Test]]] =
    testEntryValue(pn).map(
      _.map { case (entry, evalValue) =>
        entry match {
          case Package.TestEntry.PlainTest(_, _, _) =>
            evalValue.map(Test.fromValue(_))
          case progTest @ Package.TestEntry.ProgTest(_, _, _) =>
            evalValue.map { value =>
              PredefImpl.runProgTest(value, Nil) match {
                case Right(testValue) =>
                  Test.fromValue(testValue)
                case Left(errValue)   =>
                  Test.Assertion(
                    false,
                    s"ProgTest ${pn.asString}::${progTest.bindable.sourceCodeRepr} raised an uncaught error: ${errValue.show}"
                  )
              }
            }
        }
      }
    )

  private def resolveDefinedType(
      scope: K,
      const: Type.Const
  ): Option[DefinedType[Any]] =
    const match {
      case Type.Const.Defined(pn, t) =>
        val byScope = depFor(scope, pn)
        val inScope =
          packageInScope(byScope, pn).flatMap(_.types.getType(pn, t))
        inScope.orElse {
          packageCandidates
            .get(pn)
            .flatMap(_.headOption)
            .flatMap { case (_, pack) => pack.types.getType(pn, t) }
        }
    }

  private def validJsonValueNames(
      scope: K,
      pack: Package.Typed[Any],
      targets: Map[Bindable, Type]
  ): List[Bindable] = {
    val v2j = valueToJsonFor(scope)
    val unsupported = pack.externalDefs.iterator
      .filterNot(name => externals.toMap.contains((pack.name, name)))
      .toSet
    targets.iterator
      .collect { case (bindable, tpe)
          if !unsupported(bindable) && v2j.supported(tpe).isRight =>
        bindable
      }
      .toList
      .sorted
  }

  def valueToJsonFor(scope: K): ValueToJson =
    ValueToJson(resolveDefinedType(scope, _))

  def valueToDocFor(scope: K): ValueToDoc =
    ValueToDoc(resolveDefinedType(scope, _))

  def valueToJson: ValueToJson =
    valueToJsonFor(rootScope)

  def valueToDoc: ValueToDoc =
    valueToDocFor(rootScope)

  private def packagesForValidationFrom(
      roots: List[(K, Package.Typed[Any])]
  ): List[Package.Typed[Any]] = {
    @annotation.tailrec
    def loop(
        todo: List[(K, PackageName)],
        seen: Set[(K, PackageName)],
        acc: List[Package.Typed[Any]]
    ): List[Package.Typed[Any]] =
      todo match {
        case Nil => acc
        case (scope, pn) :: rest =>
          val node = (scope, pn)
          if (seen(node)) loop(rest, seen, acc)
          else
            packageInScope(scope, pn) match {
              case None =>
                loop(rest, seen + node, acc)
              case Some(pack) =>
                val deps =
                  pack.allImportPacks.flatMap { depPn =>
                    val depScope = depFor(scope, depPn)
                    packageInScope(depScope, depPn).map(_ => (depScope, depPn))
                  }
                loop(deps ::: rest, seen + node, pack :: acc)
            }
      }

    loop(
      roots.map { case (scope, pack) => (scope, pack.name) },
      Set.empty,
      Nil
    ).reverse
  }

  def packagesForValidationOf(
      scope: K,
      pack: Package.Typed[Any]
  ): List[Package.Typed[Any]] =
    packagesForValidationFrom((scope, pack) :: Nil)

  def packagesForShowScopedEither(
      requested: List[PackageName]
  ): Either[LookupError, List[(K, Package.Typed[Any])]] =
    scopes
      .get(rootScope)
      .toRight(LookupError.Internal("missing root scope"))
      .flatMap { rootData =>
        if (requested.isEmpty)
          Right(
            rootData.packages.toMap.values.toList.sortBy(_.name).map(rootScope -> _)
          )
        else
          requested.traverse { pn =>
            for {
              scope <- selectScopeForEither(pn)
              pack <- packageInScope(scope, pn).toRight(
                LookupError.PackageUnavailableInScope(pn, renderScope(scope))
              )
            } yield (scope, pack)
          }
      }

  def packagesForShowEither(
      requested: List[PackageName]
  ): Either[LookupError, List[Package.Typed[Any]]] =
    packagesForShowScopedEither(requested).map(_.map(_._2))

  def packagesForShow(
      requested: List[PackageName]
  ): Either[Throwable, List[Package.Typed[Any]]] =
    packagesForShowEither(requested).leftMap(_.toException)
}

object LibraryEvaluation {
  sealed trait LookupError {
    def message: String
    final def messageFor(command: String, showCommand: String): String =
      this match {
        case missing: LookupError.ValueNotFound => missing.explain(command, showCommand)
        case _                                 => message
      }
    final def toException: Exception =
      new Exception(message)
  }
  object LookupError {
    final case class UnknownPackage(pn: PackageName) extends LookupError {
      def message: String = s"package ${pn.asString} not found"
    }
    final case class AmbiguousPackage(
        pn: PackageName,
        candidates: List[String]
    ) extends LookupError {
      def message: String =
        s"package ${pn.asString} is ambiguous in dependency tree: ${candidates.mkString(", ")}"
    }
    final case class MainNotFound(pn: PackageName) extends LookupError {
      def message: String =
        s"found no main expression in package ${pn.asString}"
    }
    enum Unavailable derives CanEqual {
      case Missing, External
      case Private(test: Option[Type])
    }
    final case class ValueNotFound(
        pn: PackageName,
        name: Bindable,
        reason: Unavailable,
        validJsonValues: List[Bindable]
    ) extends LookupError {
      def message: String = explain("eval", "show")

      def explain(command: String, showCommand: String): String = {
        val local = name.sourceCodeRepr
        val target = s"${pn.asString}::$local"
        val hint = s"Export $local or make it the final top-level value in ${pn.asString}."
        val problem = reason match {
          case Unavailable.Missing =>
            s"value $target not found among stable values for $command.\n" +
              s"Check the spelling. If $local is a private helper, optimization may have removed it.\n$hint"
          case Unavailable.External =>
            s"external $target is private. Export $local to select it with $command."
          case Unavailable.Private(test) =>
            val guidance =
              if (test.contains(Type.ProgTestType))
                s"$hint\nTo select $local as the package test, place it after all other Test and ProgTest values."
              else if (test.contains(Type.TestType))
                // Moving a plain Test to the end would break discovery if
                // the package also defines a ProgTest.
                s"Export $local to select it directly. The last Test is also selectable when the package has no ProgTest."
              else hint
            s"value $target is private and is not a stable value for $command.\n$guidance"
        }
        s"$problem\nList exports, test and main with '$showCommand --summary --package ${pn.asString}'."
      }
    }
    final case class MissingExternal(pn: PackageName, name: Bindable) extends LookupError {
      def message: String =
        s"no evaluator implementation for external ${pn.asString}::${name.sourceCodeRepr}"
    }
    final case class ValueNotEvaluatable(
        pn: PackageName,
        name: Bindable
    ) extends LookupError {
      def message: String =
        s"could not evaluate ${pn.asString}::${name.sourceCodeRepr}"
    }
    final case class PackageUnavailableInScope(
        pn: PackageName,
        scope: String
    ) extends LookupError {
      def message: String =
        s"package ${pn.asString} not found in scope $scope"
    }
    final case class Internal(msg: String) extends LookupError {
      def message: String = msg
    }
  }

  final case class ScopeData[K](
      packages: PackageMap.Typed[Any],
      depForPackage: PackageName => Option[K]
  )

  private[bosatsu] def fromScopes[K: Ordering](
      root: K,
      scopes: SortedMap[K, ScopeData[K]],
      renderScope: K => String,
      externalFor: (K, PackageName, Bindable) => Option[FfiCall]
  )(implicit ec: Par.EC): LibraryEvaluation[K] =
    new LibraryEvaluation(root, scopes, renderScope, Externals.empty, Some(externalFor))

  def fromPackageMap[T](
      pm: PackageMap.Typed[T],
      externals: Externals
  )(implicit ec: Par.EC): LibraryEvaluation[Unit] = {
    val data =
      ScopeData[Unit](
        packages = PackageMap.toAnyTyped(pm),
        depForPackage = _ => Some(())
      )

    new LibraryEvaluation[Unit](
      rootScope = (),
      scopes = SortedMap(() -> data)(using Ordering.Unit),
      renderScope = _ => "root",
      externals = externals,
      scopedExternals = None
    )(using Ordering.Unit, ec)
  }

  def apply(
      root: DecodedLibraryWithDeps[Algo.Blake3],
      externals: Externals
  )(implicit ec: Par.EC): LibraryEvaluation[(Name, Version)] = {
    type ScopeKey = (Name, Version)
    given Ordering[ScopeKey] = Ordering.Tuple2

    def loop(
        todo: List[DecodedLibraryWithDeps[Algo.Blake3]],
        acc: SortedMap[ScopeKey, ScopeData[ScopeKey]]
    ): SortedMap[ScopeKey, ScopeData[ScopeKey]] =
      todo match {
        case Nil          => acc
        case head :: tail =>
          if (acc.contains(head.nameVersion)) loop(tail, acc)
          else {
            val data = ScopeData(
              packages = head.lib.implementations,
              depForPackage = pn => head.depFor(pn).map(_.nameVersion)
            )
            loop(
              head.deps.values.toList ::: tail,
              acc.updated(head.nameVersion, data)
            )
          }
      }

    val scopes =
      loop(root :: Nil, SortedMap.empty[ScopeKey, ScopeData[ScopeKey]])

    new LibraryEvaluation[ScopeKey](
      rootScope = root.nameVersion,
      scopes = scopes,
      renderScope = { case (name, version) =>
        s"${name.name}:${version.render}"
      },
      externals = externals,
      scopedExternals = None
    )
  }
}
