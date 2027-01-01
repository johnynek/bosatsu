package dev.bosatsu

import cats.data.NonEmptyList
import cats.syntax.all.*
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.rankn.{ProofSearch, SubtypeProof, Type, TypeEnv}

/** None uses the built-in runners. An empty test list disables tests.
  * An empty main list leaves named mains unconstrained. Only native
  * builds request the implicit Prog main runner.
  */
final case class EntryPoints(
    configuredTestTypes: Option[List[Type]],
    configuredMainTypes: Option[List[Type]]
) derives CanEqual {
  def testTypes: List[Type] = configuredTestTypes.getOrElse(EntryPoints.standardTests)
  def mainTypes: List[Type] = configuredMainTypes.getOrElse(List(Type.ProgMainType))
  def configured: List[Type] =
    configuredTestTypes.toList.flatten ::: configuredMainTypes.toList.flatten

  // Keep the selected private lets through source lint and typed dead code
  // elimination. The ordinary roots remain available to eval and show.
  def extraRoots[A](pack: Package.Typed[A], scope: EntryPoints.Scope): List[Bindable] = {
    val test = configuredTestTypes match {
      case Some(entries) if entries.nonEmpty =>
        scope.test(pack, entries) match {
          case Right(value) => value.map(_.name).toList
          case Left(err)    => err.roots
        }
      case _ => Nil
    }
    if (mainTypes.isEmpty) test
    else scope.main(pack, mainTypes).map(_._1).toList ::: test
  }
}

object EntryPoints {
  def apply(configuredTestTypes: Option[List[Type]], mainTypes: List[Type]): EntryPoints =
    new EntryPoints(configuredTestTypes, Some(mainTypes))

  val standardTests: List[Type] = List(Type.TestType, Type.ProgTestType)
  val default: EntryPoints = EntryPoints(None, Nil)

  def parse(input: String): Either[String, Type] =
    Type.fullyResolvedParser.parseAll(input.trim)
      .leftMap(_ => s"expected a fully qualified entry type, found '$input'")

  def render(tpe: Type): String =
    Type.fullyResolvedDocument.document(tpe).renderWideStream.mkString

  def forPackage[A](pack: Package.Typed[A]): Scope =
    new Scope(pack.imports.foldMap(_.pack.exportedTypeEnv) ++ pack.types)

  // The root can refer to a sibling alias even if a particular source has
  // no reason to import it. Keep private versions in transitive dependencies
  // out of this scope.
  def forRoot[A](packs: PackageMap.Typed[A], interfaces: => List[Package.Interface]): Scope =
    new Scope({
      val deps = interfaces.foldLeft(TypeEnv.empty: TypeEnv[Kind.Arg]) { (env, iface) =>
        env ++ iface.exportedTypeEnv
      }
      packs.toMap.valuesIterator.foldLeft(deps)(_ ++ _.types)
    })

  final case class SelectedTest[+A](
      name: Bindable,
      recursion: RecursionKind,
      expr: TypedExpr[A],
      entry: Type
  )

  /** One lookup environment per scope. Proof search and replay share kind
    * information across the bindings in one discovery pass.
    */
  final class Scope(environment: => TypeEnv[Kind.Arg]) {
    private lazy val env = environment
    // A source with no Predef references loses its implicit import during
    // compilation. A polymorphic binding can still instantiate to Test.
    // Restore the declaration for proof search and replay, without making
    // any new names visible to explicit entry type validation.
    private lazy val proofEnv =
      if (env.hasTypeConst(Type.TestType.tpe)) env
      else PackageMap.predefCompiled.types.getType(Type.TestType)
        .fold(env)(env.addDefinedType(_))
    private lazy val search = new ProofSearch(proofEnv)
    private lazy val checker = new SubtypeProof.Checker(proofEnv)

    private lazy val kindOf = {
      val kinds = Type.builtInKinds ++ env.toKindMap
      Type.kindOf[String](
        v => s"unbound variable ${v.name}",
        _ => "invalid type application",
        (_, _, _) => "type argument has the wrong kind",
        tc => kinds.get(tc.tpe.toDefined).toRight(s"unknown type ${render(tc)}")
      )
    }

    def validate(entries: List[Type]): Either[String, Unit] =
      entries.traverse_ { entry =>
        // The fully resolved parser also reads compiler diagnostics. Metas
        // and skolems have kinds, but neither denotes a closed runner type.
        val checked = for {
          kind <- kindOf(entry)
          _ <- Either.cond(kind == Kind.Type, (), "expected kind *")
          _ <- Either.cond(
            Type.freeTyVars(entry :: Nil).isEmpty && Type.metaTvs(entry :: Nil).isEmpty,
            (),
            "expected a closed type without skolems or metavariables"
          )
        } yield ()
        checked.leftMap(err => s"invalid entry ${render(entry)}: $err")
      }

    def accepts(actual: Type, entry: Type): Boolean =
      actual.sameAs(entry) || {
        // Distinct nominal constructors cannot be related by subsumption.
        // A quantified variable at the head, or an alias, needs the full
        // judgment. In particular, do not compare type arguments by hand.
        val distinct = (Type.rootConst(actual), Type.rootConst(entry)) match {
          case (Some(a), Some(b)) if a != b =>
            env.getTypeAlias(a).isEmpty && env.getTypeAlias(b).isEmpty
          case _ => false
        }
        !distinct && search.subtype(actual, entry, Map.empty).exists { proof =>
          checker.validate(proof, actual, entry, Map.empty).isRight
        }
      }

    def first(actual: Type, entries: List[Type]): Option[Type] =
      entries.find(accepts(actual, _))

    // Last binding, first matching runner. Return its input type, since the
    // value may have a strictly more specific type than the runner accepts.
    def main[A](pack: Package.Typed[A], entries: List[Type]): Option[(Bindable, Type)] =
      pack.lets.reverse.collectFirstSome { case (name, _, expr) =>
        first(expr.getType, entries).map(name -> _)
      }

    def namedTest[A](
        pack: Package.Typed[A],
        bindable: Bindable,
        entries: List[Type]
    ): Option[SelectedTest[A]] =
      pack.lets.collectFirstSome { case (name, rec, expr) =>
        if (name == bindable) first(expr.getType, entries).map(SelectedTest(name, rec, expr, _))
        else None
      }

    def builtin[A](selected: SelectedTest[A]): Option[Package.TestEntry[A]] = {
      val SelectedTest(name, rec, expr, tpe) = selected
      if (accepts(tpe, Type.TestType)) Some(Package.TestEntry.PlainTest(name, rec, expr))
      else if (accepts(tpe, Type.ProgTestType)) Some(Package.TestEntry.ProgTest(name, rec, expr))
      else None
    }

    def builtinTest[A](
        pack: Package.Typed[A],
        entries: List[Type]
    ): Either[Package.TestDiscoveryError, Option[Package.TestEntry[A]]] =
      test(pack, entries).flatMap(_.traverse { value =>
        builtin(value).toRight(Package.TestDiscoveryError.InvalidEntry(
          pack.name, value.name :: Nil, s"no built-in test runner for ${render(value.entry)}"
        ))
      })

    def test[A](
        pack: Package.Typed[A],
        entries: List[Type]
    ): Either[Package.TestDiscoveryError, Option[SelectedTest[A]]] = {
      if (entries.isEmpty) Right(None)
      else discoverTest(pack, entries)
    }

    // When discovery is enabled across multiple roots, none of the
    // configured runners may be visible in this one. Still diagnose a
    // standard test that would otherwise be silently dropped.
    private[bosatsu] def discoverTest[A](
        pack: Package.Typed[A],
        entries: List[Type]
    ): Either[Package.TestDiscoveryError, Option[SelectedTest[A]]] = {
      import Package.TestDiscoveryError.*
      val custom = entries != standardTests
      var selected = Option.empty[SelectedTest[A]]
      var after = List.empty[Bindable]
      var excluded = Option.empty[InvalidEntry]
      // Only plain tests following the last runner violate ordering. A
      // later runner replaces the previous one and starts a fresh suffix.
      pack.lets.foreach { case (name, rec, expr) =>
        val actual = expr.getType
        first(actual, entries) match {
          case Some(Type.TestType) if selected.exists(_.entry != Type.TestType) =>
            after = name :: after
          case Some(tpe) =>
            selected = Some(SelectedTest(name, rec, expr, tpe))
            after = Nil
          case None if custom && excluded.isEmpty =>
            excluded = first(actual, standardTests).map { t =>
              InvalidEntry(pack.name, name :: Nil,
                s"${name.sourceCodeRepr} is a ${render(t)} test excluded by the test types")
            }
          case None => ()
        }
      }
      val ordering = for {
        test <- selected
        late <- NonEmptyList.fromList(after.reverse)
      } yield {
        if (test.entry == Type.ProgTestType)
          PlainTestAfterProgTest(pack.name, test.name, late)
        else
          InvalidEntry(pack.name, test.name :: late.toList,
            s"found Test after ${render(test.entry)} ${test.name.sourceCodeRepr}: " +
              late.toList.map(_.sourceCodeRepr).mkString(", "))
      }
      excluded.orElse(ordering).toLeft(selected)
    }
  }
}
