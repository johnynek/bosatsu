package dev.bosatsu

import cats.data.NonEmptyList
import cats.syntax.all._
import dev.bosatsu.Identifier.Constructor
import dev.bosatsu.rankn.{DefinedType, Type, TypeEnv}
import scala.collection.immutable.SortedSet

/** The `Bosatsu/Lazy` and `Bosatsu/Eval` type declarations that the recursion
  * check trusts by name.
  *
  * `TypedExprRecursionCheck` reads the type parameter of `Lazy` and of `Eval`
  * as content: a value that a generic function gets out of a `Lazy[a]` or an
  * `Eval[a]` held in the recur target is smaller than the target. That is a
  * fact about the core declarations (see `TrustedForceProjection.lean` and
  * `TrustedEvalProjection.lean` in `lean_proofs`), not about the names. A
  * struct named `Lazy` that holds a function of a second type parameter
  * hands its caller's argument back, and a loop through it never ends.
  *
  * So the compiler establishes that these names mean the core types, as it
  * does for [[Int64Intrinsics]]. Library builds reject `Bosatsu/` packages
  * outside the core library. Loose compilation (`tool` commands,
  * `compile-packages` and `emit-c`) has no library identity. There, every
  * package with one of these names must pass `checkPackage` when it is
  * type-checked from source (`PackageCustoms`) or decoded from an artifact
  * (`ProtoConverter.packagesFromProto`), and every such interface must pass
  * `checkInterface` when it is decoded. The recursion check itself also
  * asks `trustsContent`, which reads the declaration that the package it is
  * checking can see.
  *
  * The checks cover type declarations only. `Lazy` is an external type, so
  * what its values do is up to the externals that make and force them. An
  * external is a trust point in every package: the recursion check makes no
  * claim about a program with an external that is not what its declaration
  * says.
  */
object RecursionTrustedTypes {

  /** A type as the core library declares it. With no constructors it is an
    * `external type`. Each constructor comes with its type as a function,
    * whose universals are the type's parameters and the constructor's
    * existentials.
    */
  final case class TypeSpec(
      name: TypeName,
      params: List[(Type.Var.Bound, Kind.Arg)],
      constructors: List[(Constructor, Type)]
  )

  /** The types of one package that must match the core library */
  final case class PackageSpec(
      name: PackageName,
      types: NonEmptyList[TypeSpec]
  ) {
    val typeNames: SortedSet[TypeName] =
      types.toList.map(_.name).to(SortedSet)
  }

  private val a = Type.Var.Bound("a")
  private val b = Type.Var.Bound("b")
  private val ta: Type = Type.TyVar(a)
  private val tb: Type = Type.TyVar(b)

  // A constructor of a spec: its name, existentials and fields
  private type ConstructorDecl =
    (String, List[Type.Var.Bound], NonEmptyList[Type])

  // Each of the trusted types has one covariant parameter, `a`.
  private def typeSpec(
      const: Type.Const.Defined,
      constructors: List[ConstructorDecl]
  ): TypeSpec = {
    val result = Type.apply1(Type.TyConst(const), ta)
    TypeSpec(
      const.name,
      (a, Kind.Type.co) :: Nil,
      constructors.map { case (name, exists, fields) =>
        (
          Constructor(name),
          Type.forAll((a :: exists).map((_, Kind.Type)), Type.Fun(fields, result))
        )
      }
    )
  }

  /** `Bosatsu/Lazy::Lazy` */
  val lazyConst: Type.Const.Defined =
    Type.Const.Defined(
      ReservedPackage.Lazy.name,
      ReservedPackage.Lazy.typeName("Lazy")
    )

  /** `Bosatsu/Eval::Eval` */
  val evalConst: Type.Const.Defined =
    Type.Const.Defined(
      ReservedPackage.Eval.name,
      ReservedPackage.Eval.typeName("Eval")
    )

  // `Eval` is made of this type, which the package does not export.
  private val leafConst: Type.Const.Defined =
    Type.Const.Defined(evalConst.packageName, TypeName(Constructor("Leaf")))

  private def lazyOf(t: Type): Type =
    Type.apply1(Type.TyConst(lazyConst), t)
  private def evalOf(t: Type): Type =
    Type.apply1(Type.TyConst(evalConst), t)

  private val lazyType: TypeSpec = typeSpec(lazyConst, Nil)

  private val leafType: TypeSpec =
    typeSpec(
      leafConst,
      List(
        ("Done", Nil, NonEmptyList.one(ta)),
        ("LazyLeaf", Nil, NonEmptyList.one(lazyOf(ta))),
        ("Always", Nil, NonEmptyList.one(Type.Fun(Type.UnitType, ta)))
      )
    )

  private val evalType: TypeSpec =
    typeSpec(
      evalConst,
      List(
        ("Pure", Nil, NonEmptyList.one(Type.apply1(Type.TyConst(leafConst), ta))),
        ("FlatMap", b :: Nil, NonEmptyList.of(evalOf(tb), Type.Fun(tb, evalOf(ta))))
      )
    )

  private val lazySpec: PackageSpec =
    PackageSpec(lazyConst.packageName, NonEmptyList.one(lazyType))

  private val evalSpec: PackageSpec =
    PackageSpec(evalConst.packageName, NonEmptyList.of(leafType, evalType))

  private def specOf(pack: PackageName): Option[PackageSpec] =
    if (pack === lazySpec.name) Some(lazySpec)
    else if (pack === evalSpec.name) Some(evalSpec)
    else None

  private def sameParams(dt: DefinedType[Kind.Arg], spec: TypeSpec): Boolean =
    dt.annotatedTypeParams.map(_._2) === spec.params.map(_._2)

  private def sameConstructors(dt: DefinedType[Kind.Arg], spec: TypeSpec): Boolean =
    (dt.constructors.lengthCompare(spec.constructors.length) == 0) &&
      dt.constructors.iterator.zip(spec.constructors.iterator).forall {
        case (found, (name, tpe)) =>
          (found.name === name) && dt.fnTypeOf(found).sameAs(tpe)
      }

  // What the declaring package holds
  private def isCoreDeclaration(dt: DefinedType[Kind.Arg], spec: TypeSpec): Boolean =
    sameParams(dt, spec) && sameConstructors(dt, spec)

  // An interface shows a type exported without its constructors as opaque,
  // which it cannot tell from an external type.
  private def isVisibleCoreDeclaration(
      dt: DefinedType[Kind.Arg],
      spec: TypeSpec
  ): Boolean =
    sameParams(dt, spec) && (dt.isOpaque || sameConstructors(dt, spec))

  /** Whether the recursion check may read the first type parameter of
    * `const` as content: `const` is `Lazy` or `Eval`, and `env` declares it
    * as the core library does.
    *
    * `env` is one package's view. The package that declares the type sees
    * the whole declaration. Any other package sees `Eval` without its
    * constructors, which is the opaque view of the core declaration. That
    * holds also for a package that imports neither type and gets its values
    * from the types of a dependency: a package whose exports mention a type
    * exposes the package that declares it, and the view includes what the
    * dependencies expose.
    *
    * The opaque view does not show the constructors. That is why the
    * declaring package is also checked wherever it is compiled or decoded.
    */
  def trustsContent(const: Type.Const, env: TypeEnv[Kind.Arg]): Boolean = {
    def sameAsCore(trusted: Type.Const.Defined, spec: TypeSpec): Boolean =
      env
        .getType(trusted.packageName, trusted.name)
        .exists(isVisibleCoreDeclaration(_, spec)) &&
        env.getTypeAlias(trusted.packageName, trusted.name).isEmpty

    if (const == lazyConst) sameAsCore(lazyConst, lazyType)
    else if (const == evalConst) sameAsCore(evalConst, evalType)
    else false
  }

  /** The types of `spec` that a package or interface declares differently
    * from the core library: as another type, or as an alias.
    */
  final case class Mismatch(spec: PackageSpec, types: NonEmptyList[TypeSpec]) {
    def packageName: PackageName = spec.name

    private def showType(t: Type): String =
      TypeRenderer.render(
        t,
        TypeRenderer.Context(spec.name, spec.typeNames),
        80
      )

    private def describe(t: TypeSpec): String = {
      val name = t.name.asString
      val params = t.params
        .map { case (v, arg) => s"${v.name}: ${Kind.argDoc(arg).render(80)}" }
        .mkString("[", ", ", "]")
      t.constructors match {
        case Nil => s"$name must be declared `external type $name$params`"
        case constructors =>
          constructors
            .map { case (cons, tpe) =>
              s"\n      ${cons.sourceCodeRepr}: ${showType(tpe)}"
            }
            .mkString(
              s"$name must be declared `enum $name$params` with the constructors",
              "",
              ""
            )
      }
    }

    def message: String = {
      val pack = spec.name.asString
      types.iterator
        .map(t => "\n  - " + describe(t))
        .mkString(
          s"$pack must match the core library, because the recursion check relies on these declarations by name:",
          "",
          s"\nUse $pack from the core library instead of defining it."
        )
    }
  }

  /** Check the types of the package `name`, type-checked from source or
    * decoded from an artifact. A type of the spec that the package does not
    * declare is not a mismatch.
    */
  def checkPackage(
      name: PackageName,
      types: TypeEnv[Kind.Arg]
  ): Option[Mismatch] =
    specOf(name).flatMap { spec =>
      val wrong = spec.types.filter { t =>
        !(types.getType(spec.name, t.name).forall(isCoreDeclaration(_, t)) &&
          types.getTypeAlias(spec.name, t.name).isEmpty)
      }
      NonEmptyList.fromList(wrong).map(Mismatch(spec, _))
    }

  /** Check the exports of the decoded interface of the package `name`. An
    * interface cannot distinguish an external type from a type exported
    * without constructors, so this checks the visible shape. checkPackage
    * covers the implementation wherever it enters a compilation.
    */
  def checkInterface(
      name: PackageName,
      exports: List[ExportedName[Referant[Kind.Arg]]]
  ): Option[Mismatch] =
    specOf(name).flatMap { spec =>
      def differs(t: TypeSpec): Boolean = {
        val const = Type.Const.Defined(spec.name, t.name)
        // A type exported with its constructors shows them all.
        def wrong(dt: DefinedType[Kind.Arg]): Boolean =
          (dt.toTypeConst == const) && !isVisibleCoreDeclaration(dt, t)

        exports.exists { exp =>
          exp.tag match {
            case Referant.DefinedT(dt)       => wrong(dt)
            case Referant.Constructor(dt, _) => wrong(dt)
            case Referant.TypeAliasT(ta)     => ta.toTypeConst == const
            case Referant.Value(_)           => false
          }
        }
      }

      NonEmptyList.fromList(spec.types.filter(differs)).map(Mismatch(spec, _))
    }
}
