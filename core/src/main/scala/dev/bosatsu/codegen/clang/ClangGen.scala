package dev.bosatsu.codegen.clang

import dev.bosatsu.matchless.ApplyArgs.{applyArgs, recoverTopLevelLambda}
import dev.bosatsu.matchless.Expr.{canonicalLambda, hasSideEffect, isIdentity}
import dev.bosatsu.matchless.{IntLoop, SplitProducts, StringLoop, StringWindow}
import ProductValues.Worker
import dev.bosatsu.matchless
import cats.{Eval, Functor, Monad, Order, Show, Traverse}
import cats.data.{StateT, EitherT, NonEmptyList, Chain}
import java.math.BigInteger
import java.nio.charset.StandardCharsets
import dev.bosatsu.codegen.{CompilationNamespace, CompilationSource, Idents}
import dev.bosatsu.rankn.{DataRepr, Type}
import dev.bosatsu.{
  Identifier,
  InSetCompiler,
  Lit,
  Package,
  PackageName,
  Predef,
  TypeName
}
import dev.bosatsu.matchless.Expr
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.hashing.{Algo, HashValue}
import org.typelevel.paiges.Doc
import scala.collection.immutable.{SortedMap, SortedSet, VectorMap}

import cats.syntax.all._

import ClangGen.Error
import Code.{DeclareVar, IfElse, IntLiteral, TypeIdent, block}

class ClangGen[K](ns: CompilationNamespace[K], specializeIntLoops: Boolean) {
  def this(ns: CompilationNamespace[K]) = this(ns, specializeIntLoops = true)

  given Show[K] = ns.keyShow
  // (function ident, isClosure, arity)
  type DirectFnRef = (Code.Ident, Boolean, Int)
  def generateExternalsStub: SortedMap[String, Doc] =
    ExternalResolver.stdExternals.generateExternalsStub

  /** The stub headers for the externals a program has to supply itself.
    *
    * The C runtime ships the headers of the externals it implements, and
    * defines some of those externals in them, inline. A stub for one of those
    * packages, written next to the generated C, would be found first and
    * declare functions that the runtime's library does not export.
    */
  def generateSuppliedExternalsStub: SortedMap[String, Doc] = {
    val shipped = ExternalResolver.FromJvmExternals.names.iterator.map {
      case (_, pack, _) => ExternalResolver.stdExtFileName(pack)
    }.toSet
    generateExternalsStub.filterNot { case (header, _) => shipped(header) }
  }

  trait ExternalResolver {
    def names: Iterable[(K, PackageName, SortedSet[Bindable])]
    def apply(
        key: K,
        p: PackageName,
        b: Bindable
    ): Option[(Code.Include, Code.Ident, Int)]

    final def filter(
        keep: (K, PackageName, Bindable) => Boolean
    ): ExternalResolver = {
      val underlying = this
      new ExternalResolver {
        def names: Iterable[(K, PackageName, SortedSet[Bindable])] =
          underlying.names.map { case (k, pack, values) =>
            (k, pack, values.filter(keep(k, pack, _)))
          }

        def apply(
            k: K,
            pack: PackageName,
            name: Bindable
        ): Option[(Code.Include, Code.Ident, Int)] =
          if (keep(k, pack, name)) underlying(k, pack, name) else None
      }
    }

    final def generateExternalsStub: SortedMap[String, Doc] = {
      val includes = Code.Include.quote("bosatsu_runtime.h") :: Nil

      def toStmt(cIdent: Code.Ident, arity: Int): Code.Statement = {
        val args = Idents.allSimpleIdents.take(arity).map { nm =>
          Code.Param(Code.TypeIdent.BValue, Code.Ident(nm))
        }
        Code.DeclareFn(Nil, Code.TypeIdent.BValue, cIdent, args.toList, None)
      }

      val line2 = Doc.hardLine + Doc.hardLine
      val includeRuntime =
        Doc.intercalate(Doc.hardLine, includes.map(Code.toDoc))

      val declarations: List[(String, Code.Ident, Int)] =
        names.iterator.flatMap { case (k, p, binds) =>
          binds.iterator
            .flatMap { n =>
              apply(k, p, n)
            }
            .map { case (include, ident, arity) =>
              (include.filename, ident, arity)
            }
        }.toList

      val byHeader = declarations.groupBy(_._1).toList
      SortedMap.from(byHeader.map { case (header, entries) =>
        val unique = entries
          .map { case (_, ident, arity) => (ident, arity) }
          .distinctBy { case (ident, arity) => (ident.name, arity) }
          .sortBy { case (ident, arity) => (ident.name, arity) }
        header -> (includeRuntime +
          line2 +
          Doc.intercalate(
            line2,
            unique.map { case (ident, arity) =>
              Code.toDoc(toStmt(ident, arity))
            }
          ))
      })
    }

  }

  object ExternalResolver {
    final case class NativeBinding(
        implementationIdentity: HashValue[Algo.Sha256],
        header: String,
        cSymbol: Option[String]
    )

    def stdExtFileName(pn: PackageName): String =
      s"${Idents.escape("bosatsu_ext_", ns.identOf(ns.rootKey, pn).mkString_("/"))}.h"

    def stdExternals: ExternalResolver = {

      val keyedExt = ns.externals
      val extMap = keyedExt.iterator.flatMap { case (k, allExt) =>
        allExt.iterator.map { case (p, vs) =>
          val fileName = ExternalResolver.stdExtFileName(p)

          val fns = vs.iterator.map { case (n, tpe) =>
            val cIdent = generatedName(ns.rootKey, p, n)
            n -> (cIdent, Type.Fun.arity(tpe))
          }.toMap

          (k, p) -> (Code.Include.quote(fileName), fns)
        }
      }.toMap

      new ExternalResolver {
        lazy val names: Iterable[(K, PackageName, SortedSet[Bindable])] =
          (for {
            kPmap <- keyedExt.iterator
            (k, pmap) = kPmap
            packBinds <- pmap.iterator
            (pack, binds) = packBinds
            bindSet = binds.iterator.map(_._1).to(SortedSet)
          } yield (k, pack, bindSet)).to(LazyList)

        def apply(
            k: K,
            p: PackageName,
            b: Bindable
        ): Option[(Code.Include, Code.Ident, Int)] =
          for {
            (include, inner) <- extMap.get((k, p))
            (ident, arity) <- inner.get(b)
          } yield (include, ident, arity)
      }
    }

    /** Build a resolver for native providers whose hashes were verified by the
      * runtime loader. A type's resolved package owner is part of its ABI
      * identity: checked package ownership fixes the interface and layout used
      * when that nominal type was lowered.
      */
    def nativeBindings(
        bindings: List[((K, PackageName, Bindable), NativeBinding)]
    ): Either[Error, ExternalResolver] = {
      type ExternalKey = (K, PackageName, Bindable)
      type ResolvedType = (K, PackageName, TypeName)

      val keyOrdering = Ordering.Tuple3(using
        ns.keyOrder,
        Ordering[PackageName],
        Identifier.Bindable.bindableOrdering
      )
      val bindingMap = SortedMap.from(bindings)(using keyOrdering)
      if (bindings.exists(_._1._2.isPredef))
        Left(
          Error.NativeBindingConflict(
            "Predef externals use the existing runtime contract"
          )
        )
      else if (bindingMap.size != bindings.size)
        Left(
          Error.NativeBindingConflict(
            "duplicate scoped native external mapping"
          )
        )
      else {
        val declarations = (for {
          (key, packages) <- ns.externals.iterator
          packageName <- packages.keysIterator.toList.sorted
          (name, tpe) <- packages(packageName).sortBy(_._1)(using
            Identifier.Bindable.bindableOrdering
          )
        } yield ((key, packageName, name), tpe)).toList

        val declarationMap = SortedMap.from(declarations)(using keyOrdering)
        if (declarationMap.size != declarations.size)
          Left(
            Error.NativeBindingConflict("duplicate scoped external declaration")
          )
        else {
          val missingDeclarations =
            bindingMap.keysIterator.find(key => !declarationMap.contains(key))
          missingDeclarations match {
            case Some((key, packageName, name)) =>
              Left(
                Error.NativeBindingConflict(
                  show"native provider for ${Show[K].show(key)}:$packageName::${name.sourceCodeRepr} " +
                    "has no external declaration in that scope"
                )
              )
            case None =>
              val predef =
                stdExternals.filter((_, packageName, _) => packageName.isPredef)
              val predefSymbols = predef.names.iterator.flatMap {
                case (key, packageName, names) =>
                  names.iterator.flatMap(name =>
                    predef(key, packageName, name).map(_._2.name)
                  )
              }.toSet
              // allValues holds the values retained after tree shaking, keyed by
              // their exact scopes (library keys give version-qualified names).
              // Each may emit an accessor, a static cache and an initializer at
              // file scope.
              val generatedValueSymbols = allValues.keysIterator.flatMap {
                case (k, p, b) =>
                  Iterator(
                    generatedName(k, p, b),
                    staticValueIdent(k, p, b),
                    constructorIdent(k, p, b)
                  )
                    .map(_.name)
              }.toSet

              // Both emit modes define main, and every counter-named helper
              // (lifted functions, static strings, locals) starts with the
              // compiler-private prefix, so a prefix check covers names that
              // depend on the rendering order.
              def occupiedBy(symbol: String): Option[String] =
                if (symbol == "main") Some("the emitted C entry point")
                // Native functions are declared at file scope, where C
                // reserves every leading underscore for the implementation.
                else if (symbol.startsWith("_")) Some("the C implementation")
                else if (symbol.startsWith("bsts_c_"))
                  Some("compiler-private generated C helpers")
                else if (predefSymbols.contains(symbol))
                  Some("the implicit Predef runtime")
                else if (generatedValueSymbols.contains(symbol))
                  Some("an emitted Bosatsu value")
                else None

              final case class ResolvedNative(
                  key: ExternalKey,
                  binding: NativeBinding,
                  include: Code.Include,
                  ident: Code.Ident,
                  arity: Int,
                  tpe: Type,
                  resolvedTypes: List[ResolvedType]
              )

              def resolvedTypes(key: K, tpe: Type): List[ResolvedType] =
                Type.constantsOf(tpe).map { constant =>
                  val defined = constant.toDefined
                  (
                    ns.depFor(key, defined.packageName),
                    defined.packageName,
                    defined.name
                  )
                }

              val resolved = bindingMap.iterator.map { case (key, binding) =>
                val tpe = declarationMap(key)
                val (scope, packageName, name) = key
                val ident = binding.cSymbol.fold(
                  generatedName(ns.rootKey, packageName, name)
                )(
                  Code.Ident(_)
                )
                ResolvedNative(
                  key,
                  binding,
                  Code.Include.quote(binding.header),
                  ident,
                  Type.Fun.arity(tpe),
                  tpe,
                  resolvedTypes(scope, tpe)
                )
              }.toList

              def sameResolvedTypes(
                  left: List[ResolvedType],
                  right: List[ResolvedType]
              ): Boolean =
                left.length == right.length && left.zip(right).forall {
                  case (
                        (leftScope, leftPackage, leftName),
                        (rightScope, rightPackage, rightName)
                      ) =>
                    ns.keyOrder.equiv(leftScope, rightScope) &&
                    Ordering[PackageName].equiv(leftPackage, rightPackage) &&
                    Ordering[TypeName].equiv(leftName, rightName)
                }

              def sameAbi(
                  left: ResolvedNative,
                  right: ResolvedNative
              ): Boolean =
                left.arity == right.arity && left.tpe.sameAs(right.tpe) &&
                  sameResolvedTypes(left.resolvedTypes, right.resolvedTypes)

              // Check the effective symbol, so a default standard name gets the
              // same check as an explicit alias.
              val occupiedSymbolConflict = resolved.iterator
                .flatMap { value =>
                  val symbol = value.ident.name
                  occupiedBy(symbol).map(owner =>
                    show"C symbol $symbol is already owned by $owner"
                  )
                }
                .nextOption()

              val conflicts = occupiedSymbolConflict.orElse(
                resolved
                  .groupBy(_.ident.name)
                  .toList
                  .sortBy(_._1)
                  .iterator
                  .flatMap { case (symbol, sameSymbol) =>
                    val first = sameSymbol.head
                    sameSymbol.iterator.drop(1).collectFirst {
                      case other
                          if first.binding.implementationIdentity.hex !=
                            other.binding.implementationIdentity.hex =>
                        show"C symbol $symbol is assigned to distinct verified native implementations"
                      case other if !sameAbi(first, other) =>
                        show"C symbol $symbol has incompatible scoped external declarations"
                    }
                  }
                  .nextOption()
              )

              conflicts match {
                case Some(message) => Left(Error.NativeBindingConflict(message))
                case None          =>
                  val resolvedMap = SortedMap.from(
                    resolved.map(value => value.key -> value)
                  )(using
                    keyOrdering
                  )
                  val nameOrdering = Ordering.Tuple2(using
                    ns.keyOrder,
                    Ordering[PackageName]
                  )
                  val nativeNames = resolved.foldLeft(
                    SortedMap.empty[(K, PackageName), SortedSet[Bindable]](using
                      nameOrdering
                    )
                  ) { (acc, value) =>
                    val (key, packageName, name) = value.key
                    val pair = key -> packageName
                    acc.updated(
                      pair,
                      acc.getOrElse(
                        pair,
                        SortedSet.empty[Bindable](using
                          Identifier.Bindable.bindableOrdering
                        )
                      ) + name
                    )
                  }

                  Right(new ExternalResolver {
                    def names: Iterable[(K, PackageName, SortedSet[Bindable])] =
                      nativeNames.iterator.map {
                        case ((key, packageName), binds) =>
                          (key, packageName, binds)
                      }.toList ::: predef.names.toList

                    def apply(
                        key: K,
                        packageName: PackageName,
                        name: Bindable
                    ): Option[(Code.Include, Code.Ident, Int)] =
                      resolvedMap
                        .get((key, packageName, name))
                        .map { value =>
                          (value.include, value.ident, value.arity)
                        }
                        .orElse(predef(key, packageName, name))
                  })
              }
          }
        }
      }
    }

    val FromJvmExternals: ExternalResolver =
      new ExternalResolver {
        def external(
            p: PackageName,
            bn: Bindable,
            arity: Int
        ) =
          (p -> bn) -> (
            Code.Include.quote(stdExtFileName(p)),
            generatedName(
              ns.rootKey,
              p,
              bn
            ),
            arity
          )

        val ext = Predef.jvmExternals.toMap.iterator
          .map { case ((p, n), ffi) =>
            external(p, n, ffi.arity)
          }
          .toMap[(PackageName, Identifier), (Code.Include, Code.Ident, Int)]

        lazy val names: Iterable[(K, PackageName, SortedSet[Bindable])] = {
          val sm = Predef.jvmExternals.toMap.iterator
            .map { case (pn, _) => pn }
            .toList
            .groupByNel(_._1)

          sm.map { case (k, vs) =>
            (
              ns.rootKey,
              k,
              vs.toList.iterator
                .map { case (_, n) => n }
                .to(SortedSet)
            )
          }
        }
        def apply(k: K, p: PackageName, b: Bindable) = ext.get((p, b))
      }
  }

  val sortedEnv
      : Vector[NonEmptyList[(K, PackageName, List[(Bindable, Expr[K])])]] =
    Functor[Vector]
      .compose[NonEmptyList]
      .map(ns.topoSort.layers) { case (k, p) =>
        val exprs = for {
          pms <- ns.compiled.get(k).toList
          exprs <- pms.get(p).toList
          (b, expr) <- exprs
        } yield (b, recoverTopLevelLambda(expr))

        (k, p, exprs)
      }

  private val allValues: Impl.AllValues =
    sortedEnv.iterator
      .flatMap(_.iterator)
      .flatMap { case (k, p, vs) =>
        vs.iterator.map { case (b, e) =>
          (k, p, b) -> (e, generatedName(k, p, b))
        }
      }
      .toMap

  // Plan on the final, tree-shaken Matchless expressions. Resolve a global
  // in its originating dependency scope, just as directFn does.
  private val products = allValues.valuesIterator.map { case (expr, id) =>
    id -> SplitProducts.plan(expr)
  }.toMap

  private val (calls, workers) = {
    val results = products.flatMap { case (id, plan) =>
      plan.result.map(id -> _)
    }
    val selected = products.map { case (id, plan) =>
      id -> plan.directCalls { (k, p, b) =>
        val target = generatedName(ns.depFor(k, p), p, b)
        results.get(target).map(target -> _)
      }
    }
    val used = selected.valuesIterator.flatMap(_.valuesIterator).toSet
    (selected, used.iterator.map(id => id -> Worker(id, results(id))).toMap)
  }

  private val env = Impl.Env.impl
  private lazy val deps = {
    import env._
    val layouts =
      workers.valuesIterator.map(_.layout).toList.distinct.sortBy(_.size)
    layouts.traverse_(l => appendStatement(l.definition)) *>
      Traverse[Vector].compose[NonEmptyList].traverse_(sortedEnv) {
        case (k, pn, values) =>
          values.traverse_ { case (bindable, _) =>
            val id = generatedName(k, pn, bindable)
            renderTop(k, pn, bindable, products(id).expr)
          }
      }
  }

  private def render(
      res: env.T[Unit],
      externals: ExternalResolver
  ): Either[Error, Doc] = {
    import env.monadImpl
    env.run(allValues, externals, deps *> res)
  }

  // the Code.Ident should be a function with signature:
  // int run_main(BValue main_value, int argc, char** argv)
  def renderMain(
      pn: PackageName,
      value: Bindable,
      runner: Code.Ident
  ): Either[Error, Doc] =
    renderMain(pn, value, runner, ExternalResolver.stdExternals)

  def renderMain(
      pn: PackageName,
      value: Bindable,
      runner: Code.Ident,
      externals: ExternalResolver
  ): Either[Error, Doc] =
    render(env.renderMain(pn, value, runner), externals)

  def renderTests(
      values: List[(PackageName, Package.TestEntry[Any])]
  ): Either[Error, Doc] =
    renderTests(values, ExternalResolver.stdExternals)

  def renderTests(
      values: List[(PackageName, Package.TestEntry[Any])],
      externals: ExternalResolver
  ): Either[Error, Doc] =
    render(env.renderTests(values), externals)

  private def fullName(k: K, p: PackageName, b: Bindable): String =
    ns.identOf(k, p).mkString_("/") + "/" + b.sourceCodeRepr

  def generatedName(k: K, p: PackageName, b: Bindable): Code.Ident =
    Code.Ident(Idents.escape("bsts_glob_", fullName(k, p, b)))

  // A retained value's static cache and initializer use the same scoped full
  // name as its accessor. Emission and the native resolver's collision check
  // both call these, so the check follows what emission writes.
  private def staticValueIdent(k: K, p: PackageName, b: Bindable): Code.Ident =
    Code.Ident(Idents.escape("bsts_stat_", fullName(k, p, b)))

  private def constructorIdent(k: K, p: PackageName, b: Bindable): Code.Ident =
    Code.Ident(Idents.escape("bsts_init_", fullName(k, p, b)))

  private object Impl {
    type AllValues = Map[(K, PackageName, Bindable), (Expr[K], Code.Ident)]

    /** How the C runtime represents the variants of an enum, which it chooses
      * by the shape of the whole family: see the encodings documented in
      * bosatsu_runtime.h. Every node that builds or inspects a variant carries
      * the family's arities, so they all agree.
      */
    final class EnumLayout(family: DataRepr.EnumFamily) {
      import DataRepr.EnumFamily.{AllConstants, ManyBoxed, SingleBoxed}

      /** the variant number of a value of this enum, as a C int */
      def variantOf(value: Code.Expression): Code.Expression =
        family match {
          // the value is the variant number
          case AllConstants       => Code.TypeIdent.Int.cast(value)
          case SingleBoxed(boxed) =>
            RuntimeIdent("get_variant_tagless")(value, Code.IntLiteral(boxed))
          case ManyBoxed => RuntimeIdent("get_variant")(value)
        }

      /** a C boolean: is this value the given variant */
      def isVariant(value: Code.Expression, variant: Int): Code.Expression =
        family match {
          case AllConstants       => value =:= Code.IntLiteral(variant)
          case SingleBoxed(boxed) =>
            // only the variant with fields is a pointer, and the others
            // are constants: neither test reads memory
            if (variant == boxed) RuntimeIdent("bsts_is_tagless_boxed")(value)
            else value =:= constant(variant)
          case ManyBoxed =>
            RuntimeIdent("get_variant")(value) =:= Code.IntLiteral(variant)
        }

      /** a variant that has no fields */
      def constant(variant: Int): Code.Expression =
        family match {
          case AllConstants =>
            Code.TypeIdent.BValue.cast(Code.IntLiteral(variant))
          case SingleBoxed(_) | ManyBoxed =>
            // an immediate, which is never mistaken for a pointer
            RuntimeIdent("alloc_enum0")(Code.IntLiteral(variant))
        }

      /** the function, and its leading arguments, that allocates a variant with
        * arity > 0 fields
        */
      def allocator(
          variant: Int,
          arity: Int
      ): (Code.Ident, List[Code.Expression]) =
        family match {
          case SingleBoxed(boxed) if boxed == variant =>
            // Just the fields: no tag is stored. This allocates for every
            // arity, one included: Some(x) must not be x, since x can be
            // an immediate, or raw bits, that reads as another variant.
            (Code.Ident(s"alloc_tagless$arity"), Nil)
          case _ =>
            (Code.Ident(s"alloc_enum$arity"), Code.IntLiteral(variant) :: Nil)
        }

      /** read a field of a value known to be a variant with fields */
      def field(value: Code.Expression, index: Int): Code.Expression =
        family match {
          case SingleBoxed(_) =>
            RuntimeIdent("get_tagless_index")(value, Code.IntLiteral(index))
          case AllConstants | ManyBoxed =>
            RuntimeIdent("get_enum_index")(value, Code.IntLiteral(index))
        }
    }
    object EnumLayout {
      def of(famArities: List[Int]): EnumLayout =
        new EnumLayout(DataRepr.EnumFamily.fromArities(famArities))
    }

    trait Env {
      import matchless._

      type T[A]
      implicit val monadImpl: Monad[T]
      def run(
          pm: AllValues,
          externals: ExternalResolver,
          t: T[Unit]
      ): Either[Error, Doc]
      def appendStatement(stmt: Code.Statement): T[Unit]
      def error[A](e: => Error): T[A]
      def globalIdent(k: K, pn: PackageName, bn: Bindable): T[Code.Ident]
      def bind[A](
          bn: Bindable,
          directFn: Option[DirectFnRef]
      )(in: T[A]): T[A]
      def getBinding(bn: Bindable): T[Code.Ident]
      def bindAnon[A](idx: Long)(in: T[A]): T[A]
      def anonIdent(idx: Long): Code.Ident =
        Code.Ident(Idents.escape("bsts_c_a_", idx.toString))
      def getAnon(idx: Long): T[Code.Ident] = monadImpl.pure(anonIdent(idx))
      // a recursive function needs to remap the Bindable to the top-level mangling
      def recursiveName[A](
          fnName: Code.Ident,
          bn: Bindable,
          isClosure: Boolean,
          arity: Int
      )(in: T[A]): T[A]
      // used for temporary variables of type BValue
      def newLocalName(tag: String): T[Code.Ident]
      def newTopName(tag: String): T[Code.Ident]
      def directFn(
          k: K,
          p: PackageName,
          b: Bindable
      ): T[Option[(Code.Ident, Int)]]
      def directFn(b: Bindable): T[Option[DirectFnRef]]
      def inTop[A](k: K, p: PackageName, bn: Bindable)(ta: T[A]): T[A]
      def withLoopCalls(
          loop: Expr[K],
          initialized: Set[LocalAnonMut]
      )(body: T[Code.Statement]): T[Code.Statement]
      def preparedCall(
          fn: Expr[K],
          value: Code.ValueLike
      ): T[Option[Code.Ident]]
      def intPlan(block: LetMut[K]): T[Option[IntLoop.Plan[K]]]
      def withNative[A](bindings: Map[Code.Ident, T[Code.ValueLike]])(
          in: T[A]
      ): T[A]
      def boxed(id: Code.Ident): T[Code.ValueLike]
      def inFnStatement[A](in: T[A]): T[A]
      def currentTop: T[Option[(K, PackageName, Bindable)]]
      def staticValueName(k: K, p: PackageName, b: Bindable): T[Code.Ident]
      def constructorFn(k: K, p: PackageName, b: Bindable): T[Code.Ident]
      def staticStringLiteral(s: String): T[Code.ValueLike]
      // A literal whose value has to be allocated: build it once, on first
      // use, and return the expression that reads it.
      def staticLiteral(lit: Lit)(build: T[Code.ValueLike]): T[Code.ValueLike]

      def cachedIdent(key: Expr[K])(value: => T[Code.Ident]): T[Code.Ident]

      /////////////////////////////////////////
      // the below are independent of the environment implementation
      /////////////////////////////////////////

      // This name has to be impossible to give out for any other purpose
      val slotsArgName: Code.Ident = Code.Ident("bsts_c_slots")

      def bindAll[A](nel: NonEmptyList[Bindable])(in: T[A]): T[A] =
        bind(nel.head, directFn = None) {
          NonEmptyList.fromList(nel.tail) match {
            case None       => in
            case Some(rest) => bindAll(rest)(in)
          }
        }

      def equalsChar(expr: Code.Expression, codePoint: Int): Code.Expression =
        RuntimeIdent("bsts_char_code_point_from_value")(expr) =:=
          Code.IntLiteral(codePoint)

      def lessThanOrEqualChar(
          expr: Code.Expression,
          codePoint: Int
      ): Code.Expression =
        RuntimeIdent("bsts_char_code_point_from_value")(expr)
          .bin(Code.BinOp.LtEq, Code.IntLiteral(codePoint))

      def pv(e: Code.ValueLike): T[Code.ValueLike] = monadImpl.pure(e)

      def andCode(l: Code.ValueLike, r: Code.ValueLike): T[Code.ValueLike] =
        l match {
          case Code.IntLiteral(lit) =>
            if (lit != 0) pv(r)
            else pv(l)
          case le: Code.Expression =>
            r match {
              case re: Code.Expression =>
                // todo: we can generate more efficient code by evaluating this when possible
                // that said, the compiler will definitely handle this too
                pv(Code.evalAnd(le, re))
              case _ =>
                pv(le.evalToInt match {
                  case None =>
                    // we can only run the statements in r if le is true,
                    // since boolean expressions are where the side effects are.
                    //
                    // and(x, y) == if x: y else: False
                    Code.IfElseValue(le, r, Code.FalseLit)
                  case Some(Code.IntLiteral(i)) =>
                    if (i == 0) Code.FalseLit
                    else r
                })
            }
          case Code.WithValue(sl, sv) => andCode(sv, r).map(sl +: _)
          case ife @ Code.IfElseValue(c, t, f)
              if ife.returnsBool || r.isInstanceOf[Code.Expression] =>
            // push down into the lhs since this won't increase the final branch count
            (andCode(t, r), andCode(f, r)).mapN { (t1, r1) =>
              Code.IfElseValue(c, t1, r1)
            }
          case ife @ Code.IfElseValue(_, _, _) =>
            for {
              resIdent <- newLocalName("branch_res")
              value <- andCode(resIdent, r)
            } yield (
              // Assign branchCond to a temp variable in both branches
              // and then use it so we don't exponentially blow up the code
              // size
              // TODO: not all onExpr uses have this type, we need to take type argument
              (Code.DeclareVar(Nil, Code.TypeIdent.Bool, resIdent, None) +
                (resIdent := ife)) +: value
            )
        }

      def productCalls: T[Map[SplitProducts.Binding, Code.Ident]]

      def handleLet(
          name: SplitProducts.Binding,
          argV: Expr[K],
          in: T[Code.ValueLike]
      ): T[Code.ValueLike] = {
        def declare(
            tpe: TypeIdent,
            value: Code.ValueLike
        ): T[Code.ValueLike] = {
          def body(id: T[Code.Ident]): T[Code.ValueLike] =
            for {
              ident <- id
              result <- in
              stmt <- Code.ValueLike.declareVar(tpe, ident, value)(newLocalName)
            } yield stmt +: result

          name match {
            case Right(arg) => bind(arg, directFn = None)(body(getBinding(arg)))
            case Left(LocalAnon(idx)) => bindAnon(idx)(body(getAnon(idx)))
          }
        }

        // The binder isn't in scope for its own right hand side.
        def ordinary = innerToValue(argV).flatMap(declare(TypeIdent.BValue, _))
        (name, argV) match {
          case (Right(arg), fn: Lambda[K]) if fn.captures.isEmpty =>
            liftedFnName(fn).flatMap(id =>
              bind(arg, Some((id, false, fn.arity)))(in)
            )
          case (Right(arg), Global(k, pack, fnName)) =>
            // Preserve direct-call metadata through simple aliases.
            directFn(k, pack, fnName).flatMap {
              case Some((id, arity)) => bind(arg, Some((id, false, arity)))(in)
              case None              => ordinary
            }
          case (_, App(Global(_, _, _), args)) =>
            productCalls.flatMap { selected =>
              selected.get(name) match {
                case Some(target) =>
                  val w = workers(target)
                  buildProductArgs(args)(es => w.name(es*))
                    .flatMap(declare(w.layout.tpe, _))
                case None => ordinary
              }
            }
          case _ => ordinary
        }
      }

      // The type of this value must be a C _Bool
      def compareRelBinOp(rel: matchless.CompareRel): Code.BinOp =
        rel match {
          case matchless.CompareRel.Eq  => Code.BinOp.Eq
          case matchless.CompareRel.Ne  => Code.BinOp.NotEq
          case matchless.CompareRel.Lt  => Code.BinOp.Lt
          case matchless.CompareRel.Lte => Code.BinOp.LtEq
          case matchless.CompareRel.Gt  => Code.BinOp.Gt
          case matchless.CompareRel.Gte => Code.BinOp.GtEq
        }

      def compareCmpResult(
          cmp: Code.Expression,
          rel: matchless.CompareRel
      ): Code.Expression =
        cmp.bin(compareRelBinOp(rel), Code.IntLiteral.Zero)

      def charCodePoint(expr: Code.Expression): Code.Expression =
        RuntimeIdent("bsts_char_code_point_from_value")(expr)

      private def binaryPredicate(
          predicate: Code.Expression,
          left: Code.Expression,
          right: Code.ValueLike,
          negated: Boolean
      ): T[Code.ValueLike] =
        // Keep any operand setup outside the negation.
        right.onExpr { rhs =>
          val result = predicate(left, rhs)
          pv(if (negated) !result else result)
        }(newLocalName)

      def compareIntExpr(
          left: Code.Expression,
          rel: matchless.CompareRel,
          right: Code.ValueLike
      ): T[Code.ValueLike] =
        rel match {
          case matchless.CompareRel.Eq | matchless.CompareRel.Ne =>
            binaryPredicate(
              RuntimeIdent("bsts_integer_equals"),
              left,
              right,
              rel == matchless.CompareRel.Ne
            )
          case _ =>
            Code.ValueLike
              .applyArgs(
                RuntimeIdent("bsts_integer_cmp"),
                NonEmptyList(left, right :: Nil)
              )(newLocalName)
              .flatMap(
                _.onExpr(cmp => pv(compareCmpResult(cmp, rel)))(newLocalName)
              )
        }

      def compareIntZeroExpr(
          left: Code.Expression,
          rel: matchless.CompareRel
      ): T[Code.ValueLike] =
        Code.ValueLike
          .applyArgs(
            RuntimeIdent("bsts_integer_cmp_zero"),
            NonEmptyList.one(left)
          )(newLocalName)
          .flatMap(
            _.onExpr(cmp => pv(compareCmpResult(cmp, rel)))(newLocalName)
          )

      def compareInt64Expr(
          left: Code.Expression,
          rel: matchless.CompareRel,
          right: Code.Expression
      ): T[Code.ValueLike] = {
        val lhs = RuntimeIdent("bsts_int64_to_int64")(left)
        val rhs = RuntimeIdent("bsts_int64_to_int64")(right)
        pv(lhs.bin(compareRelBinOp(rel), rhs))
      }

      // Each relation has its own runtime predicate, written with float
      // compares. A C compiler turns one into an instruction or two, and
      // drops the NaN test of a constant operand, where the three-way
      // bsts_float64_cmp_total followed by a test of its sign costs a
      // dozen.
      def compareFloat64Expr(
          left: Code.Expression,
          rel: matchless.CompareRel,
          right: Code.ValueLike
      ): T[Code.ValueLike] = {
        val (predicate, negated) =
          rel match {
            case matchless.CompareRel.Eq =>
              (RuntimeIdent("bsts_float64_equals"), false)
            case matchless.CompareRel.Ne =>
              (RuntimeIdent("bsts_float64_equals"), true)
            case matchless.CompareRel.Lt =>
              (RuntimeIdent("bsts_float64_lt"), false)
            case matchless.CompareRel.Lte =>
              (RuntimeIdent("bsts_float64_lte"), false)
            case matchless.CompareRel.Gt =>
              (RuntimeIdent("bsts_float64_gt"), false)
            case matchless.CompareRel.Gte =>
              (RuntimeIdent("bsts_float64_gte"), false)
          }
        binaryPredicate(predicate, left, right, negated)
      }

      def boolToValue(boolExpr: BoolExpr[K]): T[Code.ValueLike] =
        boolExpr match {
          case Compare(
                BuiltinCompareDomain.IntDomain,
                left,
                rel,
                Compare.intZero
              ) =>
            innerToValue(left).flatMap(
              _.onExpr(compareIntZeroExpr(_, rel))(newLocalName)
            )
          case Compare(
                BuiltinCompareDomain.IntDomain,
                Compare.intZero,
                rel,
                right
              ) =>
            innerToValue(right).flatMap(
              _.onExpr(compareIntZeroExpr(_, rel.swapped))(newLocalName)
            )
          case Compare(domain, left, rel, right) =>
            (innerToValue(left), innerToValue(right)).flatMapN { (lv, rv) =>
              lv.onExpr { lhs =>
                domain match {
                  case BuiltinCompareDomain.IntDomain =>
                    compareIntExpr(lhs, rel, rv)
                  case BuiltinCompareDomain.Int64Domain =>
                    rv.onExpr(compareInt64Expr(lhs, rel, _))(newLocalName)
                  case BuiltinCompareDomain.Float64Domain =>
                    compareFloat64Expr(lhs, rel, rv)
                  case BuiltinCompareDomain.CharDomain =>
                    rv.onExpr { rhs =>
                      val op = compareRelBinOp(rel)
                      rel match {
                        case matchless.CompareRel.Eq |
                            matchless.CompareRel.Ne =>
                          // Each code point has exactly one Char representation.
                          pv(lhs.bin(op, rhs))
                        case _ =>
                          pv(charCodePoint(lhs).bin(op, charCodePoint(rhs)))
                      }
                    }(newLocalName)
                  case BuiltinCompareDomain.StringDomain =>
                    rel match {
                      case matchless.CompareRel.Eq | matchless.CompareRel.Ne =>
                        binaryPredicate(
                          RuntimeIdent("bsts_string_equals"),
                          lhs,
                          rv,
                          rel == matchless.CompareRel.Ne
                        )
                      case _ =>
                        rv.onExpr { rhs =>
                          pv(
                            compareCmpResult(
                              RuntimeIdent("bsts_string_cmp")(lhs, rhs),
                              rel
                            )
                          )
                        }(newLocalName)
                    }
                }
              }(newLocalName)
            }
          case EqualsNat(expr, nat) =>
            val fn = nat match {
              case DataRepr.ZeroNat => RuntimeIdent("BSTS_NAT_IS_0")
              case DataRepr.SuccNat => RuntimeIdent("BSTS_NAT_GT_0")
            }
            innerToValue(expr).flatMap { vl =>
              vl.onExpr(expr => pv(fn(expr)))(newLocalName)
            }
          case And(e1, e2) =>
            (boolToValue(e1), boolToValue(e2))
              .flatMapN((a, b) => andCode(a, b))

          case CheckVariantSet(
                expr,
                NonEmptyList(expect, Nil),
                _,
                famArities
              ) =>
            innerToValue(expr).flatMap { vl =>
              val layout = EnumLayout.of(famArities)
              vl.onExpr { expr =>
                pv(layout.isVariant(expr, expect))
              }(newLocalName)
            }
          case CheckVariantSet(expr, expect, _, famArities) =>
            innerToValue(expr).flatMap { vl =>
              val layout = EnumLayout.of(famArities)
              val inSet = InSetCompiler.compile(famArities.length, expect)

              def renderMembership(
                  variant: Code.Expression,
                  membership: InSetCompiler.BoolExpr
              ): Code.Expression =
                membership match {
                  case InSetCompiler.BoolExpr.TrueConst =>
                    Code.TrueLit
                  case InSetCompiler.BoolExpr.FalseConst =>
                    Code.FalseLit
                  case InSetCompiler.BoolExpr.Compare(op, rhs) =>
                    val lit = Code.IntLiteral(rhs)
                    op match {
                      case InSetCompiler.CmpOp.Eq =>
                        variant =:= lit
                      case InSetCompiler.CmpOp.Ne =>
                        variant.bin(Code.BinOp.NotEq, lit)
                      case InSetCompiler.CmpOp.Lt =>
                        variant :< lit
                      case InSetCompiler.CmpOp.Ge =>
                        // Ge means variant >= rhs.
                        variant.bin(Code.BinOp.GtEq, lit)
                    }
                  case InSetCompiler.BoolExpr.And(left, right) =>
                    renderMembership(variant, left)
                      .bin(
                        Code.BinOp.And,
                        renderMembership(variant, right)
                      )
                  case InSetCompiler.BoolExpr.Or(left, right) =>
                    renderMembership(variant, left)
                      .bin(
                        Code.BinOp.Or,
                        renderMembership(variant, right)
                      )
                  case InSetCompiler.BoolExpr.Not(value) =>
                    !renderMembership(variant, value)
                }

              vl.onExpr { expr =>
                val variant = layout.variantOf(expr)
                if (InSetCompiler.comparisonCount(inSet) <= 1)
                  pv(renderMembership(variant, inSet))
                else
                  newLocalName("variant").map { variantName =>
                    Code.DeclareVar(
                      Nil,
                      Code.TypeIdent.Int,
                      variantName,
                      Some(variant)
                    ) +: renderMembership(variantName, inSet)
                  }
              }(newLocalName)
            }
          case StringWindow.HeadTail(step, rest) =>
            cursorTest(step, None, Some(rest))
          case StringWindow(plan) =>
            def ptr(dest: Option[LocalAnonMut]): T[Code.Expression] =
              dest
                .traverse(m => getAnon(m.ident))
                .map(_.fold[Code.Expression](Code.IntLiteral.Zero)(_.addr))
            (ptr(plan.before), ptr(plan.after)).flatMapN { (before, after) =>
              cursorArgs(plan.owner, Nil) { xs =>
                val call = RuntimeIdent("bsts_cursor_matches")(
                  xs.head,
                  Code.StrLiteral(plan.prefix),
                  utf8Width(plan.prefix),
                  Code.StrLiteral(plan.middle),
                  utf8Width(plan.middle),
                  Code.StrLiteral(plan.suffix),
                  utf8Width(plan.suffix),
                  before,
                  after
                )
                cursorResult(
                  call,
                  plan.before.isDefined || plan.after.isDefined,
                  None
                )
              }
            }
          case t: StringTest[K]                => cursorTest(t, None, None)
          case SetMut(LocalAnonMut(idx), expr) =>
            for {
              name <- getAnon(idx)
              vl <- innerToValue(expr)
            } yield (name := vl) +: Code.TrueLit
          case TrueConst => pv(Code.TrueLit)
          case LetBool(name @ Left(LocalAnon(_)), argV, in)
              if !matchless.BoolExpr.usesBinding(in, name) =>
            (innerToValue(argV), boolToValue(in)).mapN(_.discardThen(_))
          case LetBool(name, argV, in) =>
            handleLet(name, argV, boolToValue(in))
          case LetMutBool(LocalAnonMut(m), span) =>
            bindAnon(m) {
              for {
                ident <- getAnon(m)
                decl = Code.DeclareVar(Nil, Code.TypeIdent.BValue, ident, None)
                res <- boolToValue(span)
              } yield decl +: res
            }
        }

      // `result`, after what a condition that is known to hold does: its
      // bindings and assignments, without any of its tests. Always(cond, _)
      // is such a condition, for instance the last branch of a total match.
      // Emitting the tests would leave the C compiler unable to see that
      // the variables assigned under them are always initialized.
      //
      // `result` is already lowered because it is not in the scope of what
      // the condition binds.
      def afterTrueBool(
          boolExpr: BoolExpr[K],
          result: Code.ValueLike
      ): T[Code.ValueLike] =
        boolExpr match {
          case t: StringTest[K] => cursorTest(t, Some(result), None)
          case TrueConst | CheckVariantSet(_, _, _, _) | Compare(_, _, _, _) |
              EqualsNat(_, _) =>
            // these only read: see hasSideEffect
            pv(result)
          case And(e1, e2) =>
            afterTrueBool(e2, result).flatMap(afterTrueBool(e1, _))
          case SetMut(LocalAnonMut(idx), expr) =>
            for {
              name <- getAnon(idx)
              vl <- innerToValue(expr)
            } yield (name := vl) +: result
          case LetBool(name, argV, in) =>
            if (
              hasSideEffect(in) &&
              matchless.BoolExpr.usesBinding(in, name)
            )
              // what `in` does reads the binding
              handleLet(name, argV, afterTrueBool(in, result))
            else
              // only tests read the binding, and they do not run: what is
              // left of it is what computing it does, such as the
              // assignments of a search loop
              (innerToValue(argV), afterTrueBool(in, result))
                .mapN(_.discardThen(_))
          case LetMutBool(LocalAnonMut(m), span) =>
            bindAnon(m) {
              for {
                ident <- getAnon(m)
                decl = Code.DeclareVar(Nil, Code.TypeIdent.BValue, ident, None)
                res <- afterTrueBool(span, result)
              } yield decl +: res
            }
        }

      object StringApi {
        def fromString(s: String): T[Code.ValueLike] =
          staticStringLiteral(s)

      }

      def boxFn(ident: Code.Ident, arity: Int): T[Code.Expression]

      def liftedFnName(lambda: Lambda[K]): T[Code.Ident] = {
        val fn = canonicalLambda(lambda)
        val nameSuffix = fn.recursiveName match {
          case None    => ""
          case Some(n) => Idents.escape("_", n.sourceCodeRepr)
        }
        val prefix = if (fn.captures.isEmpty) "lambda" else "closure"
        cachedIdent(fn) {
          for {
            ident <- newTopName(prefix + nameSuffix)
            stmt <- fnStatement(ident, fn, None)
            _ <- appendStatement(stmt)
          } yield ident
        }
      }

      // We have to lift functions to the top level and not
      // create any nesting
      def innerFn(fn: Lambda[K]): T[Code.ValueLike] =
        if (fn.captures.isEmpty) {
          liftedFnName(fn).flatMap(boxFn(_, fn.arity)).widen
        } else {
          // Keep the allocation base. The inline constructor exposes the
          // header stores to the caller, even without link-time optimization.
          // The values are stored one by one, not passed in a local array,
          // because an array whose address escapes into a call stops the C
          // compiler from making a tail call from the enclosing function,
          // and makes it add a stack protector check.
          for {
            ident <- liftedFnName(fn)
            closure <- newLocalName("captures")
            capValues <- fn.captures.traverse(innerToValue(_))
          } yield {
            val alloc = Code.DeclareVar(
              Nil,
              TypeIdent.Named("BSTS_Closure").ptr,
              closure,
              Some(
                RuntimeIdent("BSTS_NEW_CLOSURE")(
                  Code.IntLiteral(fn.arity),
                  Code.IntLiteral(BigInt(fn.captures.length)),
                  ident
                )
              )
            )
            // The slots are zero until they are stored, so it is safe for
            // a capture's own statements to run, and to allocate, after the
            // closure exists.
            val stores = capValues.zipWithIndex.map { case (value, idx) =>
              closure.deref
                .select("slots")
                .bracket(Code.IntLiteral(idx)) := value
            }
            Code.WithValue(
              alloc ++ stores,
              RuntimeIdent("BSTS_VALUE_FROM_PTR")(closure)
            )
          }
        }

      // encoded as integers in pure values
      def charLiteral(c: Lit.Chr): Code.Expression =
        RuntimeIdent("bsts_char_from_code_point")(
          Code.IntLiteral(c.toCodePoint)
        )

      def literal(lit: Lit): T[Code.ValueLike] =
        lit match {
          case c @ Lit.Chr(_)            => pv(charLiteral(c))
          case Lit.Int64(value)          => pv(int64LiteralExpr(value))
          case Lit.Integer(toBigInteger) =>
            // bitLength leaves out the sign bit
            val bits = toBigInteger.bitLength
            if (bits < 32)
              pv(
                ClangGen.integerFromInt(Code.IntLiteral(toBigInteger.intValue))
              )
            else if (bits < ClangGen.smallIntPayloadBits)
              // The runtime holds this in the BValue itself, and the test
              // of the range in bsts_integer_from_int64 is of a constant.
              pv(
                RuntimeIdent("bsts_integer_from_int64")(
                  Code.IntLiteral(BigInt(toBigInteger))
                )
              )
            else {
              // The runtime allocates any other Int, so each such literal
              // is built on its first use and then kept, as a top level
              // value is. It is built from its sign and the uint32 words
              // of its magnitude, the least significant first:
              // bsts_integer_from_words_copy(_Bool is_pos, size_t size, const uint32_t* words);
              val isPos = toBigInteger.signum >= 0
              val two32 = BigInteger.ONE.shiftLeft(32)
              val words = List.unfold(toBigInteger.abs) { current =>
                if (current.signum > 0)
                  Some(
                    (
                      Code.IntLiteral(current.mod(two32).longValue()),
                      current.shiftRight(32)
                    )
                  )
                else None
              }
              staticLiteral(lit) {
                newLocalName("int").map { ident =>
                  // static const, so the words are data of the program
                  // and not an array each call fills in on its stack
                  Code.DeclareArray(
                    Code.Attr.Static :: Nil,
                    Code.TypeIdent.ConstUInt32,
                    ident,
                    Right(words)
                  ) +:
                    RuntimeIdent("bsts_integer_from_words_copy")(
                      if (isPos) Code.TrueLit else Code.FalseLit,
                      Code.IntLiteral(words.length),
                      ident
                    )
                }
              }
            }

          case Lit.Str(toStr) => StringApi.fromString(toStr)
          case f: Lit.Float64 =>
            val rawBits = BigInt(
              java.lang.Long.toUnsignedString(f.toRawLongBits)
            )
            pv(
              RuntimeIdent("bsts_float64_from_bits")(
                Code.Ident("UINT64_C")(Code.IntLiteral(rawBits))
              )
            )
        }

      def signedLiteral(value: Long): Code.Expression =
        if (value == Long.MinValue) Code.Ident("INT64_MIN")
        else Code.IntLiteral(BigInt(value))

      def int64LiteralExpr(value: Long): Code.Expression =
        RuntimeIdent("bsts_int64_from_int64")(signedLiteral(value))

      def bindValue(
          nameHint: String,
          value: Code.ValueLike
      ): T[Code.ValueLike] =
        for {
          name <- newLocalName(nameHint)
          assign <- Code.ValueLike.declareVar(
            Code.TypeIdent.BValue,
            name,
            value
          )(
            newLocalName
          )
        } yield assign +: name

      case class CallArgument(value: Code.ValueLike, canDelay: Boolean)

      def lowerArgument(arg: Expr[K]): T[CallArgument] = {
        val canDelay = arg match {
          case Literal(_) | CursorZero | Local(_) | LocalAnon(_) |
              ClosureSlot(_) | MakeEnum(_, 0, _) | MakeStruct(0) | ZeroNat =>
            true
          case _ => false
        }
        innerToValue(arg).map(CallArgument(_, canDelay))
      }

      def hasSetup(value: Code.ValueLike): Boolean =
        value match {
          case _: Code.Expression => false
          case _                  => true
        }

      def orderedArgs(
          arguments: T[NonEmptyList[CallArgument]],
          ordered: Boolean
      ): T[NonEmptyList[Code.ValueLike]] =
        arguments.flatMap { values =>
          // A spill can also come from a nested call in an argument. Its
          // setup must run after the earlier operands have been evaluated.
          val before =
            if (ordered) values.length - 1
            else values.toList.lastIndexWhere(arg => hasSetup(arg.value))
          if (before <= 0) monadImpl.pure(values.map(_.value))
          else
            values.zipWithIndex.traverse { case (arg, index) =>
              if (index < before && !arg.canDelay)
                bindValue("app_arg", arg.value)
              else pv(arg.value)
            }
        }

      def buildProductArgs(
          args: NonEmptyList[Expr[K]]
      )(build: List[Code.Expression] => Code.Expression): T[Code.ValueLike] =
        orderedArgs(args.traverse(lowerArgument), ordered = false).flatMap {
          values =>
            Code.ValueLike.buildArgs(values)(build)(newLocalName)
        }

      def applyExpr(
          fn: Expr[K],
          arguments: T[NonEmptyList[CallArgument]],
          ordered: Boolean
      ): T[Code.ValueLike] = {
        val args = orderedArgs(arguments, ordered)

        def applyIndirect(
            fnValue: Code.ValueLike,
            argsVL: NonEmptyList[Code.ValueLike]
        ): T[Code.ValueLike] =
          preparedCall(fn, fnValue).flatMap {
            case Some(call) =>
              val invoke = Code.Ident(s"call_prepared${argsVL.length}")
              Code.ValueLike.applyArgs(invoke, call :: argsVL)(newLocalName)
            case None =>
              val callee =
                if (ordered || argsVL.exists(hasSetup))
                  bindValue("app_fn", fnValue)
                else pv(fnValue)
              val callFn = Code.Ident(s"call_fn${argsVL.length}")
              callee.flatMap(value =>
                Code.ValueLike.applyArgs(callFn, value :: argsVL)(newLocalName)
              )
          }

        fn match {
          case Global(k, pack, fnName) =>
            directFn(k, pack, fnName).flatMap {
              case Some((ident, _)) =>
                // directly invoke instead of by treating them like lambdas
                args.flatMap { argsVL =>
                  Code.ValueLike.applyArgs(ident, argsVL)(newLocalName)
                }
              case None =>
                // the ref be holding the result of another function call
                (globalIdent(k, pack, fnName), args)
                  .flatMapN { (fnVL, argsVL) =>
                    fnVL.onExpr(e => pv(e()))(newLocalName).flatMap { fnValue =>
                      applyIndirect(fnValue, argsVL)
                    }
                  }
            }
          case Local(fnName) =>
            directFn(fnName).flatMap {
              case Some((ident, isClosure, _)) =>
                // this can be an recursive call
                args.flatMap { argsVL =>
                  // if we don't have a closure, which is lifted to top level
                  // directly invoke instead of by treating them like lambdas
                  val withSlot =
                    if (isClosure) slotsArgName :: argsVL
                    else argsVL
                  Code.ValueLike.applyArgs(ident, withSlot)(newLocalName)
                }
              case None =>
                // the ref be holding the result of another function call
                (getBinding(fnName), args).flatMapN(applyIndirect)
            }
          case MakeEnum(variant, arity, famArities) =>
            // to type check, we know that the arity must have the same length as args
            args.flatMap { argsVL =>
              val (allocFn, leading) =
                EnumLayout.of(famArities).allocator(variant, arity)
              Code.ValueLike.applyArgs(
                allocFn,
                leading.foldRight(argsVL)(_ :: _)
              )(newLocalName)
            }
          case MakeStruct(arity) =>
            args.flatMap { argsVL =>
              Code.ValueLike.applyArgs(
                ProductValues.allocator(arity),
                argsVL
              )(newLocalName)
            }
          case SuccNat =>
            args.flatMap { argsVL =>
              Code.ValueLike.applyArgs(
                RuntimeIdent("BSTS_NAT_SUCC"),
                argsVL
              )(newLocalName)
            }
          case _ =>
            (innerToValue(fn), args).flatMapN(applyIndirect)
        }
      }

      enum AppStep {
        case Binary(fn: Expr[K], left: Expr[K])
        case IntUnit(fn: Code.Ident)
      }

      val increment = AppStep.IntUnit(RuntimeIdent("bsts_integer_inc"))
      val decrement = AppStep.IntUnit(RuntimeIdent("bsts_integer_dec"))

      def lowerAppChain(app: Expr[K]): T[Code.ValueLike] = {
        // Follow the right operand of each binary call, or the operand kept
        // by a unit adjustment. Collect inside-out to lower the chain in one
        // pass, including chains whose unit literal is on the right.
        @annotation.tailrec
        def collect(
            expr: Expr[K],
            steps: List[AppStep]
        ): (List[AppStep], Expr[K]) =
          expr match {
            case App(fn, NonEmptyList(left, right :: Nil)) =>
              IntLoop.unitStep(fn, left, right) match {
                case Some((arg, step)) =>
                  collect(
                    arg,
                    (if (step == 1) increment else decrement) :: steps
                  )
                case None => collect(right, AppStep.Binary(fn, left) :: steps)
              }
            case _ => (steps, expr)
          }

        val (steps, last) = collect(app, Nil)
        // Keep both the generated expression and the C parser's nesting
        // depth bounded across long chains of calls.
        val maxDepth = 32
        val spills = steps.lengthCompare(maxDepth) > 0
        steps
          .foldLeft((0, innerToValue(last))) { case ((depth, tail), step) =>
            val tail1 =
              if (depth < maxDepth) tail
              else tail.flatMap(bindValue("app_tail", _))
            val value = step match {
              case AppStep.IntUnit(fn) =>
                tail1.flatMap(_.onExpr(e => pv(fn(e)))(newLocalName))
              case AppStep.Binary(callee, left) =>
                val args =
                  (lowerArgument(left), tail1).mapN { (arg, right) =>
                    NonEmptyList.of(arg, CallArgument(right, canDelay = false))
                  }
                applyExpr(callee, args, ordered = spills)
            }
            val depth1 = if (depth < maxDepth) depth + 1 else 1
            (depth1, value)
          }
          ._2
      }

      def cursorArgs(owner: CheapExpr[K], positions: List[CheapExpr[K]])(
          build: List[Code.Expression] => T[Code.ValueLike]
      ): T[Code.ValueLike] =
        NonEmptyList(owner, positions).traverse(innerToValue).flatMap { vs =>
          Code.ValueLike.buildArgsM(vs)(build)(newLocalName)
        }

      def cursorValue(v: StringSlice[K]): T[Code.ValueLike] =
        cursorArgs(v.str, v.positions) { xs =>
          pv(v match {
            case StringSlice(_, _, None) =>
              RuntimeIdent("bsts_string_substring_tail")(xs.head, xs(1))
            case StringSlice(_, _, Some(_)) =>
              RuntimeIdent("bsts_string_substring")(xs.head, xs(1), xs(2))
          })
        }

      def utf8Width(lit: String): Code.IntLiteral =
        Code.IntLiteral(lit.getBytes(StandardCharsets.UTF_8).length)

      def cursorTest(
          test: StringTest[K],
          known: Option[Code.ValueLike],
          tail: Option[LocalAnonMut]
      ): T[Code.ValueLike] =
        (test.outputs ++ tail)
          .traverse(m => getAnon(m.ident).map(m -> _))
          .flatMap { bindings =>
            val byCell = bindings.toMap
            def ptr(out: Option[LocalAnonMut]): Code.Expression =
              out.fold[Code.Expression](Code.IntLiteral.Zero)(m =>
                byCell(m).addr
              )
            cursorArgs(test.str, test.positions) { xs =>
              val s = xs.head
              val i = xs(1)
              val call = test match {
                case StringFind(mode, _, _, limit, lit, at, end) =>
                  val anchor = mode match {
                    case StringFindMode.Prefix =>
                      RuntimeIdent("BSTS_CURSOR_PREFIX")
                    case StringFindMode.Suffix =>
                      RuntimeIdent("BSTS_CURSOR_SUFFIX")
                    case StringFindMode.Anywhere =>
                      RuntimeIdent("BSTS_CURSOR_ANYWHERE")
                  }
                  val stop = limit.fold[Code.Expression](
                    RuntimeIdent("SIZE_MAX")
                  )(_ => xs(2))
                  RuntimeIdent("bsts_cursor_find")(
                    anchor,
                    s,
                    i,
                    stop,
                    Code.StrLiteral(lit),
                    utf8Width(lit),
                    ptr(at),
                    ptr(end)
                  )
                case StringNext(mode, _, _, ch, end) =>
                  val exact = Code.IntLiteral(
                    if (mode == StringNextMode.RequireEnd) 1 else 0
                  )
                  RuntimeIdent("bsts_cursor_next")(
                    s,
                    i,
                    exact,
                    ptr(ch),
                    ptr(end),
                    ptr(tail)
                  )
              }
              cursorResult(call, bindings.nonEmpty, known)
            }
          }

      // Effectful calls must occur in statements. C expression
      // simplification is allowed to discard pure predicates.
      def cursorResult(
          call: Code.Expression,
          writes: Boolean,
          known: Option[Code.ValueLike]
      ): T[Code.ValueLike] =
        if (!writes) pv(known.getOrElse(call))
        else
          known match {
            case Some(result) => pv(call.stmt +: result)
            case None         =>
              newLocalName("matched").map { matched =>
                Code.DeclareVar(
                  Nil,
                  Code.TypeIdent.Bool,
                  matched,
                  Some(call)
                ) +: matched
              }
          }

      def innerApp(app: App[K]): T[Code.ValueLike] =
        app match {
          case binary @ App(_, NonEmptyList(_, _ :: Nil)) =>
            lowerAppChain(binary)
          case App(fn, args) =>
            applyExpr(fn, args.traverse(lowerArgument), ordered = false)
        }

      def intLoop(plan: IntLoop.Plan[K]): T[Code.ValueLike] = {
        import IntLoop.{Body, Term}
        val int64 = TypeIdent.Named("int64_t")
        val loop = plan.loop
        val initialized = plan.init.iterator.map(_._1).toSet
        val selected = plan.init.toList.filter(p => plan.slots(p._1))
        val small = RuntimeIdent("bsts_integer_small_value")

        def fast(names: Map[LocalAnonMut, Code.Ident]): T[Code.Statement] = {
          def native(t: Term): Code.Expression = t match {
            case Term.Const(n)      => signedLiteral(n)
            case Term.Read(m, step) =>
              val x = names(m)
              if (step == 0) x
              else if (step == 1) x + IntLiteral.One
              else x - IntLiteral.One
          }

          // Resolve a boxed read only if an ordinary consumer needs it.
          // Use the usual literal cache for non-immediate constants to
          // avoid allocating a fresh Int at each use.
          def box(t: Term): T[Code.ValueLike] = t match {
            case Term.Const(n) => literal(Lit(n))
            case r: Term.Read  =>
              pv(RuntimeIdent("bsts_integer_from_int64")(native(r)))
          }

          def emit(body: Body[K]): T[Code.ValueLike] = body match {
            case Body.Finish(exit)                => innerToValue(exit)
            case Body.Branch(cond, test, yes, no) =>
              val check = test match {
                case Some(IntLoop.Test(l, rel, r)) =>
                  pv(native(l).bin(compareRelBinOp(rel), native(r)))
                case _ => boolToValue(cond)
              }
              (check, emit(yes), emit(no)).flatMapN { (c, y, n) =>
                Code.ValueLike.ifThenElseV(c, y, n)(newLocalName)
              }
            case Body.Bind(name, _, Some(t), in) =>
              // Tests and updates already refer to the old slot directly.
              // Ordinary consumers (including exits) box the value on use.
              def alias(id: Code.Ident): T[Code.ValueLike] =
                withNative(Map(id -> box(t)))(emit(in))
              name match {
                case Left(a)  => alias(anonIdent(a.ident))
                case Right(b) => bind(b, None)(getBinding(b).flatMap(alias))
              }
            case Body.Bind(name, rhs, _, in) => handleLet(name, rhs, emit(in))
            case Body.Update(first, last)    =>
              // Lowering saved the arguments in temporaries. Keep old native
              // values live through all boxed uses. Each native RHS depends
              // only on its own slot or a constant, so these stores commute.
              first
                .traverse { case (m, rhs) =>
                  innerToValue(rhs).map(anonIdent(m.ident) := _)
                }
                .map { boxed =>
                  val updates = last.map { case (m, t) =>
                    names(m) := native(t)
                  }
                  (boxed ::: updates).foldRight[Code.ValueLike](Code.TrueLit)(
                    _ +: _
                  )
                }
          }

          val values = selected.iterator.map { case (m, _) =>
            anonIdent(m.ident) -> box(Term.Read(m, 0))
          }.toMap
          withNative(values) {
            whileStatement(loop, initialized, emit(plan.body))
          }
        }

        val res = anonIdent(loop.result.ident)
        for {
          // Evaluate every dynamic initializer exactly once, in order. A
          // fixed literal needs no BValue unless the fallback can read it.
          init <- plan.init.traverse { case (m, e) =>
            val id = anonIdent(m.ident)
            if (plan.guard.isEmpty && plan.slots(m)) {
              val value = signedLiteral(plan.constants(m))
              monadImpl.pure(DeclareVar(Nil, int64, id, Some(value)))
            } else
              innerToValue(e).flatMap { v =>
                Code.ValueLike.declareVar(TypeIdent.BValue, id, v)(newLocalName)
              }
          }
          stmt <- plan.guard match {
            case None =>
              fast(selected.iterator.map { case (m, _) =>
                m -> anonIdent(m.ident)
              }.toMap)
            case Some(fuel) =>
              val input = anonIdent(fuel.ident)
              for {
                vars <- selected.traverse { case (m, _) =>
                  val v =
                    if (m == fuel) small(input)
                    else signedLiteral(plan.constants(m))
                  newLocalName("counter").map { id =>
                    (m -> id, DeclareVar(Nil, int64, id, Some(v)))
                  }
                }
                quick <- fast(vars.map(_._1).toMap)
                slow <- whileStatement(
                  loop,
                  initialized,
                  innerToValue(loop.effectExpr)
                )
              } yield {
                val guard = RuntimeIdent("bsts_integer_is_small")(input) &&
                  small(input).bin(Code.BinOp.GtEq, IntLiteral.Zero)
                Code.ifThenElse(guard, vars.foldRight(quick)(_._2 + _), slow)
              }
          }
        } yield (DeclareVar(Nil, TypeIdent.BValue, res, None) + Code.Statements(
          init
        ) + stmt) +: res
      }

      def stringLoop(fold: StringLoop.Fold[K]): T[Code.ValueLike] = {
        val count = StringLoop.countWhen(fold.state, fold.update)
        val fromZero = count.isDefined && fold.startsAtZero
        val size = TypeIdent.Named("size_t")

        def declare(id: Code.Ident, expr: Expr[K]): T[Code.Statement] =
          innerToValue(expr).flatMap { value =>
            Code.ValueLike.declareVar(TypeIdent.BValue, id, value)(newLocalName)
          }

        def when(test: Code.Expression, body: Code.Statement): Code.Statement =
          IfElse(NonEmptyList.one(test -> block(body)), None)

        // Valid UTF-8 has exactly one non-continuation byte per Char. Decode
        // it only if captured, and only inside the guard.
        def step(
            owner: Code.Ident,
            view: Code.Ident,
            offset: Code.Expression
        )(update: => T[Code.Statement]): T[Code.Statement] = {
          val byte = view
            .select("bytes")
            .bracket(offset)
            .castTo(TypeIdent.Named("unsigned char"))
          val lead = byte
            .bin(Code.BinOp.BitAnd, IntLiteral(0xc0))
            .bin(Code.BinOp.NotEq, IntLiteral(0x80))
          val body = fold.char match {
            case None    => update
            case Some(c) =>
              bind(c, directFn = None) {
                for {
                  id <- getBinding(c)
                  stmt <- update
                  // We already loaded the lead byte. For ASCII it is the
                  // complete code point, even at a counting block boundary.
                  char = Code.Ternary(
                    byte :< IntLiteral(128),
                    RuntimeIdent("bsts_char_from_code_point")(byte),
                    RuntimeIdent("bsts_string_char_at")(owner, offset)
                  )
                } yield DeclareVar(Nil, TypeIdent.BValue, id, Some(char)) + stmt
              }
          }
          body.map(when(lead, _))
        }

        def scan(
            owner: Code.Ident,
            view: Code.Ident,
            state: Code.Ident,
            i: Code.Ident
        ): T[Code.Statement] = {
          val len = view.select("len")
          val keep = Code.Ident("GC_reachable_here")(owner).stmt
          count match {
            case None =>
              step(owner, view, i)(innerToValue(fold.update).map(state := _))
                .map { body =>
                  Code.While(i :< len, block(body, i.postInc.stmt)) + keep
                }
            case Some(test) =>
              // Each byte contributes zero or one, so 128 bytes fit in a
              // uint8_t subtotal. This lets C vectorizers count in byte lanes.
              // A block may split a Char. The lead byte owns the whole step.
              for {
                n <- newLocalName("count")
                width <- newLocalName("width")
                j <- newLocalName("offset")
                part <- newLocalName("part")
                body <- step(owner, view, i + j) {
                  val inc = part.postInc.stmt
                  test match {
                    case TrueConst => monadImpl.pure(inc)
                    case _         =>
                      boolToValue(test).flatMap {
                        _.exprToStatement(e => monadImpl.pure(when(e, inc)))(
                          newLocalName
                        )
                      }
                  }
                }
              } yield {
                val left = len - i
                val limit = IntLiteral(128)
                val take = Code.Ternary(left :< limit, left, limit)
                val loop = Code.While(
                  i :< len,
                  block(
                    DeclareVar(Nil, size, width, Some(take)),
                    DeclareVar(
                      Nil,
                      TypeIdent.Named("uint8_t"),
                      part,
                      Some(IntLiteral.Zero)
                    ),
                    DeclareVar(Nil, size, j, Some(IntLiteral.Zero)),
                    Code.While(j :< width, block(body, j.postInc.stmt)),
                    n := (n + part),
                    i := (i + width)
                  )
                )
                // The total fits in size_t but may exceed the small Int range.
                val total = RuntimeIdent("bsts_integer_from_uint64")(n)
                val finish =
                  if (fromZero)
                    DeclareVar(Nil, TypeIdent.BValue, state, Some(total))
                  else state := RuntimeIdent("bsts_integer_add")(state, total)
                DeclareVar(
                  Nil,
                  size,
                  n,
                  Some(IntLiteral.Zero)
                ) + loop + keep + finish
              }
          }
        }

        for {
          owner <- newLocalName("owner")
          view <- newLocalName("view")
          i <- newLocalName("cursor")
          state <- getAnon(fold.state.ident)
          input <- declare(owner, fold.input)
          init <-
            if (fromZero) monadImpl.pure(input)
            else
              declare(state, fold.seed).map { seed =>
                if (fold.inputFirst) input + seed else seed + input
              }
          loop <- withLoopCalls(fold.update, Set.empty)(
            scan(owner, view, state, i)
          )
          result <- innerToValue(fold.finish)
        } yield {
          // A tiny view points inside owner. Keep that slot stable and keep
          // the string alive across any allocations made by the fold.
          val getView = RuntimeIdent("bsts_string_view_ref")(owner.addr)
          val start = init +
            DeclareVar(
              Nil,
              TypeIdent.Named("BSTS_String_View"),
              view,
              Some(getView)
            ) +
            DeclareVar(Nil, size, i, Some(IntLiteral.Zero))
          (start + loop) +: result
        }
      }

      // An entry point can itself be a direct function after lowering.
      // Read it the same way as any other first-class global.
      def globalValue(
          k: K,
          pack: PackageName,
          name: Bindable
      ): T[Code.Expression] =
        directFn(k, pack, name).flatMap {
          case Some((ident, arity)) => boxFn(ident, arity)
          case None => globalIdent(k, pack, name).map(nm => nm())
        }

      def innerToValue(expr: Expr[K]): T[Code.ValueLike] =
        expr match {
          case fn @ Lambda(_, _, _, _) => innerFn(fn)
          case Let(name @ Left(LocalAnon(_)), argV, in)
              if !Expr.usesBinding(in, name) =>
            (innerToValue(argV), innerToValue(in)).mapN(_.discardThen(_))
          case Let(name, argV, in) =>
            handleLet(name, argV, innerToValue(in))
          case app @ App(_, _)       => innerApp(app)
          case Global(k, pack, name) =>
            globalValue(k, pack, name).widen
          case Local(arg) =>
            directFn(arg)
              .flatMap {
                case Some((nm, isClosure, arity)) =>
                  if (!isClosure) {
                    // a closure can't be a static name
                    boxFn(nm, arity).widen
                  } else {
                    // recover the pointer to this closure from the slots argument
                    pv(RuntimeIdent("bsts_closure_from_slots")(slotsArgName))
                  }
                case None =>
                  getBinding(arg).flatMap(boxed)
              }
          case ClosureSlot(idx) =>
            // we must be inside a closure function, so we should have a slots argument to access
            pv(slotsArgName.bracket(Code.IntLiteral(BigInt(idx))))
          case LocalAnon(ident)             => boxed(anonIdent(ident))
          case LocalAnonMut(ident)          => boxed(anonIdent(ident))
          case StringWindow.ExactChar(test) =>
            innerToValue(If(test, Expr.TrueExpr, Expr.FalseExpr))
          case StringLoop(fold)                      => stringLoop(fold)
          case block @ LetMut(LocalAnonMut(m), span) =>
            intPlan(block).flatMap {
              case Some(plan) => intLoop(plan)
              case None       =>
                bindAnon(m) {
                  for {
                    ident <- getAnon(m)
                    decl = Code.DeclareVar(
                      Nil,
                      Code.TypeIdent.BValue,
                      ident,
                      None
                    )
                    res <- innerToValue(span)
                  } yield decl +: res
                }
            }
          case Literal(lit)                 => literal(lit)
          case CursorZero                   => pv(Code.IntLiteral.Zero)
          case If(cond, thenExpr, elseExpr) =>
            (boolToValue(cond), innerToValue(thenExpr), innerToValue(elseExpr))
              .flatMapN { (c, thenC, elseC) =>
                Code.ValueLike.ifThenElseV(c, thenC, elseC)(newLocalName)
              }
          case SwitchVariant(on, famArities, cases, default) =>
            innerToValue(on).flatMap { onVL =>
              onVL.onExpr { onExpr =>
                for {
                  variantName <- newLocalName("variant")
                  resultName <- newLocalName("switch_res")
                  caseBlocks <- cases.traverse { case (variant, branch) =>
                    innerToValue(branch).map { branchVL =>
                      (
                        Code.IntLiteral(variant),
                        Code.block(resultName := branchVL, Code.Break)
                      )
                    }
                  }
                  defaultVL <- default.traverse(innerToValue)
                } yield {
                  val layout = EnumLayout.of(famArities)

                  val (labeled, last) =
                    defaultVL match {
                      case Some(v) =>
                        (
                          caseBlocks.toList,
                          Code.block(resultName := v, Code.Break)
                        )
                      case None =>
                        // Only the listed variants can reach a switch
                        // without a default. Making the last of them the
                        // default label tells the C compiler that, so it
                        // does not range check the variant, and can see
                        // that the result is always assigned.
                        (caseBlocks.init, caseBlocks.last._2)
                    }
                  val switchStmt = Code.Switch(variantName, labeled, last)

                  Code.WithValue(
                    Code.DeclareVar(
                      Nil,
                      Code.TypeIdent.Int,
                      variantName,
                      Some(layout.variantOf(onExpr))
                    ) +
                      Code.DeclareVar(
                        Nil,
                        Code.TypeIdent.BValue,
                        resultName,
                        None
                      ) +
                      switchStmt,
                    resultName
                  )
                }
              }(newLocalName)
            }
          case Always.SetChain(setmuts, result) =>
            (
              setmuts.traverse { case (LocalAnonMut(mut), v) =>
                for {
                  name <- getAnon(mut)
                  vl <- innerToValue(v)
                } yield (name := vl)
              },
              result match {
                case loop @ WhileExpr(_, _, _) =>
                  whileValue(loop, setmuts.iterator.map(_._1).toSet)
                case _ => innerToValue(result)
              }
            ).mapN { (assigns, result) =>
              Code.Statements(assigns) +: result
            }
          case Always(cond, thenExpr) =>
            innerToValue(thenExpr).flatMap(afterTrueBool(cond, _))
          case GetEnumElement(arg, _, index, _, famArities) =>
            val layout = EnumLayout.of(famArities)
            innerToValue(arg).flatMap { v =>
              v.onExpr(e => pv(layout.field(e, index)))(newLocalName)
            }
          case GetStructElement(arg, index, _) =>
            (innerToValue(arg), productCalls).flatMapN { (v, selected) =>
              val direct = arg match {
                case Local(n)      => selected.contains(Right(n))
                case id: LocalAnon => selected.contains(Left(id))
                case _             => false
              }
              v.onExpr { e =>
                if (direct) pv(e.select(ProductValues.field(index)))
                else pv(ProductValues.getField(e, Code.IntLiteral(index)))
              }(newLocalName)
            }
          case makeEnum @ MakeEnum(variant, arity, famArities) =>
            // this is a closure over variant, we rewrite this
            if (arity == 0)
              pv(EnumLayout.of(famArities).constant(variant))
            else {
              val named =
                // safe because arity > 0
                NonEmptyList.fromListUnsafe(
                  Idents.allSimpleIdents
                    .take(arity)
                    .map(nm => Identifier.Name(nm))
                    .toList
                )
              // This relies on optimizing App(MakeEnum, _) otherwise
              // it creates an infinite loop.
              // Also, this we should cache creation of Lambda/Closure values
              innerToValue(
                Lambda(
                  Nil,
                  None,
                  named,
                  applyArgs(makeEnum, named.map(Local(_)))
                )
              )
            }
          case MakeStruct(arity) =>
            if (arity == 0) pv(RuntimeIdent("bsts_unit_value")())
            else boxFn(ProductValues.allocator(arity), arity).widen
          case ZeroNat =>
            pv(RuntimeIdent("BSTS_NAT_0"))
          case SuccNat =>
            val arg = Identifier.Name("nat")
            // This relies on optimizing App(SuccNat, _) otherwise
            // it creates an infinite loop.
            // Also, this we should cache creation of Lambda/Closure values
            innerToValue(
              Lambda(
                Nil,
                None,
                NonEmptyList.one(arg),
                applyArgs(SuccNat, NonEmptyList.one(Local(arg)))
              )
            )
          case v: StringSlice[K] => cursorValue(v)
          case PrevNat(of)       =>
            innerToValue(of).flatMap { argVL =>
              Code.ValueLike.applyArgs(
                RuntimeIdent("BSTS_NAT_PREV"),
                NonEmptyList.one(argVL)
              )(newLocalName)
            }
          case loop @ WhileExpr(_, _, _) => whileValue(loop, Set.empty)
        }

      def whileValue(
          loop: WhileExpr[K],
          initialized: Set[LocalAnonMut]
      ): T[Code.ValueLike] =
        for {
          stmt <- whileStatement(
            loop,
            initialized,
            innerToValue(loop.effectExpr)
          )
          res <- innerToValue(loop.result)
        } yield stmt +: res

      def whileStatement(
          loop: WhileExpr[K],
          initialized: Set[LocalAnonMut],
          body: T[Code.ValueLike]
      ): T[Code.Statement] =
        withLoopCalls(loop, initialized) {
          (boolToValue(loop.cond), body, newLocalName("cond"))
            .mapN { (cond, effect, condVar) =>
              Code.Statements(
                Code.DeclareVar(Nil, Code.TypeIdent.Bool, condVar, None),
                condVar := cond,
                Code.While(
                  condVar,
                  Code.Block(
                    NonEmptyList
                      .one(condVar := cond)
                      .prependList(effect.discardValue.toList)
                  )
                )
              )
            }
        }

      def fnStatement(
          fnName: Code.Ident,
          fn: Lambda[K],
          worker: Option[Worker[K]]
      ): T[Code.Statement] =
        inFnStatement(fn match {
          case Lambda(captures, name, args, expr) =>
            // Both branches build a computation that runs inside bindAll
            // below. The worker reuses this lambda's parameters, and each
            // handleLet can shadow them just as in the ordinary body.
            val value = worker match {
              case None    => innerToValue(expr)
              case Some(w) =>
                val result = buildProductArgs(w.result.fields)(
                  Code.CompoundLiteral(w.layout.tpe, _)
                )
                w.result.lets.foldLeft(result) { case (in, (n, rhs)) =>
                  handleLet(n, rhs, in)
                }
            }
            val body = value.map(Code.returnValue(_))
            val body1 = name match {
              case None      => body
              case Some(rec) =>
                recursiveName(
                  fnName,
                  rec,
                  isClosure = captures.nonEmpty,
                  arity = fn.arity
                )(body)
            }

            bindAll(args) {
              for {
                argParams <- args.traverse { b =>
                  getBinding(b).map(i => Code.Param(Code.TypeIdent.BValue, i))
                }
                fnBody <- body1
                allArgs =
                  if (captures.isEmpty) argParams
                  else {
                    Code.Param(
                      Code.TypeIdent.BValue.ptr,
                      slotsArgName
                    ) :: argParams
                  }
              } yield {
                // Nothing outside this file calls generated functions.
                def declare(id: Code.Ident, tpe: TypeIdent) =
                  Code.DeclareFn(
                    Code.Attr.Static :: Nil,
                    tpe,
                    id,
                    allArgs.toList,
                    Some(Code.block(fnBody))
                  )
                worker match {
                  case None    => declare(fnName, TypeIdent.BValue)
                  case Some(w) =>
                    declare(w.name, w.layout.tpe) + w.wrapper(allArgs.toList)
                }
              }
            }
        })

      def renderTop(k: K, p: PackageName, b: Bindable, expr: Expr[K]): T[Unit] =
        inTop(k, p, b) {
          expr match {
            case fn: Lambda[K] if isIdentity(fn) =>
              // Preserve each scoped name, but share the lifted function pointer.
              for {
                name <- globalIdent(k, p, b)
                shared <- liftedFnName(fn)
                _ <- appendStatement(Code.DefineAlias(name, shared))
              } yield ()
            case fn: Lambda[K] if fn.captures.isEmpty =>
              for {
                fnName <- globalIdent(k, p, b)
                stmt <- fnStatement(fnName, fn, workers.get(fnName))
                _ <- appendStatement(stmt)
              } yield ()
            case someValue =>
              // TODO: if we can create the value statically, we don't
              // need the bsts_read_or_build trick
              //
              // we materialize an Atomic value to hold the static data
              // then we generate a function to populate the value
              for {
                vl <- innerToValue(someValue)
                value <- staticValueName(k, p, b)
                consFn <- constructorFn(k, p, b)
                readFn <- globalIdent(k, p, b)
                _ <- makeConstructorsStatement(value, consFn, vl, readFn)
              } yield ()
          }
        }

      def makeConstructorsStatement(
          value: Code.Ident,
          consFn: Code.Ident,
          vl: Code.ValueLike,
          readFn: Code.Ident
      ): T[Unit] =
        // TODO: if we can create the value statically, we don't
        // need the bsts_read_or_build trick
        //
        // we materialize an Atomic value to hold the static data
        // then we generate a function to populate the value
        for {
          _ <- appendStatement(
            Code.DeclareVar(
              Code.Attr.Static :: Nil,
              Code.TypeIdent.AtomicBValue,
              value,
              Some(RuntimeIdent("BSTS_TOP_LEVEL_UNINIT"))
            )
          )
          _ <- appendStatement(
            Code.DeclareFn(
              Code.Attr.Static :: Nil,
              Code.TypeIdent.BValue,
              consFn,
              Nil,
              Some(Code.block(Code.returnValue(vl)))
            )
          )
          res = RuntimeIdent("bsts_read_or_build")(value.addr, consFn)
          _ <- appendStatement(
            Code.DeclareFn(
              Code.Attr.Static :: Nil,
              Code.TypeIdent.BValue,
              readFn,
              Nil,
              Some(Code.block(Code.returnValue(res)))
            )
          )
        } yield ()

      def renderMain(p: PackageName, b: Bindable, mainRun: Code.Ident): T[Unit]
      def renderTests(values: List[(PackageName, Package.TestEntry[Any])]): T[
        Unit
      ]
    }

    object Env {
      def impl: Env = {
        type ErrorOr[A] = EitherT[Eval, Error, A]
        type StateF[S] = [A] =>> StateT[ErrorOr, S, A]

        def catsMonad[S]: Monad[StateF[S]] =
          implicitly

        new Env {
          import matchless._

          sealed abstract class BindingKind {
            def ident: Code.Ident
          }
          object BindingKind {
            case class Normal(
                bn: Bindable,
                idx: Int,
                localFn: Option[DirectFnRef]
            ) extends BindingKind {
              val ident = Code.Ident(
                Idents.escape("bsts_c_b_", bn.sourceCodeRepr + idx.toString)
              )
            }
            case class Recursive(
                ident: Code.Ident,
                isClosure: Boolean,
                arity: Int,
                idx: Int
            ) extends BindingKind
          }
          case class BindState(count: Int, stack: List[BindingKind]) {
            def pop: BindState =
              // by invariant this tail should never fail
              copy(stack = stack.tail)

            def nextBind(
                bn: Bindable,
                directFn: Option[DirectFnRef] = None
            ): BindState =
              copy(
                count = count + 1,
                BindingKind.Normal(bn, count, directFn) :: stack
              )

            def nextRecursive(
                fnName: Code.Ident,
                isClosure: Boolean,
                arity: Int
            ): BindState =
              copy(
                count = count + 1,
                BindingKind.Recursive(fnName, isClosure, arity, count) :: stack
              )
          }

          object BindState {
            val empty: BindState = BindState(0, Nil)
          }

          case class LoopCalls(
              stable: Expr[K] => Boolean,
              calls: VectorMap[Code.Expression, Code.Ident]
          )

          case class State(
              allValues: AllValues,
              externals: ExternalResolver,
              includeSet: Set[Code.Include],
              includes: Chain[Code.Include],
              stmts: Chain[Code.Statement],
              currentTop: Option[(K, PackageName, Bindable)],
              forwardDeclaration: Option[Code.Ident],
              productCalls: Map[SplitProducts.Binding, Code.Ident],
              binds: Map[Bindable, BindState],
              loopCalls: Option[LoopCalls],
              nativeInts: Map[Code.Ident, T[Code.ValueLike]],
              proofsLeft: Int,
              counter: Long,
              identCache: SortedMap[Expr[K], Code.Ident],
              staticFunctions: Map[Code.Ident, Code.Ident],
              staticStringCache: Map[List[Int], Code.Ident],
              // the function that reads each allocated literal
              staticLiteralCache: Map[Lit, Code.Ident]
          ) {
            def finalFile: Doc =
              Doc.intercalate(
                Doc.hardLine,
                includes.iterator.map(Code.toDoc(_)).toList
              ) +
                Doc.hardLine + Doc.hardLine + ClangGen.runtimeCheck +
                Doc.hardLine + Doc.hardLine +
                Doc.intercalate(
                  Doc.hardLine + Doc.hardLine,
                  stmts.iterator.map(Code.toDoc(_)).toList
                )

            def include(incl: Code.Include): State =
              if (includeSet(incl)) this
              else
                copy(
                  includeSet = includeSet + incl,
                  includes = includes :+ incl
                )
          }

          object State {
            def init(
                allValues: AllValues,
                externals: ExternalResolver
            ): State = {
              val defaultIncludes =
                List(Code.Include.quote("bosatsu_runtime.h"))

              val keyOrder = Order.fromOrdering(using ns.keyOrder)
              State(
                allValues,
                externals,
                Set.empty ++ defaultIncludes,
                Chain.fromSeq(defaultIncludes),
                Chain.empty,
                None,
                None,
                Map.empty,
                Map.empty,
                None,
                Map.empty,
                if (specializeIntLoops) IntLoop.compilationBudget else 0,
                0L,
                SortedMap.empty(using
                  Expr.exprOrder[K](using keyOrder).toOrdering
                ),
                Map.empty,
                Map.empty,
                Map.empty
              )
            }
          }

          type T[A] = StateT[ErrorOr, State, A]

          implicit val monadImpl: Monad[T] = catsMonad[State]

          def run(
              pm: AllValues,
              externals: ExternalResolver,
              t: T[Unit]
          ): Either[Error, Doc] =
            t.run(State.init(pm, externals))
              .value // get the value out of the EitherT
              .value // evaluate the Eval
              .map(_._1.finalFile)

          def appendStatement(stmt: Code.Statement): T[Unit] =
            StateT.modify { s =>
              val before = stmt match {
                // Lifted callbacks and static closure initializers precede
                // the enclosing definition. A direct call needs the same
                // prototype even when the function is never boxed.
                case fn: Code.DeclareFn
                    if s.forwardDeclaration.contains(fn.ident) ||
                      s.staticFunctions.contains(fn.ident) =>
                  fn.copy(value = None) +: s.stmts
                case _ => s.stmts
              }
              s.copy(stmts = before :+ stmt)
            }

          // Only functions used as values need a closure. The address of
          // this immutable object remains valid even if the value escapes.
          def boxFn(ident: Code.Ident, arity: Int): T[Code.Expression] =
            update { s =>
              val values = s.staticFunctions
              def address(name: Code.Ident) =
                RuntimeIdent("BSTS_VALUE_FROM_PTR")(name.addr)

              values.get(ident) match {
                case Some(name) => (s, address(name))
                case None       =>
                  val name = Code.Ident(s"bsts_c_fn_${values.size}")
                  val decl = DeclareVar(
                    Code.Attr.Static :: Nil,
                    TypeIdent.Named("const BSTS_Closure"),
                    name,
                    Some(
                      RuntimeIdent("BSTS_STATIC_FN_INIT")(
                        IntLiteral(arity),
                        ident
                      )
                    )
                  )
                  val next = s.copy(
                    staticFunctions = values.updated(ident, name),
                    stmts = s.stmts :+ decl
                  )
                  (next, address(name))
              }
            }

          def errorRes[A](e: => Error): EitherT[Eval, Error, A] =
            EitherT[Eval, Error, A](Eval.later(Left(e)))

          def error[A](e: => Error): T[A] =
            StateT(_ => errorRes(e))

          def result[A](s: State, a: A): EitherT[Eval, Error, (State, A)] =
            EitherT[Eval, Error, (State, A)](
              Eval.now(Right((s, a)))
            )

          def update[A](fn: State => (State, A)): T[A] =
            StateT(s =>
              EitherT[Eval, Error, (State, A)](Eval.now(Right(fn(s))))
            )

          def tryUpdate[A](fn: State => Either[Error, (State, A)]): T[A] =
            StateT(s => EitherT[Eval, Error, (State, A)](Eval.now(fn(s))))

          def read[A](fn: State => A): T[A] =
            StateT(s =>
              EitherT[Eval, Error, (State, A)](Eval.now(Right((s, fn(s)))))
            )

          def tryRead[A](fn: State => Either[Error, A]): T[A] =
            StateT(s =>
              EitherT[Eval, Error, (State, A)](Eval.now(fn(s).map((s, _))))
            )

          def globalIdent(k: K, pn: PackageName, bn: Bindable): T[Code.Ident] =
            tryUpdate { s =>
              val depKey = ns.depFor(k, pn)
              s.externals(depKey, pn, bn) match {
                case Some((incl, ident, _)) =>
                  // TODO: suspect that we are ignoring arity here
                  val withIncl = s.include(incl)
                  Right((withIncl, ident))
                case None =>
                  val key = (depKey, pn, bn)
                  s.allValues.get(key) match {
                    case Some((_, ident)) => Right((s, ident))
                    case None             =>
                      val scope: String = Show[K].show(depKey)
                      Left(
                        ClangGen.Error.UnknownValue(
                          scope,
                          pn,
                          bn,
                          s.currentTop.map { case (k1, p1, b1) =>
                            (Show[K].show(k1), p1, b1)
                          }
                        )
                      )
                  }
              }
            }

          def bind[A](
              bn: Bindable,
              directFn: Option[DirectFnRef]
          )(in: T[A]): T[A] = {
            val init: T[Unit] = update { s =>
              val bs0 = s.binds.get(bn) match {
                case None     => BindState.empty
                case Some(bs) => bs
              }
              val bs1 = bs0.nextBind(bn, directFn)
              (s.copy(binds = s.binds.updated(bn, bs1)), ())
            }

            val uninit: T[Unit] = update { s =>
              val bs1 = s.binds.get(bn) match {
                case Some(bs) => bs.pop
                case None     => sys.error(s"bindable $bn no longer in $s")
              }
              (s.copy(binds = s.binds.updated(bn, bs1)), ())
            }

            for {
              _ <- init
              a <- in
              _ <- uninit
            } yield a
          }
          def getBinding(bn: Bindable): T[Code.Ident] =
            tryRead { s =>
              s.binds.get(bn) match {
                case Some(bs) => Right(bs.stack.head.ident)
                case None     => Left(ClangGen.Error.Unbound(bn, s.currentTop))
              }
            }
          def bindAnon[A](idx: Long)(in: T[A]): T[A] =
            // in the future we see the scope of the binding which matters for GC, but here
            // we don't care
            in

          // a recursive function needs to remap the Bindable to the top-level mangling
          def recursiveName[A](
              fnName: Code.Ident,
              bn: Bindable,
              isClosure: Boolean,
              arity: Int
          )(in: T[A]): T[A] = {
            val init: T[Unit] = update { s =>
              val bs0 = s.binds.get(bn) match {
                case Some(bs) => bs
                case None     => BindState.empty
              }
              val bs1 = bs0.nextRecursive(fnName, isClosure, arity)
              (s.copy(binds = s.binds.updated(bn, bs1)), ())
            }

            val uninit: T[Unit] = update { s =>
              val bs1 = s.binds.get(bn) match {
                case Some(bs) => bs.pop
                case None     => sys.error(s"bindable $bn no longer in $s")
              }
              (s.copy(binds = s.binds.updated(bn, bs1)), ())
            }

            for {
              _ <- init
              a <- in
              _ <- uninit
            } yield a
          }

          val nextCnt: T[Long] =
            StateT { s =>
              val cnt = s.counter
              val s1 = s.copy(counter = cnt + 1L)
              result(s1, cnt)
            }

          // used for temporary variables of type BValue
          def newLocalName(tag: String): T[Code.Ident] =
            nextCnt.map { cnt =>
              Code.Ident(Idents.escape("bsts_c_l_", tag + cnt.toString))
            }
          def newTopName(tag: String): T[Code.Ident] =
            nextCnt.map { cnt =>
              Code.Ident(Idents.escape("bsts_c_t_", tag + cnt.toString))
            }
          // record that this name is a top level function, so applying it can be direct
          def directFn(
              k: K,
              pack: PackageName,
              b: Bindable
          ): T[Option[(Code.Ident, Int)]] =
            StateT { s =>
              def loop(
                  state: State,
                  key: (K, PackageName, Bindable),
                  seen: Set[(K, PackageName, Bindable)]
              ): EitherT[Eval, Error, (State, Option[(Code.Ident, Int)])] =
                if (seen(key)) result(state, None)
                else
                  state.allValues.get(key) match {
                    case Some((fn: matchless.Lambda[K], ident))
                        if fn.captures.isEmpty =>
                      // Identity aliases also share the same static closure.
                      val target =
                        if (isIdentity(fn))
                          state.identCache.getOrElse(Expr.Identity, ident)
                        else ident
                      // A lifted callback can call the enclosing definition
                      // by its global name before its body is emitted. Local
                      // recursive calls already see their own definition.
                      val isSelf = state.currentTop.exists {
                        case (scope, p, name) =>
                          name == key._3 && p == key._2 && ns.keyOrder.equiv(
                            scope,
                            key._1
                          )
                      }
                      val next =
                        if (isSelf)
                          state.copy(forwardDeclaration = Some(target))
                        else state
                      result(next, Some((target, fn.arity)))
                    case Some((matchless.Global(nextK, nextPack, nextB), _)) =>
                      val nextKey =
                        (ns.depFor(nextK, nextPack), nextPack, nextB)
                      loop(state, nextKey, seen + key)
                    case None =>
                      // this is external
                      val (depKey, pn, bn) = key
                      state.externals(depKey, pn, bn) match {
                        case Some((incl, ident, arity)) if arity > 0 =>
                          val withIncl = state.include(incl)
                          result(withIncl, Some((ident, arity)))
                        case _ => result(state, None)
                      }
                    case _ =>
                      result(state, None)
                  }

              loop(s, (ns.depFor(k, pack), pack, b), Set.empty)
            }

          def directFn(b: Bindable): T[Option[DirectFnRef]] =
            read { s =>
              s.binds.get(b) match {
                case Some(
                      BindState(_, BindingKind.Recursive(n, c, a, _) :: _)
                    ) =>
                  Some((n, c, a))
                case Some(
                      BindState(
                        _,
                        BindingKind.Normal(_, _, some @ Some(_)) :: _
                      )
                    ) =>
                  some
                case _ =>
                  None
              }
            }

          def withLoopCalls(
              loop: Expr[K],
              initialized: Set[LocalAnonMut]
          )(body: T[Code.Statement]): T[Code.Statement] = {
            val stable = ExprAnalysis.stableLoopCallees(loop, initialized)
            val current = LoopCalls(stable, VectorMap.empty)
            for {
              outer <- update(s =>
                (s.copy(loopCalls = Some(current)), s.loopCalls)
              )
              stmt <- body
              calls <- update(s =>
                (s.copy(loopCalls = outer), s.loopCalls.toList.flatMap(_.calls))
              )
            } yield calls.foldRight(stmt) { case ((value, name), rest) =>
              DeclareVar(
                Nil,
                TypeIdent.Named("const BSTS_Call"),
                name,
                Some(RuntimeIdent("bsts_prepare_call")(value))
              ) + rest
            }
          }

          def preparedCall(
              fn: Expr[K],
              value: Code.ValueLike
          ): T[Option[Code.Ident]] =
            update { s =>
              (s.loopCalls, value) match {
                case (Some(loop), expr: Code.Expression) if loop.stable(fn) =>
                  loop.calls.get(expr) match {
                    case Some(name) => (s, Some(name))
                    case None       =>
                      val name = Code.Ident(s"bsts_c_l_call${s.counter}")
                      val next =
                        loop.copy(calls = loop.calls.updated(expr, name))
                      (
                        s.copy(loopCalls = Some(next), counter = s.counter + 1),
                        Some(name)
                      )
                  }
                case _ => (s, None)
              }
            }

          def intPlan(block: LetMut[K]): T[Option[IntLoop.Plan[K]]] =
            update { s =>
              val (plan, left) = IntLoop.plan(block, s.proofsLeft)
              if (left == s.proofsLeft) (s, plan)
              else (s.copy(proofsLeft = left), plan)
            }

          def withNative[A](
              bindings: Map[Code.Ident, T[Code.ValueLike]]
          )(in: T[A]): T[A] =
            for {
              prev <- update(s =>
                (s.copy(nativeInts = s.nativeInts ++ bindings), s.nativeInts)
              )
              result <- in
              _ <- update(s => (s.copy(nativeInts = prev), ()))
            } yield result

          def boxed(id: Code.Ident): T[Code.ValueLike] =
            StateT { s =>
              s.nativeInts.get(id) match {
                case None       => result(s, id)
                case Some(read) => read.run(s)
              }
            }

          def inFnStatement[A](ta: T[A]): T[A] =
            for {
              outer <- update { s =>
                val inner = s.copy(
                  binds = Map.empty,
                  loopCalls = None,
                  nativeInts = Map.empty
                )
                (inner, (s.binds, s.loopCalls, s.nativeInts))
              }
              a <- ta
              _ <- update { s =>
                (
                  s.copy(
                    binds = outer._1,
                    loopCalls = outer._2,
                    nativeInts = outer._3
                  ),
                  ()
                )
              }
            } yield a

          def inTop[A](k: K, p: PackageName, bn: Bindable)(ta: T[A]): T[A] =
            for {
              bindState <- update { (s: State) =>
                (
                  s.copy(
                    binds = Map.empty,
                    currentTop = Some((k, p, bn)),
                    productCalls = calls(generatedName(k, p, bn))
                  ),
                  s.binds
                )
              }
              a <- ta
              _ <- update { (s: State) =>
                val outer = s.copy(
                  currentTop = None,
                  forwardDeclaration = None,
                  productCalls = Map.empty,
                  binds = bindState
                )
                (outer, ())
              }
            } yield a

          val productCalls: T[Map[SplitProducts.Binding, Code.Ident]] =
            StateT(s => result(s, s.productCalls))

          val currentTop: T[Option[(K, PackageName, Bindable)]] =
            StateT((s: State) => result(s, s.currentTop))

          def staticValueName(
              k: K,
              p: PackageName,
              b: Bindable
          ): T[Code.Ident] =
            monadImpl.pure(staticValueIdent(k, p, b))
          def constructorFn(k: K, p: PackageName, b: Bindable): T[Code.Ident] =
            monadImpl.pure(constructorIdent(k, p, b))

          // BSTS_TINY_STRING_MAX_LEN in bosatsu_runtime.h
          val tinyStringMaxBytes: Int = 5

          def staticStringLiteral(s: String): T[Code.ValueLike] = {
            val bytes = s.getBytes(StandardCharsets.UTF_8)
            val key = bytes.iterator.map(byte => byte.toInt & 0xff).toList

            if (bytes.length <= tinyStringMaxBytes) {
              // the runtime holds a string this short in the BValue itself,
              // so the literal is a constant: nothing to declare or to load
              val padded = key.padTo(tinyStringMaxBytes, 0)
              monadImpl.pure(
                RuntimeIdent("BSTS_TINY_STRING_LITERAL")(
                  (Code.IntLiteral(bytes.length) :: padded.map(
                    Code.IntLiteral(_)
                  ))*
                )
              )
            } else {
              // StrLiteral escapes embedded NULs. The runtime uses the byte length.
              def declareStaticStringObject(ident: Code.Ident): T[Unit] =
                appendStatement(
                  Code.DeclareVar(
                    Code.Attr.Static :: Nil,
                    Code.TypeIdent.Named("const BSTS_String"),
                    ident,
                    Some(
                      RuntimeIdent("BSTS_STATIC_STRING_INIT")(
                        Code.IntLiteral(bytes.length),
                        Code.StrLiteral(s)
                      )
                    )
                  )
                )

              for {
                cached <- read(_.staticStringCache.get(key))
                ident <- cached match {
                  case Some(i) => monadImpl.pure(i)
                  case None    =>
                    for {
                      ident <- newTopName("strlit")
                      _ <- declareStaticStringObject(ident)
                      _ <- update { state =>
                        (
                          state.copy(
                            staticStringCache =
                              state.staticStringCache.updated(key, ident)
                          ),
                          ()
                        )
                      }
                    } yield ident
                }
              } yield RuntimeIdent("BSTS_VALUE_FROM_PTR")(ident.addr)
            }
          }

          def staticLiteral(lit: Lit)(
              build: T[Code.ValueLike]
          ): T[Code.ValueLike] =
            for {
              cached <- read(_.staticLiteralCache.get(lit))
              readFn <- cached match {
                case Some(readFn) => monadImpl.pure(readFn)
                case None         =>
                  for {
                    value <- newTopName("lit")
                    consFn <- newTopName("lit_cons")
                    readFn <- newTopName("lit_read")
                    // the literal's statements go inside its constructor,
                    // which is not the function being rendered
                    vl <- inFnStatement(build)
                    _ <- makeConstructorsStatement(value, consFn, vl, readFn)
                    _ <- update { state =>
                      (
                        state.copy(staticLiteralCache =
                          state.staticLiteralCache.updated(lit, readFn)
                        ),
                        ()
                      )
                    }
                  } yield readFn
              }
            } yield readFn()

          // the Code.Ident should be a function with signature:
          // int run_main(BValue main_value, int argc, char** argv)
          def renderMain(
              p: PackageName,
              b: Bindable,
              mainRun: Code.Ident
          ): T[Unit] =
            /*
            int main(int argc, char** argv) {
              BSTS_GC_INIT();
              init_statics();
              atexit(free_statics);
              BValue main_value = <global value>;
              int code = run_main(main_value, argc, argv);
              return code;
            }
             */
            globalValue(ns.rootKey, p, b).flatMap { entry =>
              val mainValue = Code.Ident("main_value")
              val mainRunDeclaration = Code.DeclareFn(
                Nil,
                Code.TypeIdent.Int,
                mainRun,
                List(
                  Code.Param(Code.TypeIdent.BValue, mainValue),
                  Code.Param(Code.TypeIdent.Int, Code.Ident("argc")),
                  Code.Param(
                    Code.TypeIdent.Char.ptr.ptr,
                    Code.Ident("argv")
                  )
                ),
                None
              )
              val mainBody = Code.Statements(
                ClangGen.gcInit().stmt,
                RuntimeIdent("init_statics")().stmt,
                Code.Ident("atexit")(RuntimeIdent("free_statics")).stmt,
                Code.DeclareVar(
                  Nil,
                  Code.TypeIdent.BValue,
                  mainValue,
                  Some(entry)
                ),
                Code.Return(
                  Some(
                    mainRun(mainValue, Code.Ident("argc"), Code.Ident("argv"))
                  )
                )
              )

              val mainFn = Code.declareMain(mainBody)
              appendStatement(mainRunDeclaration) *> appendStatement(mainFn)
            } *> StateT { s =>
              result(
                s.include(Code.Include.angle("stdlib.h"))
                  .include(Code.Include.quote("gc.h")),
                ()
              )
            }

          // The runtime invokes a zero-argument accessor for each test.
          // Direct functions need an accessor that returns the boxed value.
          private def testAccessor(p: PackageName, b: Bindable): T[Code.Ident] =
            directFn(ns.rootKey, p, b).flatMap {
              case None                 => globalIdent(ns.rootKey, p, b)
              case Some((ident, arity)) =>
                for {
                  name <- newTopName("test")
                  value <- boxFn(ident, arity)
                  _ <- appendStatement(
                    Code.DeclareFn(
                      Code.Attr.Static :: Nil,
                      Code.TypeIdent.BValue,
                      name,
                      Nil,
                      Some(Code.block(Code.returnValue(value)))
                    )
                  )
                } yield name
            }

          def renderTests(
              values: List[(PackageName, Package.TestEntry[Any])]
          ): T[Unit] =
            values
              .traverse { case (p, entry) =>
                testAccessor(p, entry.bindable).map { i =>
                  val runFn = entry match {
                    case Package.TestEntry.PlainTest(_, _, _) =>
                      RuntimeIdent("bsts_test_run")
                    case Package.TestEntry.ProgTest(_, _, _) =>
                      RuntimeIdent("bsts_test_run_prog")
                  }
                  (Code.StrLiteral(p.asString), i, runFn)
                }
              }
              .flatMap { packVals =>
                /*
              int main(int argc, char** argv) {
                BSTS_GC_INIT();
                init_statics();
                atexit(free_statics);

                _Bool quiet = bsts_test_argv_has_quiet(argc, argv);
                BSTS_Test_Result[size] results;
                results[0] = bsts_test_run(pack[0], testVal[0], quiet);
                ...
                int code = bsts_test_result_print_summary(size, results);
                return code;
              }
                 */
                val results = Code.Ident("results")
                val quiet = Code.Ident("quiet")
                val quietFn = RuntimeIdent("bsts_test_argv_has_quiet")
                val summaryFn = RuntimeIdent("bsts_test_result_print_summary")
                val testCount = packVals.length
                val allTests = packVals.mapWithIndex {
                  case ((n, tv, runFn), idx) =>
                    results.bracket(Code.IntLiteral(idx)) := runFn(n, tv, quiet)
                }
                val header = Code.Statements(
                  ClangGen.gcInit().stmt,
                  RuntimeIdent("init_statics")().stmt,
                  Code.Ident("atexit")(RuntimeIdent("free_statics")).stmt,
                  Code.DeclareVar(
                    Nil,
                    Code.TypeIdent.Bool,
                    quiet,
                    Some(quietFn(Code.Ident("argc"), Code.Ident("argv")))
                  ),
                  Code.DeclareArray(
                    Nil,
                    Code.TypeIdent.Named("BSTS_Test_Result"),
                    results,
                    Left(testCount)
                  )
                )

                val mainFn = Code.declareMain(
                  header ++
                    allTests +
                    Code.returnValue(
                      summaryFn(Code.IntLiteral(testCount), results)
                    )
                )

                appendStatement(mainFn)
              } *> StateT { s =>
              result(
                s.include(Code.Include.angle("stdlib.h"))
                  .include(Code.Include.quote("gc.h")),
                ()
              )
            }

          def cachedIdent(
              key: Expr[K]
          )(value: => T[Code.Ident]): T[Code.Ident] =
            StateT { s =>
              s.identCache.get(key) match {
                case Some(ident) => result(s, ident)
                case None        =>
                  for {
                    s1Ident <- value.run(s)
                    (s1, ident) = s1Ident
                    // Rendering the body can itself lift functions, including
                    // the shared identity. Keep those entries as well.
                    s2 = s1.copy(identCache = s1.identCache.updated(key, ident))
                    res <- result(s2, ident)
                  } yield res
              }
            }
        }
      }
    }
  }
}

object ClangGen {
  // Bump together with BSTS_RUNTIME_ABI in bosatsu_runtime.h on any
  // incompatible change. Bake the requirement into C so recompiling with
  // a different header cannot silently change the ABI of generated code.
  private[bosatsu] val runtimeAbi = 3
  private val gcInit = RuntimeIdent("BSTS_GC_INIT")
  private val runtimeCheck = Doc.text(
    s"""_Static_assert(BSTS_RUNTIME_ABI == $runtimeAbi, "Incompatible Bosatsu C runtime ABI");"""
  )

  private val integerFromInt: Code.Ident =
    RuntimeIdent("bsts_integer_from_int")

  // BSTS_SMALL_INT_PAYLOAD_BITS in bosatsu_runtime.h: an Int that fits in
  // this many bits, its sign among them, is held in the BValue itself, and
  // the runtime allocates any other.
  private[bosatsu] val smallIntPayloadBits: Int = 63

  sealed abstract class Error {
    def display: Doc =
      this match {
        case Error.UnknownValue(scope, pack, value, inside) =>
          val base =
            Doc.text(show"unknown value in clang codegen: $pack.$value") +
              Doc.text(s" (scope: $scope)")
          inside match {
            case Some((scope1, p, b)) =>
              base + Doc.text(show" referenced from $p.$b") +
                Doc.text(s" (scope: $scope1)")
            case None =>
              base
          }
        case Error.InvariantViolation(message, expr) =>
          Doc.text(s"invariant violation: $message in $expr")
        case Error.NativeBindingConflict(message) =>
          Doc.text(s"native external binding conflict: $message")
        case Error.Unbound(bn, inside) =>
          val base = Doc.text(show"unbound local value: $bn")
          inside match {
            case Some((_, p, b)) =>
              base + Doc.text(show" in $p.$b")
            case None =>
              base
          }
      }
  }

  object Error {
    case class UnknownValue(
        scope: String,
        pack: PackageName,
        value: Bindable,
        inside: Option[(String, PackageName, Bindable)]
    ) extends Error
    case class InvariantViolation(message: String, expr: Expr[Any])
        extends Error
    case class NativeBindingConflict(message: String) extends Error
    case class Unbound(
        bn: Bindable,
        inside: Option[(Any, PackageName, Bindable)]
    ) extends Error
  }

  def apply[S](src: S)(implicit
      CS: CompilationSource[S]
  ): ClangGen[CS.ScopeKey] =
    new ClangGen(CS.namespace(src))
}
