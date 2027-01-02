package dev.bosatsu.matchless

import cats.{Eq, Eval, Id}
import cats.collections.HashMap
import cats.syntax.all.*
import dev.bosatsu.{EntryPoints, Externals, PackageName, PredefImpl, Test, Value}
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.edn.Edn
import dev.bosatsu.rankn.Type
import dev.bosatsu.tool.{MixedScopeKey, ShowEdn}
import scala.collection.mutable
import scala.util.control.NoStackTrace

/** A decoded format 1 bundle. Listing entries needs no host. Each link
  * creates a fresh set of lazy globals shared by all entries in that run.
  */
final class Bundle private (
    val tests: List[Bundle.Entry[Type]],
    val mains: List[Bundle.Entry[Option[Type]]],
    val externals: List[(Bundle.Address, Int)],
    private val origins: Bundle.Dependencies,
    private val load: Externals => Map[Bundle.Address, Eval[Value]]
) {
  import Bundle.*

  /** Resolve a package in one step, including type-only dependencies.
    * For runner types, start at the entry's address.origin. A known origin
    * provides its own unmapped packages. An unknown origin returns None.
    */
  def originFor(from: Edn, pack: PackageName): Option[Edn] =
    provider(origins, from, pack)

  /** Check all external names and arities, then return lazy values keyed by
    * their complete addresses. Use this for custom runners. Only force values
    * from trusted bundles. Evaluation can throw or perform host effects.
    */
  def link(host: Externals): Either[String, Map[Bundle.Address, Eval[Value]]] =
    Bundle.checked(load(host))

  /** Omit the selector for the sole main, or the name for a package's
    * sole main. This also works for custom and untyped entries.
    */
  def selectMain(selector: Option[Selector]): Either[String, Entry[Option[Type]]] =
    mains.filter(m => selector.forall(matches(m.address, _))) match {
      case Nil =>
        Left(selector.fold("bundle has no mains")(s => s"unknown bundle main ${display(s)}"))
      case entry :: Nil => Right(entry)
      case choices =>
        Left(s"multiple mains, select one with --main: ${choices.map(_.address.display).mkString(", ")}")
    }

  /** An empty selector list requests all tests. Preserve bundle order and
    * return each entry once, even when selectors overlap.
    */
  def selectTests(selectors: List[Selector]): Either[String, List[Entry[Type]]] = {
    lazy val byPackage = tests.iterator.map(t => t.address.pack -> t.address).toMap
    for {
      _ <- Either.cond(tests.nonEmpty, (), "bundle has no tests")
      _ <- selectors.traverse_ { s =>
        Either.cond(byPackage.get(s._1).exists(matches(_, s)), (), s"unknown bundle test ${display(s)}")
      }
      selected = selectors.iterator.map(_._1).toSet
    } yield if (selected.isEmpty) tests else tests.filter(t => selected(t.address.pack))
  }

  /** Select and link a Bosatsu/Prog::Main without running it. */
  def progMain(
      host: Externals,
      selector: Option[Selector]
  ): Either[String, (Address, Eval[Value])] =
    selectMain(selector).flatMap {
      case Entry(address, Some(tpe)) if tpe.sameAs(Type.ProgMainType) =>
        link(host).map(env => address -> env(address))
      case Entry(address, Some(tpe)) =>
        Left(s"unsupported main runner ${EntryPoints.render(tpe)} for ${address.display}, expected Bosatsu/Prog::Main")
      case Entry(address, None) =>
        Left(s"${address.display} has no runner type. Rebuild with --main-type Bosatsu/Prog::Main.")
    }

  /** Like tool bundle run with supplied stdin and captured output. Pass
    * arguments after the program name. Force the result to execute once.
    */
  def runMain(
      host: Externals,
      selector: Option[Selector],
      args: List[String],
      stdin: String
  ): Either[String, Eval[PredefImpl.ProgRunResult]] =
    progMain(host, selector).map { case (_, main) =>
      main.map(PredefImpl.runProgMain(_, PredefImpl.evalRunArgs(args), stdin)).memoize
    }

  /** Validate all selected runners before execution. Force results in order
    * to run the standard Test and ProgTest entries with shared globals.
    */
  def runTests(
      host: Externals,
      selectors: List[Selector]
  ): Either[String, List[(Address, Eval[Test])]] =
    for {
      selected <- selectTests(selectors)
      runners <- selected.traverse { case Entry(address, tpe) =>
        val runner: Either[String, Value => Test] =
          if (tpe.sameAs(Type.TestType)) Right(Test.fromValue)
          else if (tpe.sameAs(Type.ProgTestType)) Right(Test.fromProg(_, address.selector))
          else Left(s"unsupported test runner ${EntryPoints.render(tpe)} for ${address.display}")
        runner.map(address -> _)
      }
      env <- link(host)
    } yield runners.map { case (address, runTest) =>
      address -> env(address).map(runTest).memoize
    }
}

object Bundle {
  import Edn.*

  /** A package and optional source-level value name, as used by the CLI. */
  type Selector = (PackageName, Option[Bindable])

  private type Dependencies = HashMap[Edn, Map[PackageName, Edn]]

  private def provider(deps: Dependencies, from: Edn, pack: PackageName): Option[Edn] =
    deps.get(from).map(_.getOrElse(pack, from))

  private def matches(address: Address, selector: Selector): Boolean =
    address.pack == selector._1 && selector._2.forall(b => Name.fromBindable(b) == address.name)

  private def display(selector: Selector): String =
    selector._1.asString + selector._2.fold("")(b => "::" + b.sourceCodeRepr)

  final case class Address(origin: Edn, pack: PackageName, name: Name) derives CanEqual {
    def selector: String =
      pack.asString + "::" + Name.decode(name).fold(name.asString)(_.sourceCodeRepr)

    def display: String =
      origin match {
        case _: ENil.type => selector
        case _            => s"$selector in ${Edn.toDoc(origin).render(80)}"
      }
  }

  final case class Entry[+R](address: Address, runner: R)

  // Like MatchlessDecoder, abort the traversal only on our own input errors.
  private final case class Invalid(message: String) extends RuntimeException(message) with NoStackTrace

  private def checked[A](a: => A): Either[String, A] =
    try Right(a)
    catch { case Invalid(message) => Left(message) }

  private def fail(message: String): Nothing = throw Invalid(message)

  private def fields(items: List[Edn]): Map[String, Edn] = {
    val attrs = items.grouped(2).map {
      case EKeyword(key) :: value :: Nil => key -> value
      case _ => fail("expected keyword/value fields")
    }.toMap
    if (attrs.size * 2 != items.length) fail("duplicate field")
    attrs
  }

  private def required(meta: Map[String, Edn], key: String): Edn =
    meta.getOrElse(key, fail(s"missing :$key"))

  private def vector(data: Edn): List[Edn] = data match {
    case EVector(items) => items
    case _              => fail("expected a vector")
  }

  private def name(data: Edn): Name = data match {
    case ESymbol(s) => Name.parse(s).getOrElse(fail(s"invalid name $s"))
    case _          => fail("expected a name key")
  }

  private def packName(data: Edn): PackageName = data match {
    case EString(s) => PackageName.parse(s).getOrElse(fail(s"invalid package name: $s"))
    case _          => fail("expected a package name")
  }

  /** Decode the shared EDN form without linking or evaluating any code.
    * For serialized EDN or JSON, use dev.bosatsu.tool.BundleFile.read.
    */
  def read(data: Edn): Either[String, Bundle] = checked {
    val attrs = data match {
      case EList(ESymbol("bundle") :: rest) => fields(rest)
      case _ => fail("expected a Matchless bundle")
    }
    required(attrs, "format") match {
      case ESymbol("1") => ()
      case _            => fail("unsupported bundle format, expected 1")
    }
    val origins = vector(required(attrs, "origins"))
    // Only explicit-input bundles use bare globals without origin tables.
    // The mixed codec covers library-only bundles as well as Bazel graphs.
    origins match {
      case EList(ESymbol("origin") :: (_: ENil.type) :: _) :: Nil =>
        decode[Unit](attrs, origins)
      case _ => decode[MixedScopeKey](attrs, origins)
    }
  }

  private def decode[K: MatchlessEdn.Origin](
      attrs: Map[String, Edn],
      origins: List[Edn]
  ): Bundle = {
    val origin = summon[MatchlessEdn.Origin[K]].codec
    var deps = HashMap.empty[Edn, Map[PackageName, Edn]]
    val codec = MatchlessEdn.bundleExprCodec[K](k => deps.contains(origin.encode(k)))
    val addresses = mutable.Set.empty[Address]
    val externals = List.newBuilder[(Address, Int)]
    val definitions = List.newBuilder[(Address, Expr[K])]

    def resolve(from: K, pn: PackageName, id: Name): Address = {
      val key = origin.encode(from)
      val owner = provider(deps, key, pn).getOrElse(fail(s"unknown origin ${Edn.toDoc(key).render(80)}"))
      Address(owner, pn, id)
    }

    def load(key: Edn, pack: Edn): Unit = {
      val meta = pack match {
        case EList(ESymbol("package") :: rest) => fields(rest)
        case _ => fail("expected a package")
      }
      val pn = packName(required(meta, "name"))
      meta.get("externals").toList.flatMap(vector).foreach {
        case EVector(n :: ESymbol(arity) :: Nil) =>
          val address = Address(key, pn, name(n))
          if (!addresses.add(address)) fail(s"duplicate external ${address.display}")
          val count = arity.toIntOption.filter(_ >= 0)
            .getOrElse(fail(s"invalid external arity for ${address.display}"))
          externals += address -> count
        case _ => fail("expected [name arity]")
      }
      meta.get("defs").toList.flatMap(vector).foreach {
        case EList(ESymbol("def") :: n :: body :: Nil) =>
          val address = Address(key, pn, name(n))
          // Self references under a lambda are legal. Reserve the address
          // before checking every branch, including branches we never run.
          if (!addresses.add(address)) fail(s"duplicate definition ${address.display}")
          val expr = codec.decode(body).fold(msg => fail(s"${address.display}: $msg"), identity)
          validate(expr, address, (from, pack, id) => {
            val ref = resolve(from, pack, id)
            if (!addresses(ref)) fail(s"${address.display} refers to missing or later ${ref.display}")
          })
          definitions += address -> expr
        case _ => fail("expected (def name body)")
      }
    }

    def checkOrigin(key: Edn): Unit = {
      val _ = origin.decode(key).fold(fail, identity)
    }

    origins.foreach {
      case EList(ESymbol("origin") :: key :: rest) =>
        val meta = fields(rest)
        checkOrigin(key)
        if (deps.contains(key)) fail("duplicate origin")
        val mapping = meta.get("deps") match {
          case None => Map.empty[PackageName, Edn]
          case Some(EMap(pairs)) =>
            val result = pairs.map { case (p, target) =>
              checkOrigin(target)
              if (!deps.contains(target)) fail("unknown or later origin in :deps")
              packName(p) -> target
            }.toMap
            if (result.size != pairs.size) fail("duplicate package in :deps")
            result
          case _ => fail("invalid :deps")
        }
        deps = deps.updated(key, mapping)
        vector(required(meta, "packages")).foreach(load(key, _))
      case _ => fail("expected an origin")
    }

    def root(key: Edn, p: Edn, n: Edn): Address = {
      checkOrigin(key)
      val address = Address(key, packName(p), name(n))
      if (!addresses(address)) fail(s"missing entry point ${address.display}")
      address
    }

    def runner(t: Edn): Type = {
      val entry = ShowEdn.decodeType(t).fold(msg => fail(s"invalid runner type: $msg"), identity)
      if (Type.freeTyVars(entry :: Nil).nonEmpty || Type.metaTvs(entry :: Nil).nonEmpty)
        fail("expected a closed runner type")
      // The show reader also accepts legacy spellings and normalizes empty
      // applications and quantifiers. Never let these select a built-in runner.
      if (!Eq[Edn].eqv(t, ShowEdn.encodeType(entry)))
        fail("invalid runner type encoding")
      entry
    }

    val tests = vector(required(attrs, "tests")).map {
      case EList(ESymbol("test") :: key :: p :: n :: entry :: Nil) =>
        Entry(root(key, p, n), runner(entry))
      case _ => fail("expected (test origin package name type)")
    }
    val mains = vector(required(attrs, "mains")).map {
      case EList(ESymbol("main") :: key :: p :: n :: rest) if rest.size <= 1 =>
        Entry(root(key, p, n), rest.headOption.map(runner))
      case _ => fail("expected (main origin package name [type])")
    }
    if (tests.distinctBy(_.address.pack).size != tests.size) fail("duplicate test package")
    if (mains.distinctBy(_.address).size != mains.size) fail("duplicate main")

    val imports = externals.result()
    val bodies = definitions.result()
    new Bundle(tests, mains, imports, deps, host => {
      val table = host.toMap.iterator.map { case ((p, b), ffi) =>
        (p, Name.fromBindable(b)) -> ffi
      }.toMap
      var env = Map.empty[Address, Eval[Value]]
      imports.foreach { case (address, arity) =>
        val ffi = table.getOrElse((address.pack, address.name), fail(s"missing external ${address.display}"))
        if (ffi.arity != arity)
          fail(s"external ${address.display} expects arity $arity, host supplies ${ffi.arity}")
        env = env.updated(address, Eval.now(ffi.value))
      }
      def delayed(address: Address, expr: Expr[K]): Eval[Value] = {
        // A function can call itself after initialization, but forcing its
        // own unfinished lazy value would otherwise wait forever.
        var ready = false
        val value = ToValue.traverse[Id, K](expr) { (from, pack, id) =>
          val ref = resolve(from, pack, id)
          if (!ready && ref == address) fail(s"cyclic initialization of ${address.display}")
          env(ref)
        }
        value.map { result =>
          ready = true
          result
        }
      }

      bodies.foreach { case (address, expr) =>
        // Alias an earlier cell directly. This preserves laziness and sharing
        // without spending a stack frame per hop when forcing a long chain.
        val value = expr match {
          case Global(from, pack, id) =>
            env.getOrElse(resolve(from, pack, id), delayed(address, expr))
          case _ => delayed(address, expr)
        }
        env = env.updated(address, value)
      }
      env
    })
  }

  private def validate[K](
      expr: Expr[K],
      address: Address,
      checkGlobal: (K, PackageName, Name) => Unit
  ): Unit = {
    def invalid(problem: String): Nothing = fail(s"$problem in ${address.display}")
    Binders.validate(expr).left.foreach(problem => invalid(s"invalid binders: $problem"))

    def checkFamily(family: List[Int]): Unit =
      if (family.exists(_ < 0)) invalid("negative field count")

    ExprTraversal.foldNodes(expr, ()) {
      case (_, Global(from, pack, id)) => checkGlobal(from, pack, id)
      case (_, App(c: ConsExpr, args)) =>
        if (args.length != c.arity) invalid("wrong constructor arity")
      case (_, App(Lambda(_, _, params, _), args)) =>
        if (args.length != params.length) invalid("wrong function arity")
      case (_, MakeStruct(size)) =>
        if (size < 0) invalid("negative field count")
      case (_, MakeEnum(tag, size, family)) =>
        checkFamily(family)
        if (!family.lift(tag).contains(size)) invalid("inconsistent enum constructor")
      case (_, GetEnumElement(_, tag, index, size, family)) =>
        checkFamily(family)
        if (!family.lift(tag).contains(size) || index < 0 || index >= size) invalid("invalid enum projection")
      case (_, GetStructElement(_, index, size)) =>
        if (index < 0 || index >= size) invalid("invalid struct projection")
      case (_, SwitchVariant(_, family, _, _)) =>
        checkFamily(family)
      case (_, CheckVariantSet(_, tags, size, family)) =>
        checkFamily(family)
        if (size.exists(_ < 0)) invalid("negative field count")
        val count = family.length
        if (tags.exists(t => t < 0 || t >= count)) invalid("invalid tag test")
      case _ => ()
    }
  }
}
