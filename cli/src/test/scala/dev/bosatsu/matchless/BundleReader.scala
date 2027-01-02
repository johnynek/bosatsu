package dev.bosatsu.matchless

import cats.{Eq, Eval, Id}
import dev.bosatsu.{Externals, PackageName, PredefImpl, Test, Value}
import dev.bosatsu.edn.Edn
import dev.bosatsu.rankn.Type
import dev.bosatsu.tool.ShowEdn
import scala.collection.mutable

/** A host for the format tests. It sees only serialized data and a table of
  * external implementations, never the compiler's packages or resolver.
  */
private[bosatsu] object BundleReader extends munit.Assertions {
  import Edn.*
  import MatchlessEdnLaws.read

  case class Address(origin: Edn, pack: PackageName, name: Name)
  object Address {
    given Eq[Address] = Eq.by(a => (a.origin, a.pack, a.name))
  }
  case class Program(
      tests: Map[PackageName, Eval[Test]],
      mains: List[(Address, Eval[Value])],
      mainTypes: List[Option[Type]],
      definitions: Map[Address, Edn]
  ) {
    def checkToolShow(shown: Edn): Unit =
      checkShow(shown, ENil, includePredef = false)

    // Show can include unused lets. Compare every bundled definition in the
    // selected origin, skipping Predef only when tool show omits it.
    def checkShow(shown: Edn, key: Edn, includePredef: Boolean): Unit = {
      val packages = shown match {
        case EList(ESymbol("show") :: rest) => vector(fields(rest)("packages"))
        case _ => fail("expected (show ...)")
      }
      val printed = packages.flatMap { pack =>
        val meta = packageFields(pack)
        readDefinitions(key, packName(meta("name")), meta)
      }.toMap
      definitions.foreach { case (address, body) =>
        if (Eq[Edn].eqv(address.origin, key) && (includePredef || !address.pack.isPredef)) {
          val expected = printed.getOrElse(address, fail(s"missing $address in show"))
          assert(Eq[Edn].eqv(body, expected), s"body differs for $address")
        }
      }
    }
  }

  private def fields(items: List[Edn]): Map[String, Edn] = {
    val attrs = items.grouped(2).map {
      case EKeyword(key) :: value :: Nil => key -> value
      case other => fail(s"invalid fields: $other")
    }.toMap
    assert(attrs.size * 2 == items.length, "duplicate field")
    attrs
  }

  private def vector(data: Edn): List[Edn] = data match {
    case EVector(items) => items
    case other          => fail(s"expected a vector: $other")
  }

  private def name(data: Edn): Name = data match {
    case ESymbol(s) => Name.parse(s).getOrElse(fail(s"invalid name $s"))
    case other      => fail(s"expected a name key, found $other")
  }

  private def packName(data: Edn): PackageName = data match {
    case EString(s) => PackageName.parse(s).getOrElse(fail(s"invalid package name: $s"))
    case other      => fail(s"invalid package name: $other")
  }

  private def packageFields(pack: Edn): Map[String, Edn] =
    pack match {
      case EList(ESymbol("package") :: rest) => fields(rest)
      case _ => fail("expected a package")
    }

  private def readDefinitions(
      key: Edn,
      pn: PackageName,
      meta: Map[String, Edn]
  ): List[(Address, Edn)] =
    meta.get("defs").toList.flatMap(vector).map {
      case EList(ESymbol("def") :: n :: body :: Nil) =>
        Address(key, pn, name(n)) -> body
      case _ => fail("expected (def name body)")
    }

  def link[K: MatchlessEdn.Origin](data: Edn, host: Externals): Program =
    linkWith[K](data, host, Map.empty)

  def linkWith[K: MatchlessEdn.Origin](
      data: Edn,
      host: Externals,
      runners: Map[Edn, Value => Test]
  ): Program = {
    val attrs = data match {
      case EList(ESymbol("bundle") :: rest) => fields(rest)
      case _ => fail("expected a bundle")
    }
    assertEquals(attrs("format"), ESymbol("1"))
    val origin = summon[MatchlessEdn.Origin[K]].codec
    val codec = MatchlessEdn.exprCodec[K]
    val deps = mutable.Map.empty[Edn, Map[PackageName, Edn]]
    val externals = host.toMap.iterator.map { case ((p, b), ffi) =>
      (p, Name.fromBindable(b)) -> ffi
    }.toMap
    val env = mutable.Map.empty[Address, Eval[Value]]
    val defs = Map.newBuilder[Address, Edn]

    def resolve(from: K, pn: PackageName, id: Name): Address = {
      val key = origin.encode(from)
      Address(deps(key).getOrElse(pn, key), pn, id)
    }

    def load(key: Edn, pack: Edn): Unit = {
      val meta = packageFields(pack)
      val pn = packName(meta("name"))
      meta.get("externals").toList.flatMap(vector).foreach {
        case EVector(n :: ESymbol(arity) :: Nil) =>
          val id = name(n)
          val ffi = externals.getOrElse((pn, id), fail(s"missing external $pn::$id"))
          assertEquals(ffi.arity, arity.toInt, s"$pn::$id")
          val address = Address(key, pn, id)
          assert(!env.contains(address), s"duplicate external $address")
          env.update(address, Eval.now(ffi.value))
        case _ => fail("expected [name arity]")
      }
      readDefinitions(key, pn, meta).foreach { case (address, body) =>
        val expr = read(codec.decode(body))
        Binders.validate(expr).left.foreach(problem => fail(s"invalid binders in $address: $problem"))
        // The fragment codec can represent malformed layouts for compiler
        // tests. A backend can lay out the whole family even when the
        // selected tag or the executed arm never uses a bad field count.
        def checkFamily(family: List[Int]): Unit =
          assert(family.forall(_ >= 0), s"negative field count in $address")

        ExprTraversal.foldNodes(expr, ()) {
          case (_, Global(from, pack, id)) =>
            val ref = resolve(from, pack, id)
            assert(env.contains(ref) || Eq[Address].eqv(ref, address), s"$address refers forward to $ref")
          case (_, App(c: ConsExpr, args)) =>
            assert(args.length == c.arity, s"wrong constructor arity in $address")
          case (_, App(Lambda(_, _, params, _), args)) =>
            assert(args.length == params.length, s"wrong function arity in $address")
          case (_, MakeStruct(size)) =>
            assert(size >= 0, s"negative field count in $address")
          case (_, MakeEnum(tag, size, family)) =>
            checkFamily(family)
            assert(family.lift(tag).contains(size), s"inconsistent enum constructor in $address")
          case (_, GetEnumElement(_, tag, index, size, family)) =>
            checkFamily(family)
            assert(family.lift(tag).contains(size) && index >= 0 && index < size,
              s"invalid enum projection in $address")
          case (_, GetStructElement(_, index, size)) =>
            assert(index >= 0 && index < size, s"invalid struct projection in $address")
          case (_, SwitchVariant(_, family, _, _)) =>
            checkFamily(family)
          case (_, CheckVariantSet(_, tags, size, family)) =>
            checkFamily(family)
            assert(size.forall(_ >= 0), s"negative field count in $address")
            val count = family.length
            assert(tags.forall(t => t >= 0 && t < count), s"invalid tag test in $address")
          case _ => ()
        }
        // Standalone syntax normalizes source spellings such as Demo/+.
        // A host linking literal keys cannot rely on that normalization.
        assert(Eq[Edn].eqv(codec.encode(expr), body), s"noncanonical body in $address")
        val value = ToValue.traverse[Id, K](expr) { (from, pack, id) =>
          env(resolve(from, pack, id))
        }
        assert(!env.contains(address), s"duplicate $address")
        env.update(address, value)
        defs += address -> body
      }
    }

    vector(attrs("origins")).foreach {
      case EList(ESymbol("origin") :: key :: rest) =>
        val meta = fields(rest)
        val _ = read(origin.decode(key))
        val mapping = meta.get("deps") match {
          case None => Map.empty[PackageName, Edn]
          case Some(EMap(pairs)) => pairs.map { case (p, target) =>
            assert(deps.contains(target), s"unknown or later origin $target")
            packName(p) -> target
          }.toMap
          case _ => fail("invalid :deps")
        }
        assert(!deps.contains(key), s"duplicate origin $key")
        deps.update(key, mapping)
        vector(meta("packages")).foreach(load(key, _))
      case _ => fail("expected an origin")
    }

    val tests = vector(attrs("tests")).map {
      case EList(ESymbol("test") :: key :: p :: n :: entry :: Nil) =>
        val pn = packName(p)
        // Resolve every runner at link time, but evaluate only on demand.
        val runner: Value => Test = entry match {
          case EString("Bosatsu/Predef::Test") => Test.fromValue
          case EString("Bosatsu/Prog::ProgTest") =>
            v => Test.fromValue(PredefImpl.runProgTest(v, Nil).fold(_ => fail("ProgTest raised"), identity))
          case _ => runners.getOrElse(entry, fail(s"no test runner for $entry"))
        }
        pn -> env(Address(key, pn, name(n))).map(runner)
      case _ => fail("expected (test origin package name entry)")
    }
    assertEquals(tests.map(_._1).distinct.size, tests.size)
    val (mains, types) = vector(attrs("mains")).map {
      case EList(ESymbol("main") :: key :: p :: n :: rest) if rest.size <= 1 =>
        val address = Address(key, packName(p), name(n))
        (address -> env(address)) -> rest.headOption.map(t => read(ShowEdn.decodeType(t)))
      case _ => fail("expected (main origin package name [type])")
    }.unzip
    Program(tests.toMap, mains, types, defs.result())
  }
}
