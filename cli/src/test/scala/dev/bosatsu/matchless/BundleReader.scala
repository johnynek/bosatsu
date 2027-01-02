package dev.bosatsu.matchless

import cats.{Eq, Eval}
import dev.bosatsu.{Externals, PackageName, Test, Value}
import dev.bosatsu.edn.Edn
import dev.bosatsu.rankn.Type
import dev.bosatsu.tool.ShowEdn

/** A host for the format tests. It sees only serialized data and a table of
  * external implementations, never the compiler's packages or resolver.
  */
private[bosatsu] object BundleReader extends munit.Assertions {
  import Edn.*
  import Bundle.Address
  import MatchlessEdnLaws.read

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
    val bundle = read(Bundle.read(data))
    val env = read(bundle.link(host))
    val tests = bundle.tests.map { case Bundle.Entry(address, entry) =>
      val runner: Value => Test =
        if (entry.sameAs(Type.TestType)) Test.fromValue
        else if (entry.sameAs(Type.ProgTestType)) Test.fromProg(_, address.selector)
        else runners.getOrElse(ShowEdn.encodeType(entry), fail(s"no test runner for $entry"))
      address.pack -> env(address).map(runner)
    }
    // Independently check lossless body round trips and the shared show forms.
    val codec = MatchlessEdn.exprCodec[K]
    val definitions = data match {
      case EList(_ :: rest) => vector(fields(rest)("origins")).flatMap {
        case EList(_ :: key :: attrs) =>
          vector(fields(attrs)("packages")).flatMap { pack =>
            val meta = packageFields(pack)
            readDefinitions(key, packName(meta("name")), meta)
          }
        case _ => fail("expected an origin")
      }
      case _ => fail("expected a bundle")
    }
    definitions.foreach { case (address, body) =>
      assert(Eq[Edn].eqv(codec.encode(read(codec.decode(body))), body), s"noncanonical body in $address")
    }
    Program(tests.toMap, bundle.mains.map(m => m.address -> env(m.address)),
      bundle.mains.map(_.runner), definitions.toMap)
  }
}
