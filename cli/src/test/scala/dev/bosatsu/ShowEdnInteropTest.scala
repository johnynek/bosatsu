package dev.bosatsu

import dev.bosatsu.tool.{MatchlessShowLaws, ShowEdn}
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll
import us.bpsm.edn.parser.{Parser => EdnParser, Parsers}

private[bosatsu] object EdnInterop extends munit.Assertions {
  def checkOneForm(rendered: String): Unit = {
    val parser = Parsers.newParser(Parsers.defaultConfiguration())
    val parseable = Parsers.newParseable(rendered)
    val parsed: Object = parser.nextValue(parseable)
    val tail: Object = parser.nextValue(parseable)
    assert(!(parsed eq EdnParser.END_OF_INPUT), rendered)
    assert(tail eq EdnParser.END_OF_INPUT, rendered)
  }
}

class ShowEdnInteropTest extends munit.ScalaCheckSuite {
  import EdnInterop.checkOneForm

  override def scalaCheckTestParameters =
    super.scalaCheckTestParameters.withMinSuccessfulTests(40)

  property("edn-java accepts Matchless expressions and predicates") {
    val gen = new matchless.MatchlessEdnGen(Gen.chooseNum(-2, 2))
    forAll(gen.expr(5), gen.bool(5), Gen.choose(1, 120)) { (e, b, width) =>
      checkOneForm(matchless.MatchlessEdn.exprDoc(e).render(width))
      checkOneForm(matchless.MatchlessEdn.boolDoc(b).render(width))
      val show = MatchlessShowLaws.report(List(Identifier.Name("test") -> e))
      checkOneForm(ShowEdn.showDoc(show).render(width))
    }
  }

  test("edn-java parser accepts showDoc output") {
    forAll(Generators.genPackage(Gen.const(()), 5)) { packMap =>
      val packs = packMap.values.toList.map(Package.typedFunctor.void)
      val ifaces = packs.map(Package.interfaceOf)
      checkOneForm(
        ShowEdn.showDoc(packs, ifaces, packageNamesOnly = false).render(120)
      )
    }
  }
}
