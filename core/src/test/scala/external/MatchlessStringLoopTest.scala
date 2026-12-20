package external

import dev.bosatsu.{Identifier, Matchless, MatchlessStringLoop, TestUtils}

// Keep this test outside dev.bosatsu so it has the same access as a backend
// that depends on the published compiler.
class MatchlessStringLoopTest extends munit.FunSuite {
  test("a backend can inspect a conditional count and its exit expression") {
    TestUtils.checkMatchless("""
def dots(rest: String, n: Int) -> (Int, String):
  loop rest:
    case "": (n, "")
    case "$.{c}${tail}": dots(tail, n.add(1) if c matches .'.' else n)
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      byName(Identifier.Name("dots")) match {
        case Matchless.Lambda(_, _, _, body @ MatchlessStringLoop(fold)) =>
          assert(fold.inputFirst)
          assert(!fold.startsAtZero)
          assert(Matchless.allLocalAnonIds(body).nonEmpty)
          assertEquals(Matchless.allLocalAnonMutIds(fold.finish), Set(fold.state.ident))

          val char = fold.char.getOrElse(fail("expected a code point binding"))
          val predicate: Matchless.ExprOrBool[Unit] =
            MatchlessStringLoop.countWhen(fold.state, fold.update)
              .getOrElse(fail("expected a conditional count"))
          val names = Matchless.foldNodes(predicate, Set.empty[Identifier.Bindable]) {
            case (acc, Matchless.Local(name)) => acc + name
            case (acc, _)                     => acc
          }
          assertEquals(names, Set(char))
        case _ => fail("expected a string fold")
      }
    }
  }
}
