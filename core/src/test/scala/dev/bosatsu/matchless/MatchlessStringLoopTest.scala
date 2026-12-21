package external {
  import dev.bosatsu.{Identifier, TestUtils}
  import dev.bosatsu.matchless._

  // Compile these assertions with the same access as a published backend.
  abstract class MatchlessStringLoopChecks extends munit.FunSuite {
    test("a backend can inspect a conditional count and its exit expression") {
      TestUtils.checkMatchless("""
def dots(rest: String, n: Int) -> (Int, String):
  loop rest:
    case "": (n, "")
    case "$.{c}${tail}": dots(tail, n.add(1) if c matches .'.' else n)
""") { binds =>
        val byName = binds(TestUtils.testPackage).toMap
        byName(Identifier.Name("dots")) match {
          case Lambda(_, _, _, body @ MatchlessStringLoop(fold)) =>
            assert(fold.inputFirst)
            assert(!fold.startsAtZero)
            assert(allLocalAnonIds(body).nonEmpty)
            assertEquals(allLocalAnonMutIds(fold.finish), Set(fold.state.ident))

            val char = fold.char.getOrElse(fail("expected a code point binding"))
            val predicate: ExprOrBool[Unit] =
              MatchlessStringLoop.countWhen(fold.state, fold.update)
                .getOrElse(fail("expected a conditional count"))
            val names = foldNodes(predicate, Set.empty[Identifier.Bindable]) {
              case (acc, Local(name)) => acc + name
              case (acc, _)                     => acc
            }
            assertEquals(names, Set(char))
          case _ => fail("expected a string fold")
        }
      }
    }
  }
}

package dev.bosatsu.matchless {
  import external.MatchlessStringLoopChecks

  class MatchlessStringLoopTest extends MatchlessStringLoopChecks
}
