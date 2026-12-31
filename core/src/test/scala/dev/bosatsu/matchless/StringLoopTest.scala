package external {
  import cats.Order
  import dev.bosatsu.{Identifier, Par, TestUtils}
  import dev.bosatsu.matchless._
  import dev.bosatsu.matchless.ExprTraversal.{
    allLocalAnonIds,
    allLocalAnonMutIds,
    foldNodes
  }

  // Compile these assertions with the same access as a published backend.
  abstract class StringLoopChecks extends munit.FunSuite {
    test("a backend can inspect a conditional count and its exit expression") {
      TestUtils.checkPackageMap("""
def dots(rest: String, n: Int) -> (Int, String):
  loop rest:
    case "": (n, "")
    case "$.{c}${tail}": dots(tail, n.add(1) if c matches .'.' else n)
""") { packages =>
        val binds = Par.withEC {
          given Order[Unit] = Order.fromOrdering
          val options: LocalPassOptions =
            PassOptions(Pass.defaultSet).localPassOptions
          FromTypedExpr.compile((), packages, options)
        }
        val byName = binds(TestUtils.testPackage).toMap
        byName(Identifier.Name("dots")) match {
          case Lambda(_, _, _, body @ StringLoop(fold)) =>
            assert(fold.inputFirst)
            assert(!fold.startsAtZero)
            assert(allLocalAnonIds(body).nonEmpty)
            assertEquals(allLocalAnonMutIds(fold.finish), Set(fold.state.ident))

            val char =
              fold.char.getOrElse(fail("expected a code point binding"))
            val predicate: ExprOrBool[Unit] =
              StringLoop
                .countWhen(fold.state, fold.update)
                .getOrElse(fail("expected a conditional count"))
            val names = foldNodes(predicate, Set.empty[Identifier.Bindable]) {
              case (acc, Local(name)) => acc + name
              case (acc, _)           => acc
            }
            assertEquals(names, Set(char))
          case _ => fail("expected a string fold")
        }
      }
    }
  }
}

package dev.bosatsu.matchless {
  import external.StringLoopChecks

  class StringLoopTest extends StringLoopChecks
}
