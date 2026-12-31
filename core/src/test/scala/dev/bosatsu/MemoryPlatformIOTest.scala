package dev.bosatsu

import _root_.bosatsu.{TypedAst => proto}
import cats.data.Chain
import cats.syntax.all._
import dev.bosatsu.graph.Memoize
import dev.bosatsu.hashing.Algo
import dev.bosatsu.tool.Output
import org.scalacheck.Prop.forAll

class MemoryPlatformIOTest extends munit.ScalaCheckSuite {
  private type Result[A] = Either[Throwable, A]
  private val platform = MemoryMain.memoryPlatformIO[Result]

  private val served = "https://example.com/served"
  private val refused = "https://example.com/refused"
  private val servedBytes = Bytes.fromUTF8String("what the remote has")
  private val refusal =
    PlatformIO.FetchFailure.HttpStatus(refused, "403 Forbidden")
  // Serves one URI, refuses one, and has nothing else.
  private val remote: MemoryMain.Remote[Result] = { uri =>
    Right(
      if (uri == served) Right(servedBytes)
      else if (uri == refused) Left(refusal)
      else Left(PlatformIO.FetchFailure.Network(uri, "no such host"))
    )
  }
  private val remotePlatform =
    MemoryMain.memoryPlatformIOWithRemote[Result](
      CompilerBuildInfo.constant,
      remote
    )

  test("a URI that names no memory file is answered by the remote") {
    val fetched =
      remotePlatform.fetchBytes(served).runA(MemoryMain.State.empty)
    assert(fetched.exists(_.exists(_.sameBytes(servedBytes))), fetched)
    assertEquals(
      remotePlatform.fetchBytes(refused).runA(MemoryMain.State.empty),
      Right(Left(refusal))
    )

    // A memory URI never reaches the remote.
    val local = Chain("mirror", "copy")
    val localBytes = Bytes.fromUTF8String("what the state has")
    val fromState = MemoryMain.State.empty
      .withFile(local, MemoryMain.FileContent.Bytes(localBytes))
      .map { withLocal =>
        remotePlatform
          .fetchBytes(MemoryMain.memoryUriPrefix + "mirror/copy")
          .runA(withLocal)
      }
    assert(
      fromState.exists(_.exists(_.exists(_.sameBytes(localBytes)))),
      fromState
    )
  }

  test("fetchHash stores what the remote serves only under its own hash") {
    val algo = Algo.blake3Algo
    val path = Chain("cas", "object")
    val rightHash = algo.hash(servedBytes)
    val wrongHash = algo.hash(Bytes.fromUTF8String("something else"))

    val stored = remotePlatform
      .fetchHash(algo, rightHash, path, served)
      .run(MemoryMain.State.empty)
    stored match {
      case Right((state, Right(()))) =>
        assertEquals(
          state.get(path),
          Some(Right(MemoryMain.FileContent.Bytes(servedBytes)))
        )
      case other => fail(s"expected the bytes to be stored, got: $other")
    }

    val mismatch = remotePlatform
      .fetchHash(algo, wrongHash, path, served)
      .run(MemoryMain.State.empty)
    assertEquals(
      mismatch,
      Right(
        (
          MemoryMain.State.empty,
          Left(
            PlatformIO.FetchHashFailure.HashMismatch(
              served,
              wrongHash.toIdent(using algo),
              rightHash.toIdent(using algo)
            )
          )
        )
      )
    )

    assertEquals(
      remotePlatform
        .fetchHash(algo, rightHash, path, refused)
        .run(MemoryMain.State.empty),
      Right((MemoryMain.State.empty, Left(refusal.toHashFailure)))
    )
  }

  test("the simulated remote fails or answers by the words in the URI") {
    val simulated = MemoryMain.simulatedRemote[Result]
    assertEquals(
      simulated("https://example.com/404"),
      Right(
        Left(
          PlatformIO.FetchFailure
            .HttpStatus("https://example.com/404", "404 Not Found")
        )
      )
    )
    assertEquals(
      simulated("https://example.com/network"),
      Right(
        Left(
          PlatformIO.FetchFailure
            .Network("https://example.com/network", "connection reset by peer")
        )
      )
    )
    assertEquals(
      simulated("https://example.com/other"),
      Right(
        Left(
          PlatformIO.FetchFailure.Network(
            "https://example.com/other",
            "fetching https://example.com/other is not implemented yet."
          )
        )
      )
    )
    val noBytes = simulated("https://example.com/hash-mismatch")
    assert(noBytes.exists(_.exists(_.sameBytes(Bytes.empty))), noBytes)
  }

  test("runIn hands back the file system the command left behind") {
    val main = MemoryMain[Result]
    val files = List(
      Chain("src", "Foo.bosatsu") -> "package Foo\n\nmain = 1.add(1)\n"
    )
    val eval = List(
      "tool",
      "eval",
      "--main",
      "Foo",
      "--input",
      "src/Foo.bosatsu",
      "--cache_dir",
      "cache"
    )

    def shown(out: Output[Chain[String]]): String =
      out match {
        case Output.EvaluationResult(_, _, doc) => doc.value.render(80)
        case other => fail(s"expected an evaluation, got: $other")
      }

    val result = for {
      start <- MemoryMain.State.from[Result](files, Nil, Nil)
      first <- main.runIn(start)(eval)
      (afterFirst, firstOut) = first
      second <- main.runIn(afterFirst)(eval)
      (afterSecond, secondOut) = second
      viaRunWith <- main.runWith(files, Nil, Nil)(eval)
    } yield (start, afterFirst, afterSecond, firstOut, secondOut, viaRunWith)

    result match {
      case Left(err) => fail(err.getMessage)
      case Right((start, afterFirst, afterSecond, first, second, viaRunWith)) =>
        assertEquals(shown(first), "2")
        assertEquals(shown(second), "2")
        assertEquals(shown(viaRunWith), "2")
        // The compile cache is what the command wrote: it was not there at the
        // start, it comes back, and a second run from it adds nothing more.
        val cache = Chain.one("cache")
        assertEquals(start.get(cache), None)
        assert(afterFirst.get(cache).exists(_.isLeft), afterFirst.get(cache))
        assertEquals(afterSecond.get(cache), afterFirst.get(cache))
    }

    assert(main.runIn(MemoryMain.State.empty)(List("no-such-command")).isLeft)
  }

  test("a source that cannot be parsed or read is named by its path") {
    val main = MemoryMain[Result]
    def eval(input: String): List[String] =
      List("tool", "eval", "--main", "Foo", "--input", input)
    def message(run: Result[Output[Chain[String]]]): String =
      run match {
        case Left(err) =>
          main.mainExceptionToString(err).getOrElse(err.getMessage)
        case Right(out) => fail(s"expected a failure, got: $out")
      }

    val files = List(
      Chain("src", "Foo.bosatsu") -> "package Foo\n\nmain = (\n"
    )
    val unparsed =
      message(main.runWith(files, Nil, Nil)(eval("src/Foo.bosatsu")))
    // The text ends inside the parentheses: that is where the parser stops.
    assert(unparsed.contains("failed to parse src/Foo.bosatsu:4:1"), unparsed)

    val unread = message(main.runWith(files, Nil, Nil)(eval("src/Bar.bosatsu")))
    assert(unread.contains("failed to parse src/Bar.bosatsu"), unread)

    // Neither says how the memory platform holds a path.
    assert(!unparsed.contains("Chain("), unparsed)
    assert(!unread.contains("Chain("), unread)
  }

  test("interface bundles round trip through binary file contents") {
    val path = Chain.one("bundle.sig")
    val bundle = proto.Interfaces(
      List(proto.Interface(strings = List("A", "Ünicode"), packageName = 1))
    )
    val read = platform
      .writeInterfaceBundle(bundle, path)
      .flatMap(_ => platform.readInterfaceBundle(path))
      .runA(MemoryMain.State.empty)
    assertEquals(read, Right(bundle))
  }

  property("binary file contents compare by content, not by reference") {
    forAll { (left: List[Byte], right: List[Byte]) =>
      val content =
        MemoryMain.FileContent.Bytes(Bytes.copyFromArray(left.toArray))
      val copy = MemoryMain.FileContent.Bytes(Bytes.copyFromArray(left.toArray))
      val other =
        MemoryMain.FileContent.Bytes(Bytes.copyFromArray(right.toArray))
      assert(content.equals(copy))
      assertEquals(content.hashCode, copy.hashCode)
      assertEquals(content.equals(other), left == right)
      assert(!content.equals(MemoryMain.FileContent.Str("")))
    }
  }

  property("stored binary file contents are isolated from caller arrays") {
    forAll { (head: Byte, tail: List[Byte]) =>
      val values = head :: tail
      val paths = List("direct", "write", "atomic").map(Chain.one)
      val source = values.toArray
      val initial = MemoryMain.State.empty
        .withFile(
          paths.head,
          MemoryMain.FileContent.Bytes(Bytes.copyFromArray(source))
        )
        .get
      val state = platform
        .writeBytes(paths(1), Bytes.copyFromArray(source))
        .flatMap(_ =>
          platform.writeFileSetAtomic(
            List(paths(2) -> Bytes.copyFromArray(source))
          )
        )
        .runS(initial)
        .toOption
        .get
      source(0) = (source(0) ^ 0xff).toByte

      paths.foreach { path =>
        val read = platform.readBytes(path)
        val first = read.runA(state).toOption.get.copyToArray
        first(0) = (first(0) ^ 0xff).toByte
        val second = read.runA(state).toOption.get
        assertEquals(second.copyToArray.toList, values)
      }
    }
  }

  test("promise effects are deferred until their StateT actions run") {
    val canPromise = platform.canPromiseF

    var delayedRuns = 0
    val delayed = canPromise.delay {
      delayedRuns += 1
      41
    }
    assertEquals(delayedRuns, 0)
    assertEquals(delayed.runA(MemoryMain.State.empty), Right(41))
    assertEquals(delayedRuns, 1)

    var computedRuns = 0
    val computed = canPromise.compute {
      computedRuns += 1
      42
    }
    assertEquals(computedRuns, 0)
    assertEquals(computed.runA(MemoryMain.State.empty), Right(42))
    assertEquals(computedRuns, 1)

    val promiseResult =
      canPromise.delay(canPromise.unsafeNewPromise[Int]).flatMap { promise =>
        val wait = canPromise.wait(promise)
        val complete = canPromise.completeWith(promise, canPromise.delay(43))
        complete *> wait
      }
    assertEquals(promiseResult.runA(MemoryMain.State.empty), Right(43))

    val writtenPath = Chain.one("promise-output")
    val stateThreaded =
      canPromise.delay(canPromise.unsafeNewPromise[Unit]).flatMap { promise =>
        val write = canPromise.completeWith(
          promise,
          platform.writeBytes(writtenPath, Bytes.copyFromArray(Array[Byte](44)))
        )
        write *> canPromise.wait(promise) *>
          platform.readBytes(writtenPath).map(_.copyToArray.toList)
      }
    assertEquals(
      stateThreaded.runA(MemoryMain.State.empty),
      Right(List[Byte](44))
    )

    val failure = new Exception("memoized failure")
    var failedRuns = 0
    val failedWaits =
      canPromise.delay(canPromise.unsafeNewPromise[Int]).flatMap { promise =>
        val complete = canPromise.completeWith(
          promise,
          canPromise.compute {
            failedRuns += 1
            throw failure
          }
        )
        complete *> canPromise.wait(promise).attempt.flatMap { first =>
          canPromise.wait(promise).attempt.map(second => (first, second))
        }
      }
    val failedResult = failedWaits.runA(MemoryMain.State.empty)
    assert(failedResult.exists { case (first, second) =>
      first.left.toOption.exists(_ eq failure) &&
      second.left.toOption.exists(_ eq failure)
    })
    assertEquals(failedRuns, 1)

    val emptyWait = canPromise.delay(canPromise.unsafeNewPromise[Int]).flatMap {
      promise => canPromise.wait(promise)
    }
    assertEquals(
      emptyWait.runA(MemoryMain.State.empty).left.toOption.map(_.getMessage),
      Some("invariant violation: waited on uninitialized promise")
    )
  }

  test("memoized DAG roots can be constructed before shared dependencies run") {
    val canPromise = platform.canPromiseF
    val moduleIOMonad = platform.moduleIOMonad

    type F[A] = MemoryMain.StateF[Result][A]
    given cats.Monad[F] = moduleIOMonad
    given dev.bosatsu.graph.CanPromise[F] = canPromise

    def run(order: List[Int]): Either[Throwable, (List[Int], List[Int])] = {
      val runs = Array.fill(5)(0)
      val memoized = Memoize.memoizeDag[F, Int, Int] { (node, recur) =>
        node match {
          case 0 =>
            canPromise.compute {
              runs(0) += 1
              10
            }
          case 1 =>
            canPromise.compute {
              runs(1) += 1
              20
            }
          case 2 =>
            recur(0).flatMap { left =>
              recur(1).flatMap { right =>
                canPromise.compute {
                  runs(2) += 1
                  left + right
                }
              }
            }
          case 3 =>
            recur(0).flatMap { left =>
              recur(1).flatMap { right =>
                canPromise.compute {
                  runs(3) += 1
                  left + right
                }
              }
            }
          case 4 =>
            recur(2).flatMap { left =>
              recur(3).flatMap { right =>
                canPromise.compute {
                  runs(4) += 1
                  left + right
                }
              }
            }
          case other =>
            moduleIOMonad.raiseError[Int](new Exception(s"unknown node $other"))
        }
      }
      val roots = (0 to 4).iterator.map(node => node -> memoized(node)).toMap
      order
        .traverse(roots(_))
        .map(values => (values, runs.toList))
        .runA(MemoryMain.State.empty)
    }

    val dependencyFirst = run(List(4, 2, 3, 1, 0))
    val rootsFirst = run(List(0, 1, 2, 3, 4))
    val expected = List(60, 30, 30, 20, 10)
    val expectedRuns = List(1, 1, 1, 1, 1)
    assertEquals(dependencyFirst, Right((expected, expectedRuns)))
    assertEquals(rootsFirst, Right((List(10, 20, 30, 30, 60), expectedRuns)))
  }
}
