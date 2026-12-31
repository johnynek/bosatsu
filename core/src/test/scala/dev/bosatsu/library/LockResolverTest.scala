package dev.bosatsu.library

import cats.data.NonEmptyList
import org.scalacheck.{Gen, Prop}
import scala.collection.immutable.{SortedMap, SortedSet}

class LockResolverTest extends munit.ScalaCheckSuite {
  private given Ordering[LibraryIdentity] = libraryIdentityOrdering

  private def id(name: String, version: String): LibraryIdentity =
    (Name(name), Version.unsafe(version))

  private def key(name: String, major: Long): LockKey =
    LockKey(Name(name), major)

  /** What these tests hold for a release is its identity, so they can tell
    * whose is handed back.
    */
  private type Held = LibraryIdentity

  private def release(
      identity: LibraryIdentity,
      exports: List[LibraryIdentity],
      deps: List[LibraryIdentity]
  ): (LibraryIdentity, LockRelease[Held]) =
    identity -> LockRelease(identity, exports, deps, identity)

  private def leaf(
      identity: LibraryIdentity
  ): (LibraryIdentity, LockRelease[Held]) =
    release(identity, Nil, Nil)

  private def wanted(
      identities: LibraryIdentity*
  ): SortedMap[LockKey, Version] =
    identities.iterator
      .map(identity => LockKey.of(identity) -> identity._2)
      .to(SortedMap)

  private def resolve(
      want: SortedMap[LockKey, Version],
      releases: (LibraryIdentity, LockRelease[Held])*
  ): Either[LockResolveError, LockResolution[Held]] =
    LockResolver.resolve(want, None, releases.to(SortedMap))

  private def versions(resolution: LockResolution[Held]): Map[String, String] =
    resolution.libraries.iterator.map { case (lockKey, selected) =>
      lockKey.text -> selected.identity._2.render
    }.toMap

  private def standIns(
      resolution: LockResolution[Held]
  ): Map[String, List[String]] =
    resolution.libraries.iterator.collect {
      case (lockKey, selected) if selected.standsInFor.nonEmpty =>
        lockKey.text -> selected.standsInFor.keys.toList.map(_.render)
    }.toMap

  test("a key is the name with the major version") {
    assertEquals(LockKey.of(id("foo", "4.3.5")).text, "foo_4")
    assertEquals(LockKey.of(id("foo_1", "2.0.0")).text, "foo_1_2")
    assertEquals(
      List(key("b", 1), key("a", 10), key("a", 2)).sorted,
      List(key("a", 2), key("a", 10), key("b", 1))
    )
  }

  test(
    "every edge of a major version is answered by the newest version any release records"
  ) {
    val resolution = resolve(
      wanted(id("user", "1.0.0"), id("other", "1.0.0")),
      release(id("user", "1.0.0"), List(id("dep", "1.0.0")), Nil),
      release(id("other", "1.0.0"), Nil, List(id("dep", "1.1.0"))),
      leaf(id("dep", "1.0.0")),
      leaf(id("dep", "1.1.0"))
    ).fold(error => fail(error.message), identity)

    assertEquals(
      versions(resolution),
      Map("user_1" -> "1.0.0", "other_1" -> "1.0.0", "dep_1" -> "1.1.0")
    )
    assertEquals(standIns(resolution), Map("dep_1" -> List("1.0.0")))
    // Each release comes back with what the caller holds for it, and so does
    // the release it replaces.
    assertEquals(resolution.libraries(key("dep", 1)).held, id("dep", "1.1.0"))
    assertEquals(
      resolution.libraries(key("dep", 1)).standsInFor.toList,
      List(Version.unsafe("1.0.0") -> id("dep", "1.0.0"))
    )
    assertEquals(
      resolution.libraries(key("user", 1)).exports,
      SortedSet(key("dep", 1))
    )
    assertEquals(
      resolution.libraries(key("user", 1)).deps,
      SortedSet.empty[LockKey]
    )
    assertEquals(
      resolution.libraries(key("other", 1)).exports,
      SortedSet.empty[LockKey]
    )
    assertEquals(
      resolution.libraries(key("other", 1)).deps,
      SortedSet(key("dep", 1))
    )
    assertEquals(resolution.core, None)
  }

  test("two major versions of one library are two keys") {
    val resolution = resolve(
      wanted(id("user", "1.0.0"), id("other", "1.0.0")),
      release(id("user", "1.0.0"), Nil, List(id("dep", "1.4.0"))),
      release(id("other", "1.0.0"), Nil, List(id("dep", "2.0.1"))),
      leaf(id("dep", "1.4.0")),
      leaf(id("dep", "2.0.1"))
    ).fold(error => fail(error.message), identity)

    assertEquals(
      versions(resolution),
      Map(
        "user_1" -> "1.0.0",
        "other_1" -> "1.0.0",
        "dep_1" -> "1.4.0",
        "dep_2" -> "2.0.1"
      )
    )
    assertEquals(standIns(resolution), Map.empty[String, List[String]])
  }

  test(
    "a wanted release older than one a dependency needs is an error naming the version to use"
  ) {
    val result = resolve(
      wanted(id("dep", "1.0.0"), id("user", "1.0.0")),
      release(id("user", "1.0.0"), List(id("dep", "1.1.0")), Nil),
      leaf(id("dep", "1.0.0")),
      leaf(id("dep", "1.1.0"))
    )
    assertEquals(
      result,
      Left(
        LockResolveError.WantedTooOld(
          id("dep", "1.0.0"),
          Version.unsafe("1.1.0"),
          id("user", "1.0.0")
        )
      )
    )
    assertEquals(
      result.left.map(_.message),
      Left(
        "dep 1.0.0 is wanted, but user 1.0.0 needs dep 1.1.0: change the wanted version to 1.1.0"
      )
    )
  }

  test("a wanted release may be newer than what the dependencies need") {
    val resolution = resolve(
      wanted(id("dep", "1.2.0"), id("user", "1.0.0")),
      release(id("user", "1.0.0"), List(id("dep", "1.1.0")), Nil),
      leaf(id("dep", "1.1.0")),
      leaf(id("dep", "1.2.0"))
    ).fold(error => fail(error.message), identity)
    assertEquals(
      versions(resolution),
      Map("user_1" -> "1.0.0", "dep_1" -> "1.2.0")
    )
    assertEquals(standIns(resolution), Map("dep_1" -> List("1.1.0")))
  }

  test(
    "a replaced release still decides versions, and what only it reaches is dropped"
  ) {
    // mid 1.0.0 needs low 1.3.0 and only 1.0.0 needs gone. mid 1.1.0 replaces
    // it: low stays at 1.3.0, whatever order the graph is read in, and gone
    // is not kept. Nothing kept records low 1.3.0, so it stands in for the
    // 1.0.0 that top records.
    val resolution = resolve(
      wanted(id("top", "1.0.0"), id("side", "1.0.0")),
      release(
        id("top", "1.0.0"),
        Nil,
        List(id("mid", "1.0.0"), id("low", "1.0.0"))
      ),
      release(id("side", "1.0.0"), Nil, List(id("mid", "1.1.0"))),
      release(
        id("mid", "1.0.0"),
        Nil,
        List(id("low", "1.3.0"), id("gone", "1.0.0"))
      ),
      leaf(id("mid", "1.1.0")),
      leaf(id("low", "1.0.0")),
      leaf(id("low", "1.3.0")),
      leaf(id("gone", "1.0.0"))
    ).fold(error => fail(error.message), identity)

    assertEquals(
      versions(resolution),
      Map(
        "top_1" -> "1.0.0",
        "side_1" -> "1.0.0",
        "mid_1" -> "1.1.0",
        "low_1" -> "1.3.0"
      )
    )
    assertEquals(
      standIns(resolution),
      Map("mid_1" -> List("1.0.0"), "low_1" -> List("1.0.0"))
    )
  }

  test("an edge that is both public and private is public") {
    val resolution = resolve(
      wanted(id("user", "1.0.0")),
      release(
        id("user", "1.0.0"),
        List(id("dep", "1.1.0")),
        List(id("dep", "1.0.0"))
      ),
      leaf(id("dep", "1.0.0")),
      leaf(id("dep", "1.1.0"))
    ).fold(error => fail(error.message), identity)
    val user = resolution.libraries(key("user", 1))
    assertEquals(user.exports, SortedSet(key("dep", 1)))
    assertEquals(user.deps, SortedSet.empty[LockKey])
    assertEquals(user.edges, SortedSet(key("dep", 1)))
    assertEquals(user.key, key("user", 1))
  }

  test(
    "releases that depend on each other once versions are selected are refused"
  ) {
    // a 1.2.0 needs b, and b was built against the older a 1.1.0.
    val result = resolve(
      wanted(id("a", "1.2.0")),
      release(id("a", "1.2.0"), Nil, List(id("b", "1.0.0"))),
      release(id("b", "1.0.0"), Nil, List(id("a", "1.1.0"))),
      leaf(id("a", "1.1.0"))
    )
    assertEquals(
      result,
      Left(LockResolveError.Cycle(NonEmptyList.of(key("a", 1), key("b", 1))))
    )
    assertEquals(
      result.left.map(_.message),
      Left(
        "with one release for each major version these libraries depend on each other: a_1, b_1"
      )
    )
  }

  test(
    "a library sees one major version of each library, counting what its dependencies export"
  ) {
    // user has its own private dep 2.0.0, and via exports dep 1.0.0.
    def graph(viaExports: Boolean) = resolve(
      wanted(id("user", "1.0.0")),
      release(
        id("user", "1.0.0"),
        Nil,
        List(id("via", "1.0.0"), id("dep", "2.0.0"))
      ),
      if (viaExports)
        release(id("via", "1.0.0"), List(id("inner", "1.0.0")), Nil)
      else release(id("via", "1.0.0"), Nil, List(id("inner", "1.0.0"))),
      if (viaExports)
        release(id("inner", "1.0.0"), List(id("dep", "1.0.0")), Nil)
      else release(id("inner", "1.0.0"), Nil, List(id("dep", "1.0.0"))),
      leaf(id("dep", "1.0.0")),
      leaf(id("dep", "2.0.0"))
    )

    val refused = graph(viaExports = true)
    assertEquals(
      refused,
      Left(
        LockResolveError.TwoMajorsVisible(
          key("user", 1),
          NonEmptyList.of(key("dep", 1), key("dep", 2))
        )
      )
    )
    assertEquals(
      refused.left.map(_.message),
      Left(
        "user_1 would see dep_1 and dep_2: a library sees one major version of each library, " +
          "counting what its dependencies export"
      )
    )
    // Another library's private dependency on the other major is its own.
    assertEquals(
      graph(viaExports = false).map(versions(_).get("dep_1")),
      Right(Some("1.0.0"))
    )
  }

  test("a release that was not read is an error, not a smaller graph") {
    assertEquals(
      resolve(wanted(id("user", "1.0.0"))),
      Left(LockResolveError.UnreadRelease(id("user", "1.0.0"), None))
    )
    val edge = resolve(
      wanted(id("user", "1.0.0")),
      release(id("user", "1.0.0"), Nil, List(id("dep", "1.0.0")))
    )
    assertEquals(
      edge,
      Left(
        LockResolveError.UnreadRelease(
          id("dep", "1.0.0"),
          Some(id("user", "1.0.0"))
        )
      )
    )
    assertEquals(
      edge.left.map(_.message),
      Left("dep 1.0.0, which user 1.0.0 needs, was not read")
    )
    assertEquals(
      LockResolveError.UnreadRelease(id("user", "1.0.0"), None).message,
      "user 1.0.0 was not read"
    )
  }

  private val core = id("core_alpha", "10.1.0")

  private def withCore(
      want: SortedMap[LockKey, Version],
      releases: (LibraryIdentity, LockRelease[Held])*
  ): Either[LockResolveError, LockResolution[Held]] =
    LockResolver.resolve(want, Some(core), releases.to(SortedMap))

  test(
    "the core is the toolchain's, whatever version the libraries were built against"
  ) {
    val resolution = withCore(
      wanted(id("user", "1.0.0"), id("other", "1.0.0")),
      leaf(core),
      release(id("user", "1.0.0"), Nil, List(id("core_alpha", "10.0.0"))),
      release(id("other", "1.0.0"), Nil, List(core)),
      leaf(id("core_alpha", "10.0.0"))
    ).fold(error => fail(error.message), identity)

    assertEquals(
      versions(resolution),
      Map("user_1" -> "1.0.0", "other_1" -> "1.0.0")
    )
    assertEquals(
      resolution.core.map(selected =>
        (selected.identity, selected.held, selected.standsInFor.toList)
      ),
      Some(
        (
          core,
          core,
          List(Version.unsafe("10.0.0") -> id("core_alpha", "10.0.0"))
        )
      )
    )
    assertEquals(
      resolution.libraries(key("user", 1)).deps,
      SortedSet(key("core_alpha", 10))
    )

    // The core is kept even when nothing needs it.
    val unused = withCore(
      wanted(id("alone", "1.0.0")),
      leaf(core),
      leaf(id("alone", "1.0.0"))
    )
    assertEquals(unused.map(_.core.map(_.identity)), Right(Some(core)))
    assertEquals(
      unused.map(_.libraries.keys.toList),
      Right(List(key("alone", 1)))
    )
  }

  test("a library that needs a newer core than the toolchain's is an error") {
    val result = withCore(
      wanted(id("user", "1.0.0")),
      leaf(core),
      release(id("user", "1.0.0"), Nil, List(id("core_alpha", "10.2.0"))),
      leaf(id("core_alpha", "10.2.0"))
    )
    assertEquals(
      result,
      Left(
        LockResolveError.CoreTooOld(
          core,
          Version.unsafe("10.2.0"),
          id("user", "1.0.0")
        )
      )
    )
    assertEquals(
      result.left.map(_.message),
      Left(
        "user 1.0.0 needs core_alpha 10.2.0, but the toolchain supplies 10.1.0: use a newer " +
          "toolchain"
      )
    )
  }

  test("a library built for another major version of the core is an error") {
    val result = withCore(
      wanted(id("user", "1.0.0")),
      leaf(core),
      release(id("user", "1.0.0"), Nil, List(id("core_alpha", "9.0.2"))),
      leaf(id("core_alpha", "9.0.2"))
    )
    assertEquals(
      result,
      Left(
        LockResolveError.CoreOtherMajor(
          core,
          Version.unsafe("9.0.2"),
          id("user", "1.0.0")
        )
      )
    )
    assertEquals(
      result.left.map(_.message),
      Left(
        "user 1.0.0 needs core_alpha 9.0.2, but the toolchain supplies 10.1.0, another major " +
          "version: use a release of user built for this toolchain, or a toolchain with " +
          "core_alpha 9"
      )
    )
  }

  test(
    "the core cannot be wanted, must have been read and depends on nothing"
  ) {
    val asked = withCore(
      wanted(id("core_alpha", "10.0.0")),
      leaf(core),
      leaf(id("core_alpha", "10.0.0"))
    )
    assertEquals(
      asked,
      Left(LockResolveError.WantedCore(id("core_alpha", "10.0.0"), core))
    )
    assertEquals(
      asked.left.map(_.message),
      Left(
        "core_alpha 10.0.0 is wanted, but the toolchain supplies core_alpha 10.1.0: remove it " +
          "from the wanted libraries"
      )
    )

    assertEquals(
      withCore(wanted(id("user", "1.0.0")), leaf(id("user", "1.0.0"))),
      Left(LockResolveError.UnreadRelease(core, None))
    )

    val notBottom = withCore(
      wanted(id("user", "1.0.0")),
      release(core, Nil, List(id("z", "1.0.0"), id("a", "1.0.0"))),
      leaf(id("user", "1.0.0"))
    )
    assertEquals(
      notBottom,
      Left(LockResolveError.CoreHasDependencies(core, id("a", "1.0.0")))
    )
    assertEquals(
      notBottom.left.map(_.message),
      Left(
        "the toolchain's core_alpha 10.1.0 depends on a 1.0.0, and a core library depends on " +
          "nothing"
      )
    )
  }

  // Random release graphs. An edge goes only to a later name, so releases
  // cannot depend on each other however versions are selected.
  private val names = Vector("a", "b", "c", "d", "e")
  private val versionsOf = for {
    major <- List(1, 2)
    minor <- List(0, 1, 2)
  } yield Version(major, minor, 0)

  private val genGraph: Gen[SortedMap[LibraryIdentity, LockRelease[Held]]] = {
    val all = for {
      index <- names.indices.toList
      version <- versionsOf
    } yield (index, version)
    all.foldLeft(
      Gen.const(SortedMap.empty[LibraryIdentity, LockRelease[Held]])
    ) { case (genSoFar, (index, version)) =>
      val later = for {
        name <- names.drop(index + 1).toList
        target <- versionsOf
      } yield (Name(name), target)
      for {
        soFar <- genSoFar
        count <- Gen.choose(0, 2)
        picked <-
          if (later.isEmpty) Gen.const(List.empty[LibraryIdentity])
          else Gen.listOfN(count, Gen.oneOf(later))
        split <- Gen.choose(0, picked.size)
      } yield {
        val identity = (Name(names(index)), version)
        // One edge for each name, as a published library has.
        val oneEach = picked.groupBy(_._1.name).values.map(_.head).toList.sorted
        val (exports, deps) = oneEach.splitAt(split.min(oneEach.size))
        soFar.updated(identity, LockRelease(identity, exports, deps, identity))
      }
    }
  }

  private val genRequest: Gen[
    (SortedMap[LockKey, Version], SortedMap[LibraryIdentity, LockRelease[Held]])
  ] =
    for {
      graph <- genGraph
      count <- Gen.choose(1, 4)
      roots <- Gen.listOfN(count, Gen.oneOf(graph.keys.toList))
    } yield (
      // The newest asked for of each key, as the request reader keeps one.
      roots.foldLeft(SortedMap.empty[LockKey, Version]) { (want, identity) =>
        val lockKey = LockKey.of(identity)
        want.updated(
          lockKey,
          want
            .get(lockKey)
            .fold(identity._2)(Ordering[Version].max(_, identity._2))
        )
      },
      graph
    )

  property(
    "a resolution answers every kept edge with one release that is new enough"
  ) {
    Prop.forAll(genRequest) { case (want, graph) =>
      LockResolver.resolve(want, None, graph) match {
        case Left(LockResolveError.WantedTooOld(asked, needed, neededBy)) =>
          // The witness really records the newer version.
          assert(Ordering[Version].gt(needed, asked._2))
          assert(
            graph(neededBy).edges.exists(
              Ordering[LibraryIdentity].equiv(_, (asked._1, needed))
            )
          )
        case Left(LockResolveError.TwoMajorsVisible(library, visible)) =>
          assert(visible.map(_.name.name).distinct.size == 1)
          assert(
            visible.map(_.major).distinct.size == visible.size,
            library.text
          )
        case Left(other)       => fail(other.message)
        case Right(resolution) =>
          val selected = resolution.libraries
          // What was asked for is what is selected.
          want.foreach { case (lockKey, version) =>
            assertEquals(selected(lockKey).identity._2, version)
          }
          selected.foreach { case (lockKey, release) =>
            assertEquals(LockKey.of(release.identity), lockKey)
            assertEquals(release.held, release.identity)
            // Every edge it recorded is answered, by a release that is not older.
            graph(release.identity).edges.foreach { recorded =>
              val answer = selected(LockKey.of(recorded)).identity._2
              assert(Ordering[Version].gteq(answer, recorded._2))
              if (Ordering[Version].gt(answer, recorded._2))
                assertEquals(
                  selected(LockKey.of(recorded)).standsInFor.get(recorded._2),
                  Some(recorded)
                )
            }
            // A stand-in is newer than, and of the major of, what it replaces.
            release.standsInFor.keys.foreach { older =>
              assert(
                DeclaredReleases
                  .checkStandIn(lockKey.name, release.identity._2, older)
                  .isRight
              )
            }
          }
          // Nothing is kept that the wanted libraries do not reach.
          def reach(
              todo: List[LockKey],
              seen: SortedSet[LockKey]
          ): SortedSet[LockKey] =
            todo match {
              case Nil                        => seen
              case head :: tail if seen(head) => reach(tail, seen)
              case head :: tail               =>
                reach(selected(head).edges.toList ::: tail, seen + head)
            }
          assertEquals(
            selected.keySet,
            reach(want.keys.toList, SortedSet.empty)
          )
      }
    }
  }

  property("releases that nothing wanted reaches do not change a resolution") {
    Prop.forAll(genRequest) { case (want, graph) =>
      val stranger = id("zz_unrelated", "1.0.0")
      assertEquals(
        LockResolver.resolve(
          want,
          None,
          graph.updated(
            stranger,
            LockRelease(stranger, Nil, graph.keys.toList, stranger)
          )
        ),
        LockResolver.resolve(want, None, graph)
      )
    }
  }
}
