package dev.bosatsu.library

import _root_.bosatsu.{TypedAst => proto}
import dev.bosatsu.library.LibConfig.LibHistoryMethods
import org.scalacheck.{Gen, Prop}
import scala.annotation.tailrec

class LibHistoryTest extends munit.ScalaCheckSuite {

  private def link(v: Version): proto.LibDescriptor =
    proto.LibDescriptor(
      version = Some(v.toProto),
      hashes = List(s"blake3:${v.render}")
    )

  // The history each release in a chain gets when it is assembled from the
  // one before it.
  private def histories(
      releases: List[Version]
  ): List[(Version, proto.LibHistory)] =
    releases.tail.scanLeft((releases.head, proto.LibHistory())) {
      case ((prev, hist), next) => (next, hist.nextHistory(link(prev), next))
    }

  private def chain(releases: String*): List[(Version, proto.LibHistory)] =
    histories(releases.toList.map(Version.unsafe(_)))

  private def history(
      patch: Option[String] = None,
      minor: Option[String] = None,
      major: Option[String] = None,
      prerelease: Option[String] = None,
      others: List[String] = Nil
  ): proto.LibHistory = {
    def at(v: String) = link(Version.unsafe(v))
    proto.LibHistory(
      previousPatch = patch.map(at),
      previousMinor = minor.map(at),
      previousMajor = major.map(at),
      previousPrerelease = prerelease.map(at),
      others = others.map(at)
    )
  }

  test("each slot points at the release its line was started from") {
    val expected = List(
      "1.0.0" -> history(),
      "1.0.1" -> history(patch = Some("1.0.0")),
      "1.1.0" -> history(minor = Some("1.0.1")),
      "2.0.0" -> history(major = Some("1.1.0")),
      "2.0.1" -> history(patch = Some("2.0.0"), major = Some("1.1.0")),
      "2.0.2" -> history(patch = Some("2.0.1"), major = Some("1.1.0")),
      "2.1.0" -> history(minor = Some("2.0.2"), major = Some("1.1.0")),
      "2.1.1" -> history(
        patch = Some("2.1.0"),
        minor = Some("2.0.2"),
        major = Some("1.1.0")
      ),
      "2.1.2" -> history(
        patch = Some("2.1.1"),
        minor = Some("2.0.2"),
        major = Some("1.1.0")
      ),
      "2.2.0" -> history(minor = Some("2.1.2"), major = Some("1.1.0"))
    )

    assertEquals(
      chain(expected.map(_._1)*),
      expected.map { case (v, h) => (Version.unsafe(v), h) }
    )
  }

  test("a prerelease also links the prerelease before the previous one") {
    val expected = List(
      "1.0.0" -> history(),
      "1.1.0-rc.1" -> history(minor = Some("1.0.0")),
      "1.1.0-rc.2" -> history(
        prerelease = Some("1.1.0-rc.1"),
        minor = Some("1.0.0")
      ),
      "1.1.0-rc.3" -> history(
        prerelease = Some("1.1.0-rc.2"),
        minor = Some("1.0.0"),
        others = List("1.1.0-rc.1")
      ),
      "1.1.0" -> history(
        prerelease = Some("1.1.0-rc.3"),
        minor = Some("1.0.0"),
        others = List("1.1.0-rc.2")
      ),
      "1.1.1" -> history(patch = Some("1.1.0"), minor = Some("1.0.0"))
    )

    assertEquals(
      chain(expected.map(_._1)*),
      expected.map { case (v, h) => (Version.unsafe(v), h) }
    )
  }

  test("links an older writer repeated in others are not carried forward") {
    val repeated = history(
      patch = Some("2.1.1"),
      minor = Some("2.0.2"),
      major = Some("1.1.0"),
      others = List("1.1.0", "1.1.0", "1.1.0", "2.0.2", "2.0.2")
    )
    val prev = link(Version.unsafe("2.1.2"))

    assertEquals(
      repeated.nextHistory(prev, Version.unsafe("2.1.3")),
      history(
        patch = Some("2.1.2"),
        minor = Some("2.0.2"),
        major = Some("1.1.0")
      )
    )
    assertEquals(
      repeated.nextHistory(prev, Version.unsafe("2.2.0")),
      history(minor = Some("2.1.2"), major = Some("1.1.0"))
    )
    assertEquals(
      repeated.nextHistory(prev, Version.unsafe("3.0.0")),
      history(major = Some("2.1.2"))
    )
  }

  private val rc = Some(Version.PreRelease("rc.0"))

  private def genNext(v: Version): Gen[Version] = {
    val bumps = List(v.nextPatch, v.nextMinor, v.nextMajor)
    val enterPrerelease = bumps.map(_.copy(preRelease = rc))
    // from a prerelease we can also move to the next one, or release it
    val withinPrerelease = v.nextPreRelease.toList ::: (
      if (v.preRelease.isEmpty) Nil else v.clearPreRelease :: Nil
    )
    Gen.oneOf(bumps ::: enterPrerelease ::: withinPrerelease)
  }

  private val genReleases: Gen[List[Version]] = {
    def loop(acc: List[Version], remaining: Int): Gen[List[Version]] =
      if (remaining <= 0) Gen.const(acc.reverse)
      else genNext(acc.head).flatMap(n => loop(n :: acc, remaining - 1))

    Gen.choose(0, 40).flatMap(loop(Version(0, 0, 0) :: Nil, _))
  }

  property("every earlier release is reachable and no link is recorded twice") {
    Prop.forAll(genReleases) { releases =>
      val all = histories(releases)
      val byVersion = all.toMap

      @tailrec
      def reachable(todo: List[Version], seen: Set[Version]): Set[Version] =
        todo match {
          case Nil                  => seen
          case h :: tail if seen(h) => reachable(tail, seen)
          case h :: tail            =>
            reachable(byVersion(h).allVersions ::: tail, seen + h)
        }

      all.foreach { case (v, hist) =>
        val linked = hist.allDescriptors
        // every link names an earlier release of this chain, with its hash
        linked.foreach { desc =>
          val to = Version.fromProto(desc.version.get)
          assert(Ordering[Version].lt(to, v), s"$v links forward to $to")
          assertEquals(desc, link(to))
          assert(byVersion.contains(to), s"$v links unknown $to")
        }
        assertEquals(linked.distinct, linked, s"$v repeats a link")
      }

      val (tip, _) = all.last
      assertEquals(reachable(tip :: Nil, Set.empty), releases.toSet)
    }
  }
}
