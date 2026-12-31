package dev.bosatsu.library

import _root_.bosatsu.{TypedAst => proto}
import dev.bosatsu.library.LibConfig.LibHistoryMethods
import org.scalacheck.{Gen, Prop}
import scala.annotation.tailrec
import scala.collection.immutable.{SortedMap, SortedSet}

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

  // The tables below write a history as the slots it fills.
  private val noLinks: proto.LibHistory = proto.LibHistory()

  private def at(v: String): proto.LibDescriptor = link(Version.unsafe(v))

  extension (h: proto.LibHistory) {
    private def patch(v: String): proto.LibHistory =
      h.withPreviousPatch(at(v))
    private def minor(v: String): proto.LibHistory =
      h.withPreviousMinor(at(v))
    private def major(v: String): proto.LibHistory =
      h.withPreviousMajor(at(v))
    private def prerelease(v: String): proto.LibHistory =
      h.withPreviousPrerelease(at(v))
    private def other(v: String): proto.LibHistory =
      h.addOthers(at(v))
  }

  test("each slot points at the release its line was started from") {
    val expected = List(
      "1.0.0" -> noLinks,
      "1.0.1" -> noLinks.patch("1.0.0"),
      "1.1.0" -> noLinks.minor("1.0.1"),
      "2.0.0" -> noLinks.major("1.1.0"),
      "2.0.1" -> noLinks.patch("2.0.0").major("1.1.0"),
      "2.0.2" -> noLinks.patch("2.0.1").major("1.1.0"),
      "2.1.0" -> noLinks.minor("2.0.2").major("1.1.0"),
      "2.1.1" -> noLinks.patch("2.1.0").minor("2.0.2").major("1.1.0"),
      "2.1.2" -> noLinks.patch("2.1.1").minor("2.0.2").major("1.1.0"),
      "2.2.0" -> noLinks.minor("2.1.2").major("1.1.0")
    )

    assertEquals(
      chain(expected.map(_._1)*),
      expected.map { case (v, h) => (Version.unsafe(v), h) }
    )
  }

  test("a prerelease also links the prerelease before the previous one") {
    val expected = List(
      "1.0.0" -> noLinks,
      "1.1.0-rc.1" -> noLinks.minor("1.0.0"),
      "1.1.0-rc.2" -> noLinks.prerelease("1.1.0-rc.1").minor("1.0.0"),
      "1.1.0-rc.3" -> noLinks
        .prerelease("1.1.0-rc.2")
        .minor("1.0.0")
        .other("1.1.0-rc.1"),
      "1.1.0" -> noLinks
        .prerelease("1.1.0-rc.3")
        .minor("1.0.0")
        .other("1.1.0-rc.2"),
      "1.1.1" -> noLinks.patch("1.1.0").minor("1.0.0")
    )

    assertEquals(
      chain(expected.map(_._1)*),
      expected.map { case (v, h) => (Version.unsafe(v), h) }
    )
  }

  test("links an older writer repeated in others are not carried forward") {
    val repeated = List("1.1.0", "1.1.0", "1.1.0", "2.0.2", "2.0.2")
      .foldLeft(noLinks.patch("2.1.1").minor("2.0.2").major("1.1.0"))(
        _.other(_)
      )
    val prev = link(Version.unsafe("2.1.2"))

    assertEquals(
      repeated.nextHistory(prev, Version.unsafe("2.1.3")),
      noLinks.patch("2.1.2").minor("2.0.2").major("1.1.0")
    )
    assertEquals(
      repeated.nextHistory(prev, Version.unsafe("2.2.0")),
      noLinks.minor("2.1.2").major("1.1.0")
    )
    assertEquals(
      repeated.nextHistory(prev, Version.unsafe("3.0.0")),
      noLinks.major("2.1.2")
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
      val byVersion = SortedMap.from(all)

      @tailrec
      def reachable(
          todo: List[Version],
          seen: SortedSet[Version]
      ): SortedSet[Version] =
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
          assert(
            Ordering[Version].lt(to, v),
            s"${v.render} links forward to ${to.render}"
          )
          assertEquals(desc, link(to))
          assert(
            byVersion.contains(to),
            s"${v.render} links unknown ${to.render}"
          )
        }
        // a release is linked at most once
        val targets = linked.flatMap(_.version).map(Version.fromProto(_))
        assertEquals(
          SortedSet.from(targets).toList,
          targets.sorted,
          s"${v.render} repeats a link"
        )
      }

      val (tip, _) = all.last
      assertEquals(
        reachable(tip :: Nil, SortedSet.empty[Version]),
        SortedSet.from(releases)
      )
    }
  }
}
