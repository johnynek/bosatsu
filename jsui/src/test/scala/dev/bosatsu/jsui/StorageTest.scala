package dev.bosatsu.jsui

import cats.data.NonEmptyList
import dev.bosatsu.PackageName
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll
import Storage.{Loaded, Write}

class StorageTest extends munit.ScalaCheckSuite {
  import Gens.{Disk, branch, entriesOf, flakyStore, noEntries, pureStore}

  private def load(entries: Map[String, String]): Loaded =
    Storage.load(pureStore).runA(entries).value

  private val idea = branch("idea")
  private val one = Project.single(PackageName.parts("One"), "package One\n")
  private val two = Project.single(PackageName.parts("Two"), "package Two\n")

  // main holds `one` and idea holds `two`; idea is current.
  private val twoBranches: Workspace =
    Workspace.single(BranchName.main, one).fork(idea) match {
      case Right(forked) => forked.mapProject(_ => two)
      case Left(problem) => fail(problem.message)
    }

  private val mainKey = Storage.branchKey(BranchName.main)
  private val ideaKey = Storage.branchKey(idea)

  // Things a store can hold that are not the playground's to read.
  private val strayEntry: Gen[(String, String)] =
    Gen.zip(
      Gen.oneOf(
        Gen.asciiPrintableStr,
        Gen.asciiPrintableStr.map("bosatsu.playground.v2.branch." + _),
        Gen.const(Storage.currentKey),
        Gen.const(Storage.snippetKey)
      ),
      Gen.oneOf(Gen.asciiPrintableStr, Gen.const("{"), Gen.const("{}"))
    )

  property("a saved workspace loads back as it was") {
    forAll(Gens.workspace) { workspace =>
      assertEquals(load(entriesOf(workspace)), Loaded(workspace, saved = true))
    }
  }

  property("a workspace is one entry for each branch and one for the current") {
    forAll(Gens.workspace) { workspace =>
      val expected =
        workspace.names.toList.map(Storage.branchKey).toSet + Storage.currentKey
      assertEquals(entriesOf(workspace).keySet, expected)
      // Other sites share the store: every key says it is the playground's.
      assert(expected.forall(Storage.owns))
      assert(expected.forall(_.startsWith("bosatsu.playground.")))
    }
  }

  property("loading writes nothing, whatever the store holds") {
    forAll(Gen.mapOf(strayEntry), Gen.option(Gens.workspace)) {
      (stray, saved) =>
        val entries = stray ++ saved.map(entriesOf).getOrElse(noEntries)
        assertEquals(Storage.load(pureStore).runS(entries).value, entries)
    }
  }

  property("a branch's key names it, and no other key does") {
    forAll(Gens.branchName) { name =>
      assertEquals(Storage.branchOf(Storage.branchKey(name)), Some(name))
    }
  }

  test("keys that are not a branch's") {
    List(
      "bosatsu.playground.v2.branch.",
      // A name is trimmed when it is typed, but a key is taken as it is.
      "bosatsu.playground.v2.branch. main",
      "bosatsu.playground.v2.branch.not a name",
      "bosatsu.playground.v2.current",
      "bosatsu.playground.v1.branch.main",
      "branch.main",
      "state"
    ).foreach(key => assertEquals(Storage.branchOf(key), None, key))
    assert(!Storage.owns("state"))
    assert(!Storage.owns("another.site"))
  }

  test("the entries are JSON that later versions have to keep reading") {
    assertEquals(
      entriesOf(twoBranches),
      Map(
        "bosatsu.playground.v2.current" -> """{"branch":"idea"}""",
        "bosatsu.playground.v2.branch.main" ->
          """{"active":"One","files":{"One":"package One\n"}}""",
        "bosatsu.playground.v2.branch.idea" ->
          """{"active":"Two","files":{"Two":"package Two\n"}}"""
      )
    )
  }

  test("everything to write is every branch, then which is current") {
    assertEquals(
      Storage.writesFor(twoBranches),
      NonEmptyList.of(
        Write.Branch(idea, two),
        Write.Branch(BranchName.main, one),
        Write.Current(idea)
      )
    )
  }

  test("a write that fails stops the ones after it and keeps the ones before") {
    val renamed = NonEmptyList.of(
      Write.Branch(idea, one),
      Write.Current(idea),
      Write.RemoveBranch(BranchName.main)
    )
    val before = entriesOf(Workspace.single(BranchName.main, one))
    def commit(script: List[Boolean]): (Disk, Either[String, Unit]) =
      Storage.commit(flakyStore, renamed).value.run(Disk(before, script)).value

    // The first write fails: nothing changed, and the two after it were not
    // tried, so their turns to fail are still to come.
    assertEquals(
      commit(List(true, true, true)),
      (Disk(before, List(true, true)), Left(Gens.diskFull))
    )
    // The second fails: the branch is there under both names.
    val (both, failed) = commit(List(false, true))
    assertEquals(failed, Left(Gens.diskFull))
    assertEquals(both.entries.keySet, Set(mainKey, ideaKey, Storage.currentKey))
    assertEquals(
      both.entries.get(Storage.currentKey),
      before.get(Storage.currentKey)
    )
    // The last fails: the old name is left over.
    assertEquals(
      commit(List(false, false, true))._1.entries.keySet,
      Set(mainKey, ideaKey, Storage.currentKey)
    )
    // None fails.
    assertEquals(
      commit(Nil),
      (Disk(entriesOf(Workspace.single(idea, one)), Nil), Right(()))
    )
  }

  test("with nothing saved, a first visit opens the starter, not yet saved") {
    assertEquals(load(noEntries), Loaded(Workspace.starter, saved = false))
  }

  private val snippet = "package Old\n\nmain = 1\n"
  private val snippetJson = "\"package Old\\n\\nmain = 1\\n\""
  private val fromSnippet = Loaded(
    Workspace.single(
      BranchName.main,
      Project.single(PackageName.parts("Old"), snippet)
    ),
    saved = false
  )

  // What the page kept before it had branches: its whole state, in one of
  // these shapes.
  private val oldEntries: List[String] =
    List(
      s"""{"type":"WithText","editorText":$snippetJson}""",
      s"""{"type":"Compiled","editorText":$snippetJson,"output":"<pre>1</pre>","compilationTime":1200000}""",
      s"""{"type":"Compiling","previousState":{"type":"WithText","editorText":$snippetJson}}""",
      s"""{"type":"Compiling","previousState":{"type":"Compiled","editorText":$snippetJson,"output":"","compilationTime":5}}"""
    )

  test("the snippet the page used to keep becomes the main branch") {
    oldEntries.foreach { entry =>
      assertEquals(Storage.snippetText(entry), Some(snippet), entry)
      assertEquals(load(Map(Storage.snippetKey -> entry)), fromSnippet, entry)
    }
  }

  test("an old snippet with no package line opens as it was") {
    val entry = """{"type":"WithText","editorText":"main = 1\n"}"""
    assertEquals(
      load(Map(Storage.snippetKey -> entry)),
      Loaded(
        Workspace.single(
          BranchName.main,
          Project.single(Project.snippetName, "main = 1\n")
        ),
        saved = false
      )
    )
  }

  test("an old entry with no text in it opens the starter") {
    List(
      """{"type":"Init"}""",
      """{"type":"WithText"}""",
      """{"other":"site"}""",
      "not json",
      ""
    ).foreach { entry =>
      assertEquals(Storage.snippetText(entry), None, entry)
      assertEquals(
        load(Map(Storage.snippetKey -> entry)),
        Loaded(Workspace.starter, saved = false),
        entry
      )
    }
  }

  test("saved branches are opened, not an old snippet beside them") {
    val entries =
      entriesOf(twoBranches).updated(Storage.snippetKey, oldEntries.head)
    assertEquals(load(entries), Loaded(twoBranches, saved = true))
  }

  test("a branch that cannot be read is left out and the rest open") {
    val saved = entriesOf(twoBranches)
    val mainOnly = Loaded(Workspace.single(BranchName.main, one), saved = true)
    // The unreadable branch was the current one: the first of the rest is.
    assertEquals(load(saved.updated(ideaKey, "{")), mainOnly)
    assertEquals(load(saved - ideaKey), mainOnly)
    assertEquals(
      load(saved - mainKey),
      Loaded(Workspace.single(idea, two), saved = true)
    )
  }

  test("when no branch can be read, the old snippet or the starter opens") {
    val unreadable = Map(
      Storage.currentKey -> """{"branch":"idea"}""",
      ideaKey -> "{",
      mainKey -> """{"active":"One","files":{}}"""
    )
    assertEquals(load(unreadable), Loaded(Workspace.starter, saved = false))
    assertEquals(
      load(unreadable.updated(Storage.snippetKey, oldEntries.head)),
      fromSnippet
    )
  }

  test("which branch is current is a hint: without a good one the first is") {
    val saved = entriesOf(twoBranches)
    val first =
      Loaded(Workspace.fromBranches(twoBranches.branches, None), saved = true)
    assertEquals(first.workspace.current, idea)
    List(
      "{",
      "{}",
      """{"branch":7}""",
      """{"branch":"not a name"}""",
      """{"branch":"gone"}"""
    ).foreach { current =>
      assertEquals(
        load(saved.updated(Storage.currentKey, current)),
        first,
        current
      )
    }
    assertEquals(load(saved - Storage.currentKey), first)
    assertEquals(
      load(
        saved.updated(Storage.currentKey, """{"branch":"main"}""")
      ).workspace.current,
      BranchName.main
    )
  }

  test("another page's branch is found by its entry alone") {
    // This page saved main; another page then saved idea and nothing else.
    val entries = entriesOf(Workspace.single(BranchName.main, one))
      .updated(ideaKey, entriesOf(twoBranches)(ideaKey))
    assertEquals(
      load(entries).workspace.branches.toSortedMap,
      twoBranches.branches.toSortedMap
    )
  }

  test("which package is in front is a hint: a bad one still opens") {
    val files = """"files":{"One":"package One\n","Two":"package Two\n"}"""
    val expected =
      one.add(PackageName.parts("Two"), "package Two\n").map(_.files)
    List(
      s"""{"active":"not a name",$files}""",
      s"""{"active":"Three",$files}""",
      s"""{"active":null,$files}""",
      s"""{"active":7,$files}""",
      s"""{$files}"""
    ).foreach { entry =>
      val opened = load(Map(mainKey -> entry)).workspace
      assertEquals(opened.names, NonEmptyList.one(BranchName.main), entry)
      assertEquals(Right(opened.project.files), expected, entry)
      assertEquals(opened.project.active, PackageName.parts("One"), entry)
    }
  }

  test("a branch with no packages, or one under a bad name, cannot be read") {
    List(
      """{"active":"One","files":{}}""",
      """{"active":"One","files":{"not a name":"x"}}""",
      """{"active":"One"}"""
    ).foreach { entry =>
      assertEquals(
        load(Map(mainKey -> entry)),
        Loaded(Workspace.starter, saved = false),
        entry
      )
    }
  }
}
