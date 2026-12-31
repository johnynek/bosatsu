package dev.bosatsu.jsui

import cats.syntax.all._
import dev.bosatsu.PackageName
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll

class ProjectTest extends munit.ScalaCheckSuite {
  import Project.{Header, Problem}

  private def named(project: Project, name: PackageName): Boolean =
    project.files.contains(name)

  property(
    "fromFiles keeps every file and fronts the named one if it is there"
  ) {
    forAll(Gens.files, Gen.option(Gens.packageName)) { (files, front) =>
      val project = Project.fromFiles(files, front)
      assertEquals(project.files.toSortedMap, files.toSortedMap)
      assert(!project.others.contains(project.active))
      val expected = front.filter(files.contains).getOrElse(files.head._1)
      assertEquals(project.active, expected)
    }
  }

  property("select fronts a package that is there and changes no file") {
    forAll(Gens.project, Gens.packageName) { (project, name) =>
      project.select(name) match {
        case Some(selected) =>
          assert(named(project, name))
          assertEquals(selected.active, name)
          assertEquals(selected.files.toSortedMap, project.files.toSortedMap)
          assert(!selected.others.contains(name))
        case None => assert(!named(project, name))
      }
    }
  }

  property("add fronts a new package, and removing it gives the files back") {
    forAll(Gens.project, Gens.packageName, Gens.text) { (project, name, text) =>
      project.add(name, text) match {
        case Right(added) =>
          assert(!named(project, name))
          assertEquals(added.active, name)
          assertEquals(added.activeText, text)
          assertEquals(
            added.files.toSortedMap,
            project.files.toSortedMap.updated(name, text)
          )
          assertEquals(
            added.remove(name).map(_.files.toSortedMap),
            Right(project.files.toSortedMap)
          )
        case Left(problem) =>
          assertEquals(problem, Problem.AlreadyExists(name))
          assert(named(project, name))
      }
    }
  }

  property("remove takes out exactly the named package, but never the last") {
    forAll(Gens.project, Gens.packageName) { (project, name) =>
      val before = project.files.toSortedMap
      project.remove(name) match {
        case Right(removed) =>
          assertEquals(removed.files.toSortedMap, before - name)
          assert(!removed.others.contains(removed.active))
          if (name =!= project.active)
            assertEquals(removed.active, project.active)
        case Left(Problem.LastPackage) =>
          assertEquals(before.keys.toList, List(name))
        case Left(problem) =>
          assertEquals(problem, Problem.NoSuchPackage(name))
          assert(!named(project, name))
      }
    }
  }

  property("renameActive files the same text under a name that is free") {
    forAll(Gens.project, Gens.packageName) { (project, to) =>
      project.renameActive(to) match {
        case Right(renamed) =>
          assertEquals(renamed.active, to)
          assertEquals(renamed.activeText, project.activeText)
          assertEquals(renamed.others, project.others)
        case Left(problem) =>
          assertEquals(problem, Problem.AlreadyExists(to))
          assert(project.others.contains(to))
      }
    }
  }

  property("edit changes the text in front and nothing else") {
    forAll(Gens.project, Gens.text) { (project, text) =>
      val edited = project.edit(text)
      assertEquals(edited.activeText, text)
      assertEquals(edited.active, project.active)
      assertEquals(edited.others, project.others)
    }
  }

  property("a mismatch is a package line that names another package") {
    forAll(Gens.packageName, Gens.packageName) { (filed, declared) =>
      val project = Project.single(filed, Project.packageLine(declared))
      assertEquals(
        project.mismatch,
        if (filed === declared) None else Some(declared)
      )
    }
  }

  test("the declared name is the one on a package line that parses") {
    val fooBar = PackageName.parts("Foo", "Bar")
    assertEquals(
      Project.declaredName("package Foo/Bar\n\nx = 1\n"),
      Some(fooBar)
    )
    // What follows the line does not have to parse.
    assertEquals(
      Project.declaredName("package Foo/Bar\n\n)) ((\n"),
      Some(fooBar)
    )
    assertEquals(
      Project.declaredName("package Foo/Bar\n\nfrom nowhere import\n"),
      Some(fooBar)
    )
    // Comments and blank lines can come first, and the line can be the last.
    assertEquals(
      Project.declaredName("# a note\n\npackage Foo/Bar"),
      Some(fooBar)
    )
    assertEquals(Project.declaredName("x = 1\n"), None)
    assertEquals(Project.declaredName("package foo\n"), None)
    assertEquals(Project.declaredName(""), None)
    assertEquals(Project.single(fooBar, "x = 1\n").mismatch, None)
  }

  test("a text opens with a package line, with none, or with a bad one") {
    val fooBar = PackageName.parts("Foo", "Bar")
    List(
      "package Foo/Bar\n",
      "package Foo/Bar",
      "package Foo/Bar # the name\n\nx = 1\n",
      "\n# a note\n\npackage Foo/Bar\n"
    ).foreach(text =>
      assertEquals(Project.header(text), Header.Named(fooBar), text)
    )

    List(
      "",
      "\n\n",
      "x = 1\n",
      "# a note\n\nx = 1\n",
      "enum Delivery: Pickup, Shipping\n",
      // A name that begins with the word is not the word.
      "packages = 1\n",
      "package"
    ).foreach(text => assertEquals(Project.header(text), Header.Missing, text))

    List(
      "package lower\n",
      "package \n",
      "package Foo/Bar and more\n",
      "# a note\npackage 7\n"
    ).foreach(text =>
      assertEquals(Project.header(text), Header.Malformed, text)
    )
  }

  property("a package's line names it, whatever follows") {
    forAll(Gens.packageName, Gen.asciiPrintableStr) { (name, rest) =>
      assertEquals(
        Project.header(Project.packageLine(name) + rest),
        Header.Named(name)
      )
    }
  }

  test("a snippet with no package line is filed under WebDemo as it is") {
    List("main = 1\n", "package lower\n", "").foreach { text =>
      val project = Project.fromSnippet(text)
      assertEquals(project.active, Project.snippetName, text)
      assertEquals(project.activeText, text)
      assertEquals(project.mismatch, None, text)
      assert(project.others.isEmpty, text)
    }
  }

  test("a snippet with a package line is filed under the name it gives") {
    val text = "package My/Pack\n\nmain = 1\n"
    val project = Project.fromSnippet(text)
    assertEquals(project.active, PackageName.parts("My", "Pack"))
    assertEquals(project.activeText, text)
  }

  test("a first visit's project is one empty package") {
    assertEquals(Project.blank.names.toList, List(Project.snippetName))
    assertEquals(Project.blank.activeText, "")
    assertEquals(Project.blank.mismatch, None)
  }
}
