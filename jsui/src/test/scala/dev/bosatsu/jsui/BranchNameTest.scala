package dev.bosatsu.jsui

import org.scalacheck.Prop.forAll

class BranchNameTest extends munit.ScalaCheckSuite {
  import BranchName.Invalid

  property("a string of allowed characters is a branch name as it stands") {
    forAll(Gens.branchNameString) { str =>
      assertEquals(BranchName.parse(str).map(_.asString), Right(str))
    }
  }

  property("a name is trimmed, not empty, short, and says why when it is not") {
    forAll { (str: String) =>
      val trimmed = str.trim
      BranchName.parse(str) match {
        case Right(name) =>
          assertEquals(name.asString, trimmed)
          assert(trimmed.nonEmpty)
          assert(trimmed.length <= BranchName.maxLength)
        case Left(Invalid.Empty) =>
          assertEquals(trimmed, "")
        case Left(Invalid.TooLong(length)) =>
          assertEquals(length, trimmed.length)
          assert(length > BranchName.maxLength)
        case Left(Invalid.BadCharacter(char)) =>
          assert(trimmed.contains(char))
      }
    }
  }

  test("the reasons a string is not a name") {
    assertEquals(BranchName.parse("  main ").map(_.asString), Right("main"))
    assertEquals(BranchName.parse("   "), Left(Invalid.Empty))
    assertEquals(BranchName.parse("try idea"), Left(Invalid.BadCharacter(' ')))
    assertEquals(
      BranchName.parse("x" * (BranchName.maxLength + 1)),
      Left(Invalid.TooLong(BranchName.maxLength + 1))
    )
    assertEquals(
      BranchName.parse("x" * BranchName.maxLength).map(_.asString),
      Right("x" * BranchName.maxLength)
    )
  }
}
