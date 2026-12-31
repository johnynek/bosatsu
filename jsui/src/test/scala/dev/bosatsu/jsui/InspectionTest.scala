package dev.bosatsu.jsui

import org.scalacheck.Prop.forAll
import Inspection.{Choice, Level}

class InspectionTest extends munit.ScalaCheckSuite {

  property(
    "at a level, an inspection is the same stage, at that level if it has levels"
  ) {
    forAll(Gens.inspection, Gens.level) { (inspection, level) =>
      val moved = inspection.at(level)
      assert(moved.sameStage(inspection))
      inspection.level match {
        case Some(_) => assertEquals(moved.level, Some(level))
        case None    => assertEquals(moved, inspection)
      }
    }
  }

  property(
    "the stages to choose from are every stage, and the one shown is this one"
  ) {
    forAll(Gens.inspection) { inspection =>
      val choices = inspection.stageChoices
      // A stage with levels is offered at the level being shown, so that
      // choosing it keeps the level.
      val kept = inspection.level.getOrElse(Level.Optimized)
      assertEquals(choices.map(_.inspection), Inspection.stages(kept))
      assertEquals(choices.filter(_.shown), List(Choice(inspection, true)))
    }
  }

  property("the levels to choose from are those of this stage, if it has any") {
    forAll(Gens.inspection) { inspection =>
      val choices = inspection.levelChoices
      inspection.level match {
        case None =>
          assertEquals(choices, Nil)
        case Some(_) =>
          assertEquals(choices.map(_._1), Level.values.toList)
          choices.foreach { case (level, choice) =>
            assertEquals(choice.inspection, inspection.at(level))
            assertEquals(choice.shown, choice.inspection == inspection)
          }
          assertEquals(
            choices.map(_._2).filter(_.shown),
            List(Choice(inspection, true))
          )
      }
    }
  }

  test("the stages are the typed tree, Matchless, then the two back ends") {
    assertEquals(
      Inspection.stages(Level.Unoptimized),
      List(
        Inspection.Typed(Level.Unoptimized),
        Inspection.Matchless(Level.Unoptimized),
        Inspection.C,
        Inspection.Python
      )
    )
  }

  test("the page starts with the typed tree, optimized") {
    assertEquals(Inspection.first, Inspection.Typed(Level.Optimized))
  }

  test("two stages are not the same stage, at any levels") {
    Level.values.toList.foreach { level =>
      val stages = Inspection.stages(level)
      stages.foreach { stage =>
        assertEquals(stages.filter(_.sameStage(stage)), List(stage))
      }
    }
    // From a stage with no levels, the others are offered as optimized.
    assertEquals(
      Inspection.C.stageChoices.map(_.inspection),
      Inspection.stages(Level.Optimized)
    )
  }
}
