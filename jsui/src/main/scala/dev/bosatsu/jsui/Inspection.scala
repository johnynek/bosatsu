package dev.bosatsu.jsui

/** What the compiler makes of a project on the way to running it, which the
  * page can show in place of a result.
  */
enum Inspection derives CanEqual {

  /** The package in front after type checking: each expression with its type.
    */
  case Typed(passes: Inspection.Level)

  /** The package in front as Matchless, the code the back ends compile, in
    * which a pattern match is tests and branches.
    */
  case Matchless(passes: Inspection.Level)

  /** The C program that runs every package's tests. C is generated for a whole
    * program, and the tests are the only program the page can name, so a
    * project with no test has no C to show.
    */
  case C

  /** The Python module of the package in front. */
  case Python

  /** The level asked for, of a stage that has levels. */
  def level: Option[Inspection.Level] =
    this match {
      case Typed(passes)     => Some(passes)
      case Matchless(passes) => Some(passes)
      case C | Python        => None
    }

  /** The same stage at `level`. A stage with no levels is itself. */
  def at(level: Inspection.Level): Inspection =
    this match {
      case Typed(_)     => Typed(level)
      case Matchless(_) => Matchless(level)
      case C | Python   => this
    }

  /** Whether `that` is this stage, at any level. */
  def sameStage(that: Inspection): Boolean =
    at(Inspection.Level.Optimized) == that.at(Inspection.Level.Optimized)

  /** The stages to choose from while this is shown. One that has levels is
    * offered at this one's level, or optimized when this stage has none.
    */
  def stageChoices: List[Inspection.Choice] =
    Inspection
      .stages(level.getOrElse(Inspection.Level.Optimized))
      .map(stage => Inspection.Choice(stage, stage.sameStage(this)))

  /** The levels of this stage to choose from, each with the level it is: none
    * for a stage that has no levels.
    */
  def levelChoices: List[(Inspection.Level, Inspection.Choice)] =
    level match {
      case Some(now) =>
        Inspection.Level.values.toList.map { of =>
          (of, Inspection.Choice(at(of), of == now))
        }
      case None => Nil
    }
}

object Inspection {

  /** Whether the compiler's optimizing passes have run on what is shown. */
  enum Level derives CanEqual {
    case Optimized
    case Unoptimized
  }

  /** Something to choose while an inspection is shown: what choosing it asks
    * for, and whether that is what is shown already.
    */
  final case class Choice(inspection: Inspection, shown: Boolean)
      derives CanEqual

  /** Every stage: the typed tree, Matchless, which is made from it, then the
    * two back ends. The stages that have levels are at `level`.
    */
  def stages(level: Level): List[Inspection] =
    Typed(level) :: Matchless(level) :: C :: Python :: Nil

  /** What the page inspects until it is asked for something else. */
  val first: Inspection = Typed(Level.Optimized)
}
