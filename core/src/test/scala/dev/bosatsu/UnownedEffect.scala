package dev.bosatsu

import cats.data.NonEmptyList

/** Evaluates a program made only of effects outside any run.
  *
  * A run owns the handles its program opens and closes the ones still open
  * when it ends, so a test that keeps a handle across several steps cannot
  * give each step its own run. Outside a run nothing owns what an effect
  * returns: the test closes it, or probes it after the run that owned it.
  */
object UnownedEffect {
  def apply(prog: Value): Either[Value, Value] = {
    val sum = prog.asSum
    sum.variant match {
      case ProgFibers.TagPure   => Right(sum.value.get(0))
      case ProgFibers.TagRaise  => Left(sum.value.get(0))
      case ProgFibers.TagEffect =>
        apply(sum.value.get(1).asFn(NonEmptyList(sum.value.get(0), Nil)))
      case other =>
        sys.error(s"expected an effect, a value or an error, found tag: $other")
    }
  }
}
