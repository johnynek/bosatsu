package dev.bosatsu.smt

import org.scalacheck.Gen

/** Properties that check generated cases with z3, a batch of cases for each
  * ScalaCheck sample. A run of z3 costs about the same for one small query as
  * for a batch of them (see `Z3Api.runAll`).
  */
trait Z3BatchSuite extends munit.ScalaCheckSuite {

  /** At least how many cases each property checks in all. */
  protected def minCases: Int

  private val batchSize = 25

  override def scalaCheckTestParameters =
    super.scalaCheckTestParameters
      .withMinSuccessfulTests((minCases + batchSize - 1) / batchSize)

  protected def batchOf[A](gen: Gen[A]): Gen[List[A]] =
    Gen.listOfN(batchSize, gen)
}
