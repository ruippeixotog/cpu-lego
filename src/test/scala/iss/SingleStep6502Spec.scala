package iss

import org.specs2.mutable.Specification
import org.specs2.specification.core.Fragment

class SingleStep6502Spec extends Specification {

  /** CI sets `CPU_LEGO_ASSETS_REQUIRED=1`: there an unavailable asset fails instead of skipping, so a broken download
    * cannot silently turn the suites into skips.
    */
  private val assetsRequired: Boolean = sys.env.get("CPU_LEGO_ASSETS_REQUIRED").contains("1")

  "SingleStepTests 6502 suites" should {

    "cover exactly the documented opcode set" in {
      val covered = (0 until 256).filter(Microcode.program(_).nonEmpty).toSet
      val documented = SingleStepRunner.documentedOpcodes.toSet
      def hex(ops: Set[Int]): String = ops.toVector.sorted.map(op => f"$op%02x").mkString(", ")
      val missing = documented -- covered
      val extra = covered -- documented
      if (missing.isEmpty && extra.isEmpty) success
      else failure(s"missing micro-programs: ${hex(missing)}; undocumented extras: ${hex(extra)}")
    }

    Fragment.foreach(SingleStepRunner.documentedOpcodes) { op =>
      val hex = f"$op%02x"
      s"pass for opcode $hex" in {
        SingleStepRunner.load(op) match {
          case Left(cause) =>
            val message =
              s"SingleStepTests asset ${SingleStepRunner.assetName(op)} unavailable: $cause " +
                "(see README 'External test assets')"
            if (assetsRequired) failure(message) else skipped(message)
          case Right(tests) =>
            val failures = tests.flatMap(SingleStepRunner.run).take(5)
            if (failures.isEmpty) success
            else failure(s"${tests.length} sampled tests, first failures:\n" + failures.mkString("\n"))
        }
      }
    }
  }
}
