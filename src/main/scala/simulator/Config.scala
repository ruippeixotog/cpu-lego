package simulator

import core.*

/** Gate-level simulation delays, in simulated time.
  *
  * @param wireDelay
  *   simulated time for a driven value to propagate through a wire group
  * @param gateDelay
  *   simulated time for a gate to react to an input change
  * @param scTolerance
  *   simulated time to wait before reporting a short-circuit on a multiply-driven wire group
  */
case class Config(wireDelay: SimDuration, gateDelay: SimDuration, scTolerance: SimDuration)

object Config {
  val default = Config(1.ns, 1.ns, 50.ns)
}
