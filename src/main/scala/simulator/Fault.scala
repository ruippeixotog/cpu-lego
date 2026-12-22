package simulator

/** What to do when a fault is reported. */
enum FaultPolicy {

  /** Stop the simulation loop on the first fault: [[LiveSim.isRunning]] becomes false and [[LiveSim.failure]] completes
    * with it.
    */
  case Halt

  /** Keep simulating: faults are only delivered to [[LiveSim.faults]] subscribers and never stop the loop. */
  case Continue
}

/** A structured fault: a condition in a simulated design or its execution, reported as data instead of through ad-hoc
  * failure paths (printed warnings, thrown exceptions), so a fault never kills a simulation silently. Examples of use:
  * a compiled engine reporting a net it could not settle, or a consumer halting on the first fault.
  */
sealed trait Fault

object Fault {

  /** Two or more drivers drive the same net with conflicting values.
    *
    * @param nets
    *   hierarchical names of the contended net's ports
    * @param values
    *   the conflicting driven values, sorted
    */
  final case class Contention(nets: List[String], values: List[Boolean]) extends Fault

  /** A net did not settle within a convergence bound — for example, a compiled engine failing to settle a net. */
  final case class NonConvergence(nets: List[String]) extends Fault

  /** A device callback threw, or a queued attach was rejected because the device touched a non-pin port during
    * `onAttach`. A device whose callback threw stays attached; a rejected attach never attached.
    *
    * @param device
    *   the device that failed, by its `toString`
    * @param throwable
    *   what the callback threw, or the pin violation that rejected the attach
    */
  final case class DeviceFailure(device: String, throwable: Throwable) extends Fault
}
