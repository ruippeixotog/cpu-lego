package simulator

import scala.concurrent.duration.*

import core.*

/** The reference live simulator: a thread-safe [[Sim]] running full gate-level simulation, paced against the wall
  * clock.
  *
  * A thin subclass of [[LiveSim]] over the gate-level [[Engine]]: all of the live, concurrent machinery — the inbox,
  * the paced loop, the published state, the notifier — lives in `LiveSim`; `RefSim` only chooses the gate-level engine.
  *
  * @param circuit
  *   the gate graph to simulate
  * @param conf
  *   gate and wire delays
  * @param pacing
  *   simulated time covered per wall-clock time while running; [[Pacing.RealTime]] is real time. The default covers 1
  *   us of simulated time per wall-clock second
  * @param onFault
  *   what to do when the engine reports a fault: [[FaultPolicy.Halt]] (the default) stops the simulation loop on the
  *   first fault, [[FaultPolicy.Continue]] keeps simulating and only notifies [[LiveSim.faults]] subscribers
  * @param portNames
  *   hierarchical port names used in fault reports; ports missing from the map fall back to an identity-based
  *   placeholder. Build one from a root component with `Index(root).ports.map(_.swap).toMap`.
  * @param probes
  *   internal ports to keep observable, by port or hierarchical name (a bus name declares every bit)
  * @param strict
  *   reject host access to non-pin, non-probe ports; without it any port may be accessed, for debugging. Devices may
  *   only attach to pins either way
  */
final class RefSim(
    circuit: Circuit,
    conf: Config = Config.default,
    pacing: Pacing = Pacing(1.us, per = 1.second),
    onFault: FaultPolicy = FaultPolicy.Halt,
    portNames: Map[Port, String] = Map.empty,
    probes: Set[Port | String] = Set.empty[Port | String],
    strict: Boolean = false
) extends LiveSim(
      () => GateEngine(GateProcessor.setup(circuit, conf, portNames, probes, strict)),
      pacing,
      onFault
    )

object RefSim {

  /** Build a reference live simulator for a circuit.
    *
    * @param circuit
    *   the gate graph to simulate
    * @param conf
    *   gate and wire delays
    * @param pacing
    *   simulated time covered per wall-clock time while running; [[Pacing.RealTime]] is real time. The default covers 1
    *   us of simulated time per wall-clock second
    * @param onFault
    *   what to do when the engine reports a fault: [[FaultPolicy.Halt]] (the default) stops the simulation loop on the
    *   first fault, [[FaultPolicy.Continue]] keeps simulating and only notifies [[LiveSim.faults]] subscribers
    * @param portNames
    *   hierarchical port names used in fault reports; ports missing from the map fall back to an identity-based
    *   placeholder. Build one from a root component with `Index(root).ports.map(_.swap).toMap`.
    * @param probes
    *   internal ports to keep observable, by port or hierarchical name (a bus name declares every bit)
    * @param strict
    *   reject host access to non-pin, non-probe ports; without it any port may be accessed, for debugging. Devices may
    *   only attach to pins either way
    */
  def apply(
      circuit: Circuit,
      conf: Config = Config.default,
      pacing: Pacing = Pacing(1.us, per = 1.second),
      onFault: FaultPolicy = FaultPolicy.Halt,
      portNames: Map[Port, String] = Map.empty,
      probes: Set[Port | String] = Set.empty[Port | String],
      strict: Boolean = false
  ): RefSim =
    new RefSim(circuit, conf, pacing, onFault, portNames, probes, strict)
}
