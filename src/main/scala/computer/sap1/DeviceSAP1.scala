package computer.sap1

import scala.concurrent.{ExecutionContext, Future}

import simulator.{Sim, Sync}

/** A SAP-1 running in device mode: the live simulation with its [[ProgrammerDevice]] and [[ClockDriverDevice]]
  * attached, as one value, so the devices driven are always the ones attached to [[sim]]. Obtained from
  * [[SAP1.setupDevices]]; programming and clocking then run in simulated time through [[load]] and [[execute]].
  */
final class DeviceSAP1 private[sap1] (
    sap1: SAP1,
    val sim: Sim,
    clock: ClockDriverDevice,
    programmer: ProgrammerDevice
) {

  /** Load the program through the programmer device: queue it, pulse its start pin, and complete once the device has
    * stored it and the start pin reads low again. The device keeps holding the `ramIn` lines afterwards, so loading
    * again is another pulse, with no line ever floating in between.
    */
  def load()(using ExecutionContext): Future[Unit] = {
    val done = programmer.load(sap1.prog)
    sim.set(programmer.start, true)
    // Lower start and observe it low before completing, so the next load's raise is a real rising edge. The
    // programmer's future completes a phase after `prog` and `write` go low, so observing `start` low is enough —
    // and if the programmer was detached mid-load, its failure reaches the caller instead of hanging on lines the
    // detach released.
    done.transformWith { result =>
      sim.set(programmer.start, false)
      Sync.awaitPort(sim, programmer.start, Some(false)).transform(_ => result)
    }
  }

  /** Run the clock driver until the program halts. Returns a Future of the stopped simulator, still readable via get.
    * The device-mode counterpart of [[SAP1.execute]].
    */
  def execute()(using ExecutionContext): Future[Sim] = {
    val debugWatch =
      if (sap1.debug) Some(sim.watch(sap1.clkOut)(_ => sap1.printState(sim)))
      else None
    sim.set(clock.run, true)
    clock.done
      .flatMap(_ => Sync.awaitPort(sim, sap1.hlt, Some(true)))
      .map { _ =>
        debugWatch.foreach(_.close())
        sim.stop()
        sim
      }
  }
}
