package computer.sap1

import scala.concurrent.Await
import scala.concurrent.duration.Duration

import component.BuilderAPI.*
import component.sap1.Input
import core.*
import simulator.*
import testkit.*
import util.Implicits.*

/** The SAP-1 devices on a bare engine: no circuit, so every pin level is the device's own drive and the protocol timing
  * is sampled at exact simulated instants.
  */
class DevicesSpec extends BaseSpec {

  def bareRamIn: Input = {
    val prog, write = newPort()
    Input(prog, write, newBus(4), newBus(8))
  }

  def bareEngine: GateProcessor = GateProcessor.setup(Circuit(Nil, Nil), Config.default, Map.empty)

  "ProgrammerDevice" should {

    "run the per-word write protocol in simulated time" in {
      val ramIn = bareRamIn
      val device = new ProgrammerDevice(ramIn, phaseDelay = 10.ns)
      val done = device.load(List(Data(0x11), Data(0x22)))
      var sim = bareEngine.attach(device).set(device.start, true)

      // Word 0 settling: address and data driven, write low.
      sim = sim.runTo(SimTime.Zero + 5.ns)
      sim.get(ramIn.prog) must beEqualTo(Some(true))
      sim.get(ramIn.addr).sequence.map(_.toInt) must beEqualTo(Some(0))
      sim.get(ramIn.data).sequence.map(_.toInt) must beEqualTo(Some(0x11))
      sim.get(ramIn.write) must beEqualTo(Some(false))

      // Write pulse, then write low again with the address unchanged.
      sim = sim.runTo(SimTime.Zero + 15.ns)
      sim.get(ramIn.write) must beEqualTo(Some(true))
      sim = sim.runTo(SimTime.Zero + 25.ns)
      sim.get(ramIn.write) must beEqualTo(Some(false))
      sim.get(ramIn.addr).sequence.map(_.toInt) must beEqualTo(Some(0))

      // Word 1 settling, its write pulse, and write low again.
      sim = sim.runTo(SimTime.Zero + 35.ns)
      sim.get(ramIn.addr).sequence.map(_.toInt) must beEqualTo(Some(1))
      sim.get(ramIn.data).sequence.map(_.toInt) must beEqualTo(Some(0x22))
      sim.get(ramIn.write) must beEqualTo(Some(false))
      sim = sim.runTo(SimTime.Zero + 45.ns)
      sim.get(ramIn.write) must beEqualTo(Some(true))
      sim = sim.runTo(SimTime.Zero + 55.ns)
      sim.get(ramIn.write) must beEqualTo(Some(false))

      // Prog released for one phase before completion.
      sim = sim.runTo(SimTime.Zero + 65.ns)
      sim.get(ramIn.prog) must beEqualTo(Some(false))
      done.isCompleted must beFalse
      sim = sim.runTo(SimTime.Zero + 70.ns)
      done.isCompleted must beTrue
    }

    "complete an empty load with prog released" in {
      val ramIn = bareRamIn
      val device = new ProgrammerDevice(ramIn, phaseDelay = 10.ns)
      val done = device.load(Nil)
      val sim = bareEngine.attach(device).set(device.start, true).runTo(SimTime.Zero + 10.ns)
      sim.get(ramIn.prog) must beEqualTo(Some(false))
      done.isCompleted must beTrue
    }

    "load again after a completed load" in {
      val ramIn = bareRamIn
      val device = new ProgrammerDevice(ramIn, phaseDelay = 10.ns)
      val first = device.load(List(Data(0x11)))
      var sim = bareEngine.attach(device).set(device.start, true).runTo(SimTime.Zero + 40.ns)
      first.isCompleted must beTrue

      sim = sim.set(device.start, false).runTo(SimTime.Zero + 41.ns)
      val second = device.load(List(Data(0x33)))
      sim = sim.set(device.start, true).runTo(SimTime.Zero + 45.ns)
      sim.get(ramIn.prog) must beEqualTo(Some(true))
      sim.get(ramIn.data).sequence.map(_.toInt) must beEqualTo(Some(0x33))
      sim = sim.runTo(SimTime.Zero + 85.ns)
      second.isCompleted must beTrue
      sim.get(ramIn.prog) must beEqualTo(Some(false))
    }

    "reject a second load while one is queued" in {
      val device = new ProgrammerDevice(bareRamIn, phaseDelay = 10.ns)
      device.load(List(Data(0x11)))
      device.load(List(Data(0x22))) must throwAn[IllegalStateException]
    }

    "reject a load queued while start is already high" in {
      val ramIn = bareRamIn
      val device = new ProgrammerDevice(ramIn, phaseDelay = 10.ns)
      // The rising edge happens with nothing queued; queueing now would wait for an edge that already passed.
      var sim = bareEngine.attach(device).set(device.start, true).runTo(SimTime.Zero + 2.ns)
      device.load(List(Data(0x11))) must throwAn[IllegalStateException]

      sim = sim.set(device.start, false).runTo(SimTime.Zero + 4.ns)
      val done = device.load(List(Data(0x11)))
      sim = sim.set(device.start, true).runTo(SimTime.Zero + 50.ns)
      done.isCompleted must beTrue
      sim.get(ramIn.data).sequence.map(_.toInt) must beEqualTo(Some(0x11))
    }

    "reject a phaseDelay whose scheduled delays would overflow" in {
      // Three phases per word plus the release phase, over a full 16-word RAM: the largest delay a load schedules
      // is (3 * 16 + 1) * phaseDelay, so that product must fit in a SimDuration.
      val maxPhaseDelay = SimDuration.fromTicks(Long.MaxValue / (3 * 16 + 1))
      new ProgrammerDevice(bareRamIn, phaseDelay = maxPhaseDelay) must not(throwAn[IllegalArgumentException])
      new ProgrammerDevice(bareRamIn, phaseDelay = maxPhaseDelay + SimDuration.Tick) must throwAn[
        IllegalArgumentException
      ]
      new ProgrammerDevice(bareRamIn, phaseDelay = SimDuration.fromTicks(Long.MaxValue / 2)) must throwAn[
        IllegalArgumentException
      ]
    }

    "fail the load when detached mid-load" in {
      val ramIn = bareRamIn
      val device = new ProgrammerDevice(ramIn, phaseDelay = 10.ns)
      val done = device.load(List(Data(0x11)))
      val sim = bareEngine
        .attach(device)
        .set(device.start, true)
        .runTo(SimTime.Zero + 5.ns)
        .detach(device)
        .runTo(SimTime.Zero + 10.ns)
      sim.get(ramIn.prog) must beEqualTo(None)
      Await.result(done, Duration(10, "s")) must throwAn[IllegalStateException]
    }
  }

  "ClockDriverDevice" should {

    "toggle while run is high and stop once hlt is sampled high at an edge" in {
      val clk, hlt = new Port
      val clock = new ClockDriverDevice(clk, hlt, halfPeriod = 10.ns)
      var sim = bareEngine.set(clock.run, true).run().attach(clock)

      sim = sim.runTo(SimTime.Zero + 5.ns)
      sim.get(clk) must beEqualTo(Some(false))
      sim = sim.runTo(SimTime.Zero + 15.ns)
      sim.get(clk) must beEqualTo(Some(true))
      sim = sim.runTo(SimTime.Zero + 25.ns)
      sim.get(clk) must beEqualTo(Some(false))

      // Halt during the low phase: hlt is sampled at the clock's own edges, so the pending rise still lands and the
      // clock stops high, with no further edges.
      sim = sim.set(hlt, true).runTo(SimTime.Zero + 100.ns)
      clock.done.isCompleted must beTrue
      sim.get(clk) must beEqualTo(Some(true))
    }

    "stop after the pending edge when run falls and resume when it rises" in {
      val clk, hlt = new Port
      val clock = new ClockDriverDevice(clk, hlt, halfPeriod = 10.ns)
      var sim = bareEngine.set(clock.run, true).run().attach(clock).runTo(SimTime.Zero + 15.ns)
      sim.get(clk) must beEqualTo(Some(true))

      sim = sim.set(clock.run, false).runTo(SimTime.Zero + 50.ns)
      sim.get(clk) must beEqualTo(Some(false))
      clock.done.isCompleted must beFalse

      // runTo stops at the last event batch, so the resume starts from the stop's tick, not 50.
      sim = sim.set(clock.run, true).runTo(SimTime.Zero + 35.ns)
      sim.get(clk) must beEqualTo(Some(true))
    }

    "complete without toggling when hlt is already high at attach" in {
      val clk, hlt = new Port
      val clock = new ClockDriverDevice(clk, hlt, halfPeriod = 10.ns)
      val sim = bareEngine.set(hlt, true).set(clock.run, true).run().attach(clock).runTo(SimTime.Zero + 50.ns)
      clock.done.isCompleted must beTrue
      sim.get(clk) must beEqualTo(Some(false))
    }

    "hold each phase for exactly halfPeriod ticks" in {
      val clk, hlt = new Port
      val clock = new ClockDriverDevice(clk, hlt, halfPeriod = 10.ns)
      var sim = bareEngine.set(clock.run, true).run().attach(clock)

      // The first low phase lasts the full half period, not one tick under it, and so does the high phase after it.
      sim = sim.runTo(SimTime.Zero + 11.ns)
      sim.get(clk) must beEqualTo(Some(false))
      sim = sim.runTo(SimTime.Zero + 12.ns)
      sim.get(clk) must beEqualTo(Some(true))
      sim = sim.runTo(SimTime.Zero + 21.ns)
      sim.get(clk) must beEqualTo(Some(true))
      sim = sim.runTo(SimTime.Zero + 22.ns)
      sim.get(clk) must beEqualTo(Some(false))
    }

    "ignore a glitch on hlt between clock edges" in {
      val clk, hlt = new Port
      val clock = new ClockDriverDevice(clk, hlt, halfPeriod = 10.ns)
      var sim = bareEngine.set(clock.run, true).run().attach(clock).runTo(SimTime.Zero + 15.ns)
      sim.get(clk) must beEqualTo(Some(true))

      // hlt pulses high and low again between edges: sampled only at the edges, it stops nothing.
      sim = sim.set(hlt, true).runTo(SimTime.Zero + 17.ns).set(hlt, false).runTo(SimTime.Zero + 30.ns)
      clock.done.isCompleted must beFalse
      sim.get(clk) must beEqualTo(Some(false))

      // Held high, it is sampled at the next edge and the clock stops there.
      sim = sim.set(hlt, true).runTo(SimTime.Zero + 100.ns)
      clock.done.isCompleted must beTrue
      sim.get(clk) must beEqualTo(Some(true))
    }

    "fail done when detached before hlt" in {
      val clk, hlt = new Port
      val clock = new ClockDriverDevice(clk, hlt, halfPeriod = 10.ns)
      bareEngine
        .set(clock.run, true)
        .run()
        .attach(clock)
        .runTo(SimTime.Zero + 15.ns)
        .detach(clock)
        .runTo(SimTime.Zero + 20.ns)
      Await.result(clock.done, Duration(10, "s")) must throwAn[IllegalStateException]
    }
  }
}
