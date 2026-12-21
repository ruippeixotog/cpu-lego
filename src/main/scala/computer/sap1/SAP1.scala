package computer.sap1

import scala.concurrent.duration.*
import scala.concurrent.{Await, ExecutionContext, Future}

import component.BuilderAPI.*
import component.sap1.*
import computer.sap1.Instr.*
import core.*
import simulator.{Circuit, Config, Index, RefSim, Sim, Sync}
import util.Formatter
import util.Implicits.*

case class SAP1(prog: List[MemEntry], debug: Boolean = false) {

  val ramIn = {
    val prog, write = newPort()
    val addr = newBus(4)
    val data = newBus(8)
    Input(prog, write, addr, data)
  }

  val clkSig, clr = newPort()
  val ((hlt, out), comp) = buildComponent { sap1(clkSig, clr, ramIn) }

  val index = Index(comp)

  val conf: Config = Config.default

  /** The gate-level circuit, exposed for engine-native drivers (e.g. benchmarks) that drive the [[Engine]] directly
    * instead of the wall-clock paced [[Sim]].
    */
  val circuit: Circuit = Circuit(comp)

  // The demo paces the reference simulator well above real time, so that a
  // derived wall-clock phase bound comfortably covers gate propagation.
  private val pacing: Pacing = Pacing(100.us, per = 1.second)

  // Device mode paces far faster: the programmer and clock protocols run in simulated time, so pacing changes only
  // how fast simulated time passes, never what happens in it.
  private val devicePacing: Pacing = Pacing(10.ms, per = 1.second)

  /** Conservative hardware-style phase bound: every combinational path settles within (components + wires + 1)
    * gate/wire delays of its inputs changing, so holding one bound guarantees the previous drive has propagated
    * everywhere. The short-circuit tolerance is excluded: it only governs multi-driver conflicts, not propagation.
    * Exposed for engine-native drivers (e.g. benchmarks) that cannot use the wall-clock paced [[Sim]] protocol.
    */
  val phaseBound: SimDuration =
    Ordering[SimDuration].max(
      conf.gateDelay,
      conf.wireDelay
    ) * (circuit.components.size + circuit.wires.size + 1).toLong

  /** The same conservative bound as [[phaseBound]], in wall-clock time through the simulator's pace. */
  val phaseBoundWall: FiniteDuration = pacing.wallTime(phaseBound)

  /** [[phaseBound]] as a device delay: the phase delay of [[ProgrammerDevice]] and the half period of
    * [[ClockDriverDevice]] in device mode.
    */
  private val phaseDelay: SimDuration = phaseBound

  private val clkOut = index.ports("sap1.clock.out")
  private val ringOut = index.buses("sap1.sequencer.ringCounter.out")

  /** A live simulation of the SAP1. Asserts the asynchronous clear, awaits the reset state on the wires — the derived
    * clock low and the ring counter in its initial state — then releases clear and holds one phase bound so the release
    * propagates everywhere before anything is driven.
    */
  def setup(using ExecutionContext): Future[Sim] = {
    val sim = RefSim(circuit, conf, pacing = pacing)
    sim.start()
    sim.set(clkSig, false)
    reset(sim, phaseBoundWall)
  }

  /** A live simulation for device mode: like [[setup]], but paced at the device rate and with a [[ClockDriverDevice]]
    * and a [[ProgrammerDevice]] attached before the simulation starts, so the devices own `clkSig` and the `ramIn`
    * lines from power-on and the host never drives them — no line is ever left floating between host and device. The
    * reset sequence is the same; programming and clocking then run in simulated time through [[loadDevices]] and
    * [[executeDevices]].
    */
  def setupDevices(using ExecutionContext): Future[(Sim, ClockDriverDevice, ProgrammerDevice)] = {
    val sim = RefSim(circuit, conf, pacing = devicePacing)
    val clock = new ClockDriverDevice(clkSig, hlt, phaseDelay)
    val programmer = new ProgrammerDevice(ramIn, phaseDelay)
    sim.attach(clock)
    sim.attach(programmer)
    sim.start()
    // One phase bound at the device pace, so the release has propagated in simulated time before anything is driven,
    // exactly as in setup.
    reset(sim, devicePacing.wallTime(phaseBound))
      .map(sim => (sim, clock, programmer))
  }

  /** The reset sequence shared by [[setup]] and [[setupDevices]]: assert the asynchronous clear, await the reset state
    * on the wires — the derived clock low and the ring counter in its initial state — then release clear and hold
    * `hold` so the release propagates everywhere before anything is driven.
    */
  private def reset(sim: Sim, hold: FiniteDuration)(using ExecutionContext): Future[Sim] = {
    sim.set(clr, false)
    Sync
      .awaitCondition(sim, clkOut +: ringOut)(
        sim.get(clkOut) == Some(false) && sim.get(ringOut) == Vector.fill(6)(Some(false)).updated(0, Some(true))
      )
      .flatMap { _ =>
        sim.set(clr, true)
        Sync.after(hold).map(_ => sim)
      }
  }

  def printState(sim: Sim): Unit = {
    val fmt = Formatter(sim, index) {
      case ("r", v) => v.indexOf(Some(true)) + 1
      case ("ins", v) => v.sequence.flatMap(Instr.apply).getOrElse("x")
    }

    fmt.print(s"""
      |---- clk=%b{sap1.clock.out} hlt=%b{sap1.out1} ----
      |t: %r{sap1.sequencer.ringCounter.out}
      |instr: %b{sap1.instr}
      |con: %b{sap1.sequencer.out_con[0,4]} %b{*[4,8]} %b{*[8,12]}
      |bus: %b{sap1.bus}
      |
      |pc: %b{sap1.progCounter.counter.out}
      |ir: %b{sap1.instrRegister.register.out} (%u{*})
      |ar: %b{sap1.accumulator.register.out} (%i{*})
      |br: %b{sap1.register.out} (%i{*})
      |mr: %b{sap1.inputAndMar.register.out} (%u{*})
      |ram: %b{sap1.ram.ram.buffered.xs} / %ins{*}
      |out: %b{sap1.out2} (%i{*})
      |----
    """.stripMargin)
  }

  /** Load the program and bit-bang the clock until it halts. Returns a Future of the stopped simulator, still readable
    * via get. The device-mode counterpart is [[runDevices]].
    *
    * The clock protocol is observational: each rising edge of the driven clock is followed until the derived clock
    * toggles — or the halt line asserts, which freezes the derived clock — then the driven clock is released for one
    * phase bound, the hardware equivalent of a minimum pulse width. Releasing `prog` after programming likewise holds
    * one bound: a mode switch with no wire to observe.
    */
  def run(using ExecutionContext): Future[Sim] =
    for {
      sim <- setup
      _ <- Programmer.load(sim, ramIn, prog, phaseBoundWall)
      sim2 <- execute(sim)
    } yield sim2

  /** Bit-bang the clock until the program halts. Returns a Future of the stopped simulator. Public so tests can execute
    * custom load sequences (e.g. loading twice) before running.
    */
  def execute(sim: Sim)(using ExecutionContext): Future[Sim] =
    for {
      _ <- Sync.after(phaseBoundWall)
      _ <- clockUntilHalt(sim)
    } yield {
      sim.stop()
      sim
    }

  /** Load `entries` through the [[ProgrammerDevice]] attached by [[setupDevices]]: queue the program, pulse its start
    * pin, and complete once the device has stored it and `prog`/`write` read low. The device keeps holding the `ramIn`
    * lines afterwards, so loading again is another pulse, with no line ever floating in between.
    */
  def loadDevices(sim: Sim, programmer: ProgrammerDevice, entries: List[MemEntry] = prog)(using
      ExecutionContext
  ): Future[Unit] = {
    val done = programmer.load(entries)
    sim.set(programmer.start, true)
    // Lower start and observe it low before completing, so the next load's raise is a real rising edge.
    done.transformWith { result =>
      sim.set(programmer.start, false)
      Sync
        .awaitCondition(sim, Seq(programmer.start, ramIn.prog, ramIn.write))(
          sim.get(programmer.start) == Some(false) && sim.get(ramIn.prog) == Some(false) &&
            sim.get(ramIn.write) == Some(false)
        )
        .transform(_ => result)
    }
  }

  /** Run `clock` — the driver attached by [[setupDevices]] — until the program halts. Returns a Future of the stopped
    * simulator, still readable via get. The device-mode counterpart of [[execute]].
    */
  def executeDevices(sim: Sim, clock: ClockDriverDevice)(using ExecutionContext): Future[Sim] = {
    val debugWatch =
      if (debug) {
        var lastClk: Option[Boolean] = None
        Some(sim.watch(clkOut) { update =>
          if (update.value != lastClk) {
            lastClk = update.value
            printState(sim)
          }
        })
      } else None
    sim.set(clock.run, true)
    clock.done
      .flatMap(_ => Sync.awaitCondition(sim, Seq(hlt))(sim.get(hlt) == Some(true)))
      .map { _ =>
        debugWatch.foreach(_.close())
        sim.stop()
        sim
      }
  }

  /** Load the program and clock it to halt entirely through devices: [[setupDevices]], [[loadDevices]],
    * [[executeDevices]]. Deterministic in simulated time and paced far above the wall-clock [[run]], so it finishes
    * sooner; the stopped simulator is still readable via get.
    */
  def runDevices(using ExecutionContext): Future[Sim] =
    for {
      (sim, clock, programmer) <- setupDevices
      _ <- loadDevices(sim, programmer)
      sim2 <- executeDevices(sim, clock)
    } yield sim2

  private def clockUntilHalt(sim: Sim)(using ExecutionContext): Future[Unit] = {
    def loop(expectHigh: Boolean): Future[Unit] = {
      sim.set(clkSig, true)
      Sync
        .awaitCondition(sim, Seq(clkOut, hlt))(sim.get(clkOut) == Some(expectHigh) || sim.get(hlt) == Some(true))
        .flatMap { _ =>
          if (debug) printState(sim)
          if (sim.get(hlt) == Some(true)) Future.successful(())
          else {
            sim.set(clkSig, false)
            Sync.after(phaseBoundWall).flatMap(_ => loop(!expectHigh))
          }
        }
    }
    loop(true)
  }
}

object SAP1 {

  /** The demo program, shared by the app and engine-native drivers: 10 + 14 + 18 - 20 = 22. */
  val demoProg: List[MemEntry] = List(
    LDA(9),
    ADD(10),
    ADD(11),
    SUB(12),
    OUT,
    HLT,
    Data(0),
    Data(0),
    Data(0),
    Data(10),
    Data(14),
    Data(18),
    Data(20)
  )
}

/** The SAP-1 demo. With `--devices`, programming and clocking run through [[ProgrammerDevice]] and
  * [[ClockDriverDevice]] instead of the wall-clock protocol.
  */
object SAP1App {
  def main(args: Array[String]): Unit = {
    given ExecutionContext = ExecutionContext.global

    val sap1 = SAP1(SAP1.demoProg, debug = true)
    println(
      Await
        .result(if (args.contains("--devices")) sap1.runDevices else sap1.run, Duration.Inf)
        .get(sap1.out)
        .render("out: %i")
    )
  }
}
