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

  // The package pins: the board-level ports a host drives and reads. The inner component's own named ports stay
  // internal (`sap1.*`); only these are pins of the top-level component.
  val ((hlt, out), comp) = buildComponent {
    val env = summon[BuilderEnv]
    env.register("clkSig", clkSig, Some(Direction.Input))
    env.register("clr", clr, Some(Direction.Input))
    env.register("ramIn_prog", ramIn.prog, Some(Direction.Input))
    env.register("ramIn_write", ramIn.write, Some(Direction.Input))
    env.register("ramIn_addr", ramIn.addr, Some(Direction.Input))
    env.register("ramIn_data", ramIn.data, Some(Direction.Input))
    val (hlt, out) = sap1(clkSig, clr, ramIn)
    env.register("hlt", hlt, Some(Direction.Output))
    env.register("out", out, Some(Direction.Output))
    (hlt, out)
  }

  val index = Index(comp)

  val conf: Config = Config.default

  /** The gate-level circuit, exposed for engine-native drivers (e.g. benchmarks) that drive the [[Engine]] directly
    * instead of the wall-clock paced [[Sim]].
    */
  val circuit: Circuit = Circuit(comp)

  // The demo paces the reference simulator well above real time, so that a
  // derived wall-clock phase bound comfortably covers gate propagation.
  private val pacing: Pacing = Pacing(100.us, per = 1.second)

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

  private val clkOut = index.ports("sap1.clock.out")
  private val ringOut = index.buses("sap1.sequencer.ringCounter.out")

  private val stateTemplate = """
    |---- clk=%b{sap1.clock.out} hlt=%b{hlt} ----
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
    |out: %b{out} (%i{*})
    |----
    """.stripMargin

  /** Internal wires the tooling reads, declared as probes so the sim can run in strict mode: everything [[printState]]
    * formats, plus the derived clock and ring counter the reset handshake and clocking read directly.
    */
  private val probes: Set[Port | String] = Formatter.paths(stateTemplate) ++ (clkOut +: ringOut)

  /** A live simulation of the SAP1, in strict mode: host access is limited to the pins and the declared probes. Asserts
    * the asynchronous clear, awaits the reset state on the wires — the derived clock low and the ring counter in its
    * initial state — then releases clear and holds one phase bound so the release propagates everywhere before anything
    * is driven.
    */
  def setup(using ExecutionContext): Future[Sim] = {
    val sim = RefSim(circuit, conf, pacing = pacing, probes = probes, strict = true)
    sim.start()
    sim.set(clkSig, false)
    sim.set(clr, false)
    Sync
      .awaitCondition(sim, clkOut +: ringOut)(
        sim.get(clkOut) == Some(false) && sim.get(ringOut) == Vector.fill(6)(Some(false)).updated(0, Some(true))
      )
      .flatMap { _ =>
        sim.set(clr, true)
        Sync.after(phaseBoundWall).map(_ => sim)
      }
  }

  def printState(sim: Sim): Unit = {
    val fmt = Formatter(sim, index) {
      case ("r", v) => v.indexOf(Some(true)) + 1
      case ("ins", v) => v.sequence.flatMap(Instr.apply).getOrElse("x")
    }

    fmt.print(stateTemplate)
  }

  /** Load the program and bit-bang the clock until it halts. Returns a Future of the stopped simulator, still readable
    * via get.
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

object SAP1App extends App {
  given ExecutionContext = ExecutionContext.global

  val sap1 = SAP1(SAP1.demoProg, debug = true)
  println(Await.result(sap1.run, Duration.Inf).get(sap1.out).render("out: %i"))
}
