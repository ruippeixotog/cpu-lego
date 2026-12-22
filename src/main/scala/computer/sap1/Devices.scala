package computer.sap1

import scala.concurrent.{Future, Promise}

import component.sap1.Input
import core.*
import simulator.*
import util.Implicits.*

/** The SAP-1 programmer as a [[Device]]: the same per-word write protocol as [[Programmer.load]], with each phase held
  * for `phaseDelay` of simulated time through delayed drives instead of wall-clock waits, so a load is deterministic
  * and its speed is the simulator's pacing, not the protocol's.
  *
  * The device owns the `ramIn` lines while attached and holds `prog` and `write` low between loads. [[load]] queues a
  * program from the host; raising [[start]] begins loading it — the whole waveform is scheduled at that instant — and
  * the returned future completes once the whole program is stored and `prog` has been released for one phase. Hold
  * [[start]] high until the future completes, then lower it before queueing the next load: [[load]] throws while
  * [[start]] is high. The future fails if the device is detached before the load completes.
  *
  * @param phaseDelay
  *   simulated time per protocol phase; must cover the circuit's settling bound, as [[SAP1.phaseBound]] does, and be
  *   small enough that a full load's scheduled delays fit in a [[SimDuration]]
  */
final class ProgrammerDevice(ramIn: Input, phaseDelay: SimDuration) extends Device {
  require(phaseDelay > SimDuration.Zero, "phaseDelay must be positive")
  // A full load schedules delays up to (3 * words + 1) * phaseDelay; beyond that bound the multiplication in
  // `schedule` overflows and throws inside the start callback, hanging the load.
  try {
    val _ = phaseDelay * (3L * (1 << ramIn.addr.length) + 1)
  } catch {
    case _: ArithmeticException =>
      throw new IllegalArgumentException("phaseDelay too large: a full load's delays would overflow")
  }

  /** Raise to begin loading the queued program. */
  val start: Port = new Port

  // Raised by a delayed drive one phase after `prog` is released; its rise completes the load's future.
  private val stored = new Port

  // The queued or in-progress load. Guarded by this device's monitor: load is called from a host thread, the
  // callbacks run on the simulation thread.
  private var pending: Option[(List[MemEntry], Promise[Unit])] = None

  // The level of `start` as last seen by the callbacks, so load can reject queueing while `start` is already high:
  // the rising edge that would begin the load has already happened, and the future would never complete.
  private var startLevel = false

  /** Queue `prog` for loading on the next rising edge of [[start]]. The future completes when the program is stored and
    * `prog` released. Throws if a load is already queued or in progress, if [[start]] is already high, or if the
    * program does not fit in RAM.
    */
  def load(prog: List[MemEntry]): Future[Unit] = synchronized {
    require(prog.length <= (1 << ramIn.addr.length), "program does not fit in RAM")
    if (startLevel)
      throw new IllegalStateException("start is already high: lower it before queueing a load")
    if (pending.isDefined)
      throw new IllegalStateException("a load is already queued or in progress")
    val promise = Promise[Unit]()
    pending = Some((prog, promise))
    promise.future
  }

  def onAttach(ctx: DeviceContext): Unit = synchronized {
    ctx.onRise(stored)(synchronized {
      pending.foreach(_._2.trySuccess(()))
      pending = None
      ctx.drive(stored, Some(false))
    })
    ctx.onRise(start)(synchronized {
      startLevel = true
      pending.foreach { case (prog, _) => schedule(ctx, prog) }
    })
    ctx.onFall(start)(synchronized { startLevel = false })
    ctx.drive(ramIn.prog, Some(false))
    ctx.drive(ramIn.write, Some(false))
    startLevel = ctx.read(start) == Some(true)
    if (startLevel) pending.foreach { case (prog, _) => schedule(ctx, prog) }
  }

  override def onDetach(): Unit = synchronized {
    pending.foreach(
      _._2.tryFailure(new IllegalStateException("ProgrammerDevice detached before the load completed"))
    )
    pending = None
  }

  // The whole load as one waveform: three phases per word — address and data settle with `write` low, the write
  // pulse, `write` low again — then `prog` released for a phase before `stored` rises. A device may have several
  // pending drives on one pin as long as they are issued in time order, so every drive is issued here.
  private def schedule(ctx: DeviceContext, prog: List[MemEntry]): Unit = {
    def at(phase: Int): SimDuration = SimDuration.Tick + phaseDelay * phase.toLong
    ctx.drive(ramIn.prog, Some(true))
    prog.zipWithIndex.foreach { case (entry, addr) =>
      ramIn.addr.ports.zip(addr.toBoolVec(ramIn.addr.length)).foreach { case (port, bit) =>
        ctx.drive(port, Some(bit), at(3 * addr))
      }
      ramIn.data.ports.zip(entry.bits(ramIn.data.length)).foreach { case (port, bit) =>
        ctx.drive(port, Some(bit), at(3 * addr))
      }
      ctx.drive(ramIn.write, Some(true), at(3 * addr + 1))
      ctx.drive(ramIn.write, Some(false), at(3 * addr + 2))
    }
    ctx.drive(ramIn.prog, Some(false), at(3 * prog.length))
    ctx.drive(stored, Some(true), at(3 * prog.length + 1) - SimDuration.Tick)
  }
}

/** The SAP-1 clock driver as a [[Device]]: while its [[run]] pin is high it toggles `clkSig` every `halfPeriod` of
  * simulated time, until `hlt` is high at a clock edge.
  *
  * The device owns `clkSig` while attached and drives it low from attach, so the host must not drive `clkSig` itself;
  * the host controls the clock through [[run]] alone. `hlt` is sampled only at the clock's own edges — each a full
  * `halfPeriod` after the previous, so it has settled — never on its own transitions: `hlt` is combinational and can
  * glitch while the instruction register changes. The clock may therefore make one more edge after `hlt` rises, which
  * is harmless because `hlt` freezes the derived clock; [[done]] then completes. Lowering `run` schedules no new edge,
  * so the clock stops once the pending edge lands; raising it resumes toggling. [[done]] fails if the device is
  * detached before the halt is sampled. A device runs one execution: attach a new device per run.
  *
  * @param halfPeriod
  *   simulated time per half period; must cover the circuit's settling bound, as [[SAP1.phaseBound]] does
  */
final class ClockDriverDevice(clkSig: Port, hlt: Port, halfPeriod: SimDuration) extends Device {
  require(halfPeriod > SimDuration.Zero, "halfPeriod must be positive")

  /** Raise to run the clock, lower to stop it. */
  val run: Port = new Port

  private val donePromise = Promise[Unit]()

  /** Completes when `hlt` is sampled high at a clock edge; fails on detach before then. */
  def done: Future[Unit] = donePromise.future

  def onAttach(ctx: DeviceContext): Unit = {
    ctx.onRise(run)(step(ctx))
    ctx.onChange(clkSig)(step(ctx))
    ctx.drive(clkSig, Some(false))
  }

  override def onDetach(): Unit = {
    donePromise.tryFailure(new IllegalStateException("ClockDriverDevice detached before the program halted"))
    ()
  }

  private def step(ctx: DeviceContext): Unit =
    if (ctx.read(run) == Some(true)) {
      if (ctx.read(hlt) == Some(true)) donePromise.trySuccess(())
      else ctx.read(clkSig).foreach(level => ctx.drive(clkSig, Some(!level), halfPeriod))
      ()
    }
}
