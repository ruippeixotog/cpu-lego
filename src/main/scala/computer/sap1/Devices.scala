package computer.sap1

import scala.concurrent.{Future, Promise}

import component.sap1.Input
import core.*
import simulator.*
import util.Implicits.*

/** The SAP-1 programmer as a [[Device]]: the same per-word write protocol as [[Programmer.load]], with each phase held
  * for `phaseDelay` of simulated time through delayed drives instead of wall-clock waits, so a load is deterministic and
  * its speed is the simulator's pacing, not the protocol's.
  *
  * The device owns the `ramIn` lines while attached and holds `prog` and `write` low between loads. [[load]] queues a
  * program from the host; raising [[start]] begins loading it, and the returned future completes once the whole program
  * is stored and `prog` has been released for one phase. [[load]] throws while [[start]] is high, so lower it before
  * queueing the next load. The future fails if the device is detached before the load completes.
  *
  * @param phaseDelay
  *   simulated time per protocol phase; must cover the circuit's settling bound, as [[SAP1.phaseBound]] does
  */
final class ProgrammerDevice(ramIn: Input, phaseDelay: SimDuration) extends Device {
  require(phaseDelay > SimDuration.Zero, "phaseDelay must be positive")

  /** Raise to begin loading the queued program. */
  val start: Port = new Port

  // The phase timer: a private pin the device toggles with a delayed drive, so each phase ends in a callback at a
  // fixed simulated instant. Drives issued from a callback land one tick later, so consecutive landings are exactly
  // `phaseDelay` ticks apart.
  private val timer = new Port
  private var timerLevel = false

  private enum Stage {
    case Settling, WritePulse, WriteLow, Released
  }

  // Host-queued load and the load in progress. Guarded by this device's monitor: load is called from a host thread,
  // the callbacks run on the simulation thread.
  private var queued: Option[(List[(MemEntry, Int)], Promise[Unit])] = None
  private var remaining: List[(MemEntry, Int)] = Nil
  private var current: Option[Promise[Unit]] = None
  private var stage: Stage = Stage.Settling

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
    if (queued.isDefined || current.isDefined)
      throw new IllegalStateException("a load is already queued or in progress")
    val promise = Promise[Unit]()
    queued = Some((prog.zipWithIndex, promise))
    promise.future
  }

  def onAttach(ctx: DeviceContext): Unit = synchronized {
    ctx.onChange(timer)(synchronized(advance(ctx)))
    ctx.onRise(start)(synchronized {
      startLevel = true
      beginQueued(ctx)
    })
    ctx.onFall(start)(synchronized { startLevel = false })
    ctx.drive(ramIn.prog, Some(false))
    ctx.drive(ramIn.write, Some(false))
    startLevel = ctx.read(start) == Some(true)
    if (startLevel) beginQueued(ctx)
  }

  override def onDetach(): Unit = synchronized {
    val failure = new IllegalStateException("ProgrammerDevice detached before the load completed")
    queued.foreach(_._2.tryFailure(failure))
    current.foreach(_.tryFailure(failure))
    queued = None
    current = None
    remaining = Nil
  }

  private def beginQueued(ctx: DeviceContext): Unit =
    if (current.isEmpty)
      queued match {
        case Some((words, promise)) =>
          queued = None
          remaining = words
          current = Some(promise)
          begin(ctx)
        case None => ()
      }

  private def begin(ctx: DeviceContext): Unit =
    remaining match {
      case (entry, addr) :: _ =>
        driveWord(ctx, entry, addr)
        stage = Stage.Settling
        scheduleTimer(ctx)
      case Nil =>
        ctx.drive(ramIn.prog, Some(false))
        stage = Stage.Released
        scheduleTimer(ctx)
    }

  private def advance(ctx: DeviceContext): Unit =
    if (current.isDefined)
      stage match {
        case Stage.Settling =>
          ctx.drive(ramIn.write, Some(true))
          stage = Stage.WritePulse
          scheduleTimer(ctx)
        case Stage.WritePulse =>
          ctx.drive(ramIn.write, Some(false))
          stage = Stage.WriteLow
          scheduleTimer(ctx)
        case Stage.WriteLow =>
          remaining = remaining.tail
          begin(ctx)
        case Stage.Released =>
          val promise = current.get
          current = None
          promise.trySuccess(())
          ()
      }

  private def driveWord(ctx: DeviceContext, entry: MemEntry, addr: Int): Unit = {
    val data = entry match {
      case instr: Instr => instr.repr
      case Data(value) => value.toBoolVec(ramIn.data.length)
    }
    ctx.drive(ramIn.prog, Some(true))
    ramIn.addr.ports.zip(addr.toBoolVec(ramIn.addr.length)).foreach { case (port, bit) =>
      ctx.drive(port, Some(bit))
    }
    ramIn.data.ports.zip(data).foreach { case (port, bit) => ctx.drive(port, Some(bit)) }
    ctx.drive(ramIn.write, Some(false))
  }

  private def scheduleTimer(ctx: DeviceContext): Unit = {
    timerLevel = !timerLevel
    ctx.drive(timer, Some(timerLevel), phaseDelay)
  }
}

/** The SAP-1 clock driver as a [[Device]]: while its [[run]] pin is high it toggles `clkSig` every `halfPeriod`
  * simulated ticks, until `hlt` rises.
  *
  * The device owns `clkSig` while attached and drives it low from attach, so the host must not drive `clkSig` itself;
  * the host controls the clock through [[run]] alone. Raising `run` starts toggling from low, lowering it stops the
  * clock low. When `hlt` rises the clock stops at its current level and [[done]] completes; [[done]] fails if the
  * device is detached before then. A device runs one execution: attach a new device per run.
  *
  * @param halfPeriod
  *   simulated time per half period; must cover the circuit's settling bound, as [[SAP1.phaseBound]] does
  */
final class ClockDriverDevice(clkSig: Port, hlt: Port, halfPeriod: SimDuration) extends Device {
  require(halfPeriod > SimDuration.Zero, "halfPeriod must be positive")

  /** Raise to run the clock, lower to stop it low. */
  val run: Port = new Port

  private val donePromise = Promise[Unit]()

  /** Completes when `hlt` rises; fails on detach before then. */
  def done: Future[Unit] = donePromise.future

  private enum State {
    case Idle, Running, Halted
  }
  private var state: State = State.Idle

  // The level the device last scheduled on clkSig; an edge callback whose level differs is not this device's toggle
  // landing (the initial low drive landing after a start, say) and schedules nothing.
  private var level = false
  private var attached = false

  def onAttach(ctx: DeviceContext): Unit = {
    if (attached) throw new IllegalStateException("ClockDriverDevice is one-shot: attach a new device per run")
    attached = true
    ctx.onRise(run)(start(ctx))
    ctx.onFall(run)(stop(ctx))
    ctx.onRise(hlt)(halt(ctx))
    ctx.onRise(clkSig)(edge(ctx, rose = true))
    ctx.onFall(clkSig)(edge(ctx, rose = false))
    if (ctx.read(hlt) == Some(true)) halt(ctx)
    else if (ctx.read(run) == Some(true)) start(ctx)
    else ctx.drive(clkSig, Some(false))
  }

  override def onDetach(): Unit = {
    donePromise.tryFailure(new IllegalStateException("ClockDriverDevice detached before the program halted"))
    ()
  }

  private def start(ctx: DeviceContext): Unit =
    if (state == State.Idle) {
      state = State.Running
      level = true
      ctx.drive(clkSig, Some(false))
      ctx.drive(clkSig, Some(true), halfPeriod + 1)
    }

  private def stop(ctx: DeviceContext): Unit =
    if (state == State.Running) {
      state = State.Idle
      level = false
      ctx.drive(clkSig, Some(false))
    }

  // The hlt callback is registered before the clkSig edge callbacks, so a halt is always recorded before any
  // same-tick edge runs: edge only ever toggles a running clock.
  private def edge(ctx: DeviceContext, rose: Boolean): Unit =
    if (state == State.Running && level == rose) {
      level = !rose
      ctx.drive(clkSig, Some(level), halfPeriod)
    }

  private def halt(ctx: DeviceContext): Unit =
    if (state != State.Halted) {
      state = State.Halted
      // Hold the current level: the drive cancels any pending toggle. Before the first drive has landed the read is
      // None, and driving None would cancel that pending drive and leave clkSig floating; hold the level last
      // scheduled instead.
      ctx.drive(clkSig, ctx.read(clkSig).orElse(Some(level)))
      donePromise.trySuccess(())
      ()
    }
}
