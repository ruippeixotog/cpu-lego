package simulator

import java.util.concurrent.atomic.{AtomicBoolean, AtomicLong, AtomicReference}
import java.util.concurrent.{CopyOnWriteArrayList, Executors, LinkedBlockingQueue, ThreadFactory, TimeUnit}

import scala.collection.concurrent.TrieMap
import scala.collection.mutable.ListBuffer
import scala.concurrent.duration.{Duration, FiniteDuration}
import scala.concurrent.{ExecutionContext, Future, Promise}

import core.*

/** A live simulator over any [[Engine]]: a thread-safe [[Sim]] running a deterministic simulation, paced against the
  * wall clock.
  *
  * Owns the concurrent machinery (inbox, paced loop, published state, notifier) around a single-threaded [[Engine]];
  * [[RefSim]] runs it over the gate-level engine.
  *
  * A compiled backend reuses all of this by supplying its own `Engine`; the reference gate-level simulator is just
  * `LiveSim(() => GateEngine(GateProcessor.setup(circuit, conf)), ticksPerSecond)` (see [[RefSim]]).
  *
  * Threading model:
  *
  *   - The engine is confined to the simulation thread. The `newEngine` factory is invoked once, on the constructing
  *     thread; every later `Engine` call — drives, `runTo`, `watch`, device attach and detach — happens on the
  *     simulation thread. Engine implementations need no internal synchronization.
  *   - The published state is an `AtomicReference[EngineState]`. After each pacing quantum (and after applying a polled
  *     inbox entry) the simulation thread publishes an immutable snapshot; that volatile write is the happens-before
  *     edge that makes the snapshot safely visible to reader threads. A reader always sees a complete, consistent
  *     engine state, never a half-advanced one.
  *   - Drives are queued, `get` reads the last published state without locking, and observer callbacks run on a
  *     separate single-threaded notifier. All threads are daemon threads.
  *
  * Its guarantees:
  *
  *   - [[set]]/[[unset]] drive ports from any thread; drives are queued together with their offer time and applied by
  *     the simulation thread at the sim tick corresponding to that time, so a wall-clock separation between two drives
  *     is preserved in sim time even if the simulation thread was starved in between, up to `maxCatchUp` of starvation.
  *     A drive is never applied in the past: a stale offer time falls back to the current tick.
  *   - [[subscribe]]/[[watch]] observe effective-value changes; each change is delivered exactly once, in simulation
  *     order.
  *   - [[attach]] hot-plugs a [[Device]]: attach and detach are queued with their offer time like drives, so they take
  *     effect at the matching simulated instant while running and at the current instant while stopped.
  *   - [[start]] runs the simulation paced at `ticksPerSecond` simulation ticks per second of wall-clock time; [[stop]]
  *     halts it. With the default [[FaultPolicy.Halt]] the loop also stops on the first engine fault, completing
  *     [[failure]]; with [[FaultPolicy.Continue]] it runs until `stop` is called.
  *   - Bounded catch-up: if the simulation falls more than `maxCatchUp` of wall time behind — a stall (GC, debugger,
  *     laptop sleep) or an engine slower than real time — the pacing anchor is rebased onto the current tick and time,
  *     dropping the debt. The simulation resumes at the configured rate instead of fast-forwarding.
  *
  * Host-side pacing diagnostics ([[achievedTicksPerSecond]], [[lagMs]], [[rebaseCount]]) live on this class, not on
  * [[Sim]]: peripherals must not observe simulator speed.
  *
  * Peripherals interact only through the [[Sim]] interface: they see ports, never ticks — if the simulation lags behind
  * the wall clock, peripherals lag in kind, exactly like real hardware.
  *
  * @param newEngine
  *   builds the simulation engine; invoked once, at construction
  * @param ticksPerSecond
  *   simulation ticks per wall-clock second while running; real-time pacing is `ticksPerSecond = 1_000_000_000` (1 tick =
  *   1 ns)
  * @param onFault
  *   what to do when the engine reports a fault: [[FaultPolicy.Halt]] (the default) stops the simulation loop on the
  *   first fault, [[FaultPolicy.Continue]] keeps simulating and only notifies [[faults]] subscribers
  * @param maxCatchUp
  *   how far behind the wall clock the simulation may fall before the pacing anchor is rebased, dropping the
  *   accumulated debt; must be positive
  */
class LiveSim(
    newEngine: () => Engine,
    ticksPerSecond: Long = 1000,
    onFault: FaultPolicy = FaultPolicy.Halt,
    maxCatchUp: FiniteDuration = FiniteDuration(100, TimeUnit.MILLISECONDS),
    // Test seam: the clock the paced loop and drive offer-stamps are measured against. Production uses the wall clock.
    nanoTime: () => Long = System.nanoTime
) extends Sim {
  require(ticksPerSecond > 0, "ticksPerSecond must be positive")
  require(maxCatchUp > Duration.Zero, "maxCatchUp must be positive")

  private val maxCatchUpMs = maxCatchUp.toUnit(TimeUnit.MILLISECONDS)

  private type Action = Engine => Unit

  /** An inbox entry: the action plus the wall-clock instant it was offered. Drives and device attach/detach carry their
    * offer time so they can be applied at the corresponding sim tick; entries with no timing meaning (the stop wake-up,
    * observer installs) carry `None` and apply at the current tick.
    */
  private case class InboxEntry(action: Action, offerNanos: Option[Long])

  // The engine itself, touched only by the simulation thread. Readers never see it: they read the immutable snapshots
  // published below.
  private val engine: Engine = newEngine()
  private val published = new AtomicReference[EngineState](engine.snapshot)
  private val inbox = new LinkedBlockingQueue[InboxEntry]()
  private val running = new AtomicBoolean(false)
  private val generation = new AtomicLong(0)

  // written by the simulation thread, read from any thread
  @volatile private var achievedTicksPerSecondValue = 0.0
  @volatile private var lagMsValue = 0.0
  private val rebaseCountValue = new AtomicLong(0)

  /** The thread running the paced loop, recorded when the loop starts. Device callbacks run on it, so it identifies
    * calls that must not come from a device callback.
    */
  @volatile private var simThread: Thread = null

  // How long the paced loop sleeps between quanta when it is ahead of the
  // wall clock. Short enough to pick up drives promptly.
  private val QuantumMillis = 5

  private val observedPorts = TrieMap.empty[Port, Unit]
  private val lastNotified = TrieMap.empty[Port, Option[Boolean]]
  private val subscribers = TrieMap.empty[Port, CopyOnWriteArrayList[Subscriber]]
  private val faultSubscribers = new CopyOnWriteArrayList[Fault => Unit]()
  private val failurePromise = Promise[Fault]()

  /** How many of the engine's recorded faults have been forwarded to subscribers. The engine only ever appends, so a
    * count is enough to pick out the fresh ones. Touched only by the simulation thread.
    */
  private var engineFaultsSeen = 0

  private def daemonThreads(name: String): ThreadFactory =
    (r: Runnable) => {
      val t = new Thread(r, name)
      t.setDaemon(true)
      t
    }

  private val simEc: ExecutionContext =
    ExecutionContext.fromExecutor(Executors.newSingleThreadExecutor(daemonThreads("refsim-loop")))
  private val notifierEc: ExecutionContext =
    ExecutionContext.fromExecutor(Executors.newSingleThreadExecutor(daemonThreads("refsim-notifier")))

  // --- lifecycle ---

  /** Start the paced simulation loop. Throws IllegalStateException if already running, or if called from a device
    * callback.
    */
  def start(): Unit = {
    checkNotFromDeviceCallback("start")
    if (running.compareAndSet(false, true)) {
      val gen = generation.incrementAndGet()
      Future {
        try realtimeLoop(gen)
        finally if (generation.get() == gen) running.set(false)
      }(simEc).failed.foreach(_.printStackTrace())(ExecutionContext.parasitic)
    } else throw new IllegalStateException("LiveSim is already running")
  }

  /** Ask the paced loop to stop. Safe to call when not running. Throws IllegalStateException if called from a device
    * callback.
    */
  def stop(): Unit = {
    checkNotFromDeviceCallback("stop")
    running.set(false)
    inbox.offer(InboxEntry(_ => (), None)) // wake the loop if it is sleeping in poll
  }

  /** Device callbacks run on the simulation thread, the only thread user code runs on there, so a `start`/`stop` from
    * that thread is a device callback controlling the loop it runs in.
    */
  private def checkNotFromDeviceCallback(op: String): Unit =
    if (Thread.currentThread() eq simThread)
      throw new IllegalStateException(s"LiveSim.$op must not be called from a device callback")

  def isRunning: Boolean = running.get()

  // --- drives: callable from any thread ---

  /** Drive the port; the drive is queued with its offer time and applied by the simulation thread at the corresponding
    * sim tick when the inbox is next drained.
    */
  def set(port: Port, value: Option[Boolean]): Unit =
    inbox.offer(InboxEntry(_.set(port, value), Some(nanoTime())))

  /** Drive every port of the bus. All drives share one offer time and are applied together by the simulation thread at
    * the corresponding sim tick when the inbox is next drained.
    */
  def set(bus: Ports, values: Seq[Boolean]): Unit =
    inbox.offer(InboxEntry(_.set(bus, values), Some(nanoTime())))

  // --- reads ---

  /** The port's effective value in the last published state. */
  def get(port: Port): Option[Boolean] = published.get().get(port)

  def get(bus: Ports): Vector[Option[Boolean]] = published.get().get(bus)

  // --- observation ---

  /** Run `callback` on every effective-value change of the port. Callbacks run sequentially on the notifier thread, in
    * simulation order. A callback must return quickly and must not throw (exceptions are printed and ignored). It may
    * drive inputs with [[set]]/[[unset]], but must not call [[start]] or [[stop]], which control the run loop.
    */
  def watch(port: Port)(callback: PortUpdate => Unit): AutoCloseable = {
    // Register before requesting observation: the install action (and its catch-up) runs after the request is
    // offered, so a notification can never be dispatched before the new subscriber is present to receive it.
    val sub = new CallbackSubscriber(callback)
    subscribers.getOrElseUpdate(port, new CopyOnWriteArrayList[Subscriber]()).add(sub)
    ensureObserved(port)
    () => unsubscribe(port, sub)
  }

  /** Subscribe to effective-value changes of the port. Each change is delivered exactly once, in simulation order. Poll
    * the returned subscription from any thread.
    */
  def subscribe(port: Port): PollSubscription = {
    // Register before requesting observation: see watch.
    val queue = new LinkedBlockingQueue[PortUpdate]()
    val sub = new PollSubscriber(queue)
    subscribers.getOrElseUpdate(port, new CopyOnWriteArrayList[Subscriber]()).add(sub)
    ensureObserved(port)
    new PollSubscription(port, queue, () => unsubscribe(port, sub))
  }

  // --- devices ---

  /** Attach a [[Device]], hot-plug style: the attach is queued with its offer time like a drive and applied by the
    * simulation thread at the corresponding sim tick, so `onAttach` runs at that instant and reads the current levels.
    * While stopped the stamp predates the next run's pacing anchor and the attach applies at the current tick — at
    * power-on before the first [[start]], at tick 0. Attaching an already-attached device is a no-op, and the handle it
    * returns detaches nothing: only the handle that created an attachment removes it.
    */
  def attach(device: Device): DeviceHandle = {
    val handle = new LiveDeviceHandle
    inbox.offer(InboxEntry(e => handle.attachTo(e, device), Some(nanoTime())))
    handle
  }

  /** A [[DeviceHandle]] over the inbox: detach is queued with its offer time like a drive. Only the first `detach`
    * queues anything, and it forwards to the engine handle for the attachment this attach created — inert when the
    * device was already attached — so no handle can detach an attachment it did not create.
    */
  private final class LiveDeviceHandle extends DeviceHandle {
    private val detached = new AtomicBoolean(false)

    /** The engine's handle, set on the simulation thread when the attach entry applies. The detach entry is queued
      * after the attach entry, so it is set by the time detach applies, on the same thread.
      */
    private var engineHandle: DeviceHandle = null

    /** Apply the attach on the simulation thread, keeping the engine's handle for the detach entry. */
    def attachTo(engine: Engine, device: Device): Unit =
      engineHandle = engine.attach(device)

    def detach(): Unit =
      if (detached.compareAndSet(false, true))
        inbox.offer(InboxEntry(_ => engineHandle.detach(), Some(nanoTime())))
  }

  /** Subscribe to structured faults reported by the simulation engine. Callbacks run sequentially on the notifier
    * thread, in recording order; a callback must return quickly and must not throw (exceptions are reported and
    * ignored).
    */
  def faults(callback: Fault => Unit): AutoCloseable = {
    faultSubscribers.add(callback)
    () => faultSubscribers.remove(callback)
  }

  /** A future completing with the first halting fault. With [[FaultPolicy.Halt]] (the default) the simulation stops on
    * the first fault and this completes with it; with [[FaultPolicy.Continue]] faults never halt the simulation, so
    * this never completes.
    */
  def failure: Future[Fault] = failurePromise.future

  private def ensureObserved(port: Port): Unit =
    if (observedPorts.putIfAbsent(port, ()).isEmpty)
      inbox.offer(
        InboxEntry(
          e => {
            val current = e.get(port)
            // Catch-up: the port's last change may have been processed before this first observer was installed, in
            // which case no callback would ever report it — yet it is already visible in the published state. Report the
            // current value if it was never dispatched, so every effective-value change is delivered exactly once even
            // when it predates the first watcher. This closes the observer-installation race: with the catch-up, a change
            // is either reported here (processed before install) or by the observer below (processed after install).
            if (current.isDefined && lastNotified.get(port) != Some(current))
              pendingNotifications += PortUpdate(port, current)
            e.watch(port)(v => pendingNotifications += PortUpdate(port, v))
          },
          None
        )
      )

  /** Port changes observed during the current pacing quantum, in simulation order. Buffered on the simulation thread
    * and dispatched only after the new state is published, so an observer that reads back through [[get]] always sees
    * the change it is being notified about — never the previous state.
    */
  private val pendingNotifications = ListBuffer.empty[PortUpdate]

  /** Dispatch the quantum's buffered notifications, in order. Runs on the simulation thread, after publishing. */
  private def dispatchNotifications(): Unit = {
    val updates = pendingNotifications.toList
    pendingNotifications.clear()
    updates.foreach(dispatch)
  }

  /** Deduplicate the processor's observer reports down to exactly one notification per effective-value change, then fan
    * out to subscribers. Runs on the simulation thread; only touches concurrent structures.
    */
  private def dispatch(u: PortUpdate): Unit =
    if (lastNotified.get(u.port) != Some(u.value)) {
      lastNotified.put(u.port, u.value)
      subscribers.get(u.port).foreach(_.forEach(_.deliver(u)))
    }

  private def unsubscribe(port: Port, sub: Subscriber): Unit =
    subscribers.get(port).foreach(_.remove(sub))

  // --- pacing diagnostics ---

  /** Achieved simulation ticks per wall-clock second, as an exponentially weighted moving average over ~1 second. */
  def achievedTicksPerSecond: Double = achievedTicksPerSecondValue

  /** How far the simulation currently lags behind the wall clock, in milliseconds, measured after each pacing quantum's
    * advance: ~zero when keeping up. When the lag grows past [[maxCatchUp]] the pacing anchor is rebased, dropping the
    * debt.
    */
  def lagMs: Double = lagMsValue

  /** How many times the pacing anchor was rebased since construction (see [[maxCatchUp]]). */
  def rebaseCount: Long = rebaseCountValue.get()

  // --- paced loop ---

  private final class PacingAnchor(var tick: Long, var nanos: Long) {
    def lagMs(now: Long): Double = (now - nanos) / 1e6 - (engine.tick - tick) * 1000.0 / ticksPerSecond
    def tickAt(now: Long): Long = tick + saturatingTicks(now - nanos, ticksPerSecond)
    def rebase(now: Long): Unit = { tick = engine.tick; nanos = now }
  }

  private def realtimeLoop(gen: Long): Unit = {
    simThread = Thread.currentThread()
    val anchor = new PacingAnchor(engine.tick, nanoTime())
    var prevNanos = anchor.nanos
    var prevTick = anchor.tick
    var haveRateSample = false
    while (running.get() && generation.get() == gen) {
      val now = nanoTime()
      // one poll quantum of debt is the steady state, so only debt beyond it counts against maxCatchUp
      if (anchor.lagMs(now) > maxCatchUpMs + QuantumMillis) {
        anchor.rebase(now)
        rebaseCountValue.incrementAndGet()
      }
      drain(anchor)
      engine.runTo(anchor.tickAt(now))
      pollEngineFaults()
      // Lag after advancing to the deadline: ~zero when keeping up, however small maxCatchUp is. The max guards
      // float noise and stamped drives landing past the deadline.
      lagMsValue = math.max(0.0, anchor.lagMs(nanoTime()))
      // Pacing diagnostics, simulation thread only.
      val dtNanos = now - prevNanos
      val dTicks = engine.tick - prevTick
      if (dtNanos > 0) {
        val instant = dTicks.toDouble / dtNanos * 1000000000.0
        val alpha = math.min(1.0, dtNanos / 1000000000.0) // ~1 s EWMA window
        achievedTicksPerSecondValue =
          if (haveRateSample) achievedTicksPerSecondValue + alpha * (instant - achievedTicksPerSecondValue)
          else instant
        haveRateSample = true
      }
      prevNanos = now
      prevTick = engine.tick
      published.set(engine.snapshot)
      dispatchNotifications()
      try {
        val entry = inbox.poll(QuantumMillis, TimeUnit.MILLISECONDS)
        if (entry != null) {
          applyEntry(entry, anchor)
          pollEngineFaults()
          published.set(engine.snapshot)
        }
      } catch {
        case _: InterruptedException => running.set(false)
      }
    }
  }

  /** Forward newly recorded engine faults to [[faults]] subscribers, in recording order. With [[FaultPolicy.Halt]] (the
    * default) the first fault also stops the simulation loop and completes [[failure]]. Runs on the simulation thread,
    * after the engine has advanced.
    */
  private def pollEngineFaults(): Unit = {
    val fresh = engine.faults.drop(engineFaultsSeen)
    if (fresh.nonEmpty) {
      engineFaultsSeen += fresh.size
      fresh.foreach(dispatchFault)
      if (onFault == FaultPolicy.Halt) {
        failurePromise.trySuccess(fresh.head)
        running.set(false)
      }
    }
  }

  /** Deliver one fault to every subscriber, on the notifier thread. A throwing callback is reported and ignored, like
    * watch callbacks. Runs on the simulation thread; only touches concurrent structures.
    */
  private def dispatchFault(f: Fault): Unit =
    faultSubscribers.forEach { cb =>
      Future {
        try cb(f)
        catch { case e: Exception => e.printStackTrace() }
      }(notifierEc)
      ()
    }

  private def drain(anchor: PacingAnchor): Unit = {
    var entry = inbox.poll()
    while (entry != null) {
      applyEntry(entry, anchor)
      entry = inbox.poll()
    }
  }

  /** Apply one inbox entry. A stamped drive is advanced to its offer tick first — the sim time corresponding to the
    * wall-clock instant it was offered — so drives land in sim time when they were driven in wall-clock time, even if
    * the simulation thread was starved while they queued. The `max` keeps the engine from ever moving backwards: a
    * stale stamp (an offer predating the pacing anchor — including one predating a rebase of the anchor — or a
    * nanosecond race where the loop iterated between the `set` call and the enqueue) falls back to applying at the
    * current tick, exactly the case where the simulation is not starved anyway. Unstamped entries apply at the current
    * tick.
    */
  private def applyEntry(entry: InboxEntry, anchor: PacingAnchor): Unit = {
    entry.offerNanos match {
      case Some(nanos) =>
        val stampTick = anchor.tickAt(nanos)
        if (stampTick > engine.tick) engine.runTo(stampTick)
      case None => ()
    }
    entry.action(engine)
  }

  private def saturatingTicks(elapsedNanos: Long, ticksPerSecond: Long): Long = {
    val elapsedSeconds = elapsedNanos / 1000000000L
    if (elapsedSeconds > (Long.MaxValue - 1) / ticksPerSecond) Long.MaxValue
    else
      elapsedSeconds * ticksPerSecond +
        (elapsedNanos % 1000000000L) * ticksPerSecond / 1000000000L
  }

  // --- internals ---

  private sealed trait Subscriber {
    def deliver(u: PortUpdate): Unit
  }

  private final class PollSubscriber(queue: LinkedBlockingQueue[PortUpdate]) extends Subscriber {
    def deliver(u: PortUpdate): Unit = {
      queue.offer(u)
      ()
    }
  }

  private final class CallbackSubscriber(callback: PortUpdate => Unit) extends Subscriber {
    def deliver(u: PortUpdate): Unit = {
      Future {
        try callback(u)
        catch { case e: Exception => e.printStackTrace() }
      }(notifierEc)
      ()
    }
  }
}
