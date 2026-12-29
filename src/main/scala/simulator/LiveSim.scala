package simulator

import java.util.concurrent.atomic.{AtomicBoolean, AtomicLong, AtomicReference}
import java.util.concurrent.{CopyOnWriteArrayList, Executors, LinkedBlockingQueue, ThreadFactory, TimeUnit}

import scala.collection.concurrent.TrieMap
import scala.collection.mutable.ListBuffer
import scala.concurrent.duration.*
import scala.concurrent.{ExecutionContext, Future, Promise}

import core.*

/** A live simulator over any [[Engine]]: a thread-safe [[Sim]] running a deterministic simulation, paced against the
  * wall clock.
  *
  * Owns the concurrent machinery (inbox, paced loop, published state, notifier) around a single-threaded [[Engine]];
  * [[RefSim]] runs it over the gate-level engine.
  *
  * A compiled backend reuses all of this by supplying its own `Engine`; the reference gate-level simulator is just
  * `LiveSim(() => GateEngine(GateProcessor.setup(circuit, conf)), pacing)` (see [[RefSim]]).
  *
  * Threading model:
  *
  *   - The engine is confined to the simulation thread. The `newEngine` factory is invoked once, on the constructing
  *     thread; every later state-changing `Engine` call — drives, `runTo`, `watch`, device attach and detach — happens
  *     on the simulation thread. The observability surface ([[pins]] and the strict-mode check behind
  *     [[set]]/[[get]]/[[watch]]/[[subscribe]]) is read on the caller's thread; [[Engine]] requires those queries to be
  *     pure and safe from any thread. Engine implementations need no other internal synchronization.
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
  *     the simulation thread at the simulated instant corresponding to that time, so a wall-clock separation between
  *     two drives is preserved in simulated time even if the simulation thread was starved in between, up to
  *     `maxCatchUp` of starvation. A drive is never applied in the past: a stale offer time falls back to the current
  *     instant.
  *   - [[subscribe]]/[[watch]] observe effective-value changes; each change is delivered exactly once, in simulation
  *     order.
  *   - [[attach]] hot-plugs a [[Device]] (see [[Sim.attach]]).
  *   - [[start]] runs the simulation at `pacing` — simulated time per wall-clock time; [[stop]] halts it. With the
  *     default [[FaultPolicy.Halt]] the loop also stops on the first engine fault, completing [[failure]]; with
  *     [[FaultPolicy.Continue]] it runs until `stop` is called.
  *   - Bounded catch-up: if the simulation falls more than `maxCatchUp` of wall time behind — a stall (GC, debugger,
  *     laptop sleep) or an engine slower than the pacing — the pacing anchor is rebased onto the current instant and
  *     time, dropping the debt. The simulation resumes at the configured pace instead of fast-forwarding.
  *
  * Host-side pacing diagnostics ([[achievedSpeed]], [[lag]], [[rebaseCount]]) live on this class, not on [[Sim]]:
  * peripherals must not observe simulator speed.
  *
  * Peripherals interact only through the [[Sim]] interface: they see ports, never simulated time — if the simulation
  * lags behind the wall clock, peripherals lag in kind, exactly like real hardware.
  *
  * @param newEngine
  *   builds the simulation engine; invoked once, at construction
  * @param pacing
  *   simulated time covered per wall-clock time while running; [[Pacing.RealTime]] is real time. The default covers 1
  *   us of simulated time per wall-clock second
  * @param onFault
  *   what to do when the engine reports a fault: [[FaultPolicy.Halt]] (the default) stops the simulation loop on the
  *   first fault, [[FaultPolicy.Continue]] keeps simulating and only notifies [[faults]] subscribers
  * @param maxCatchUp
  *   how far behind the wall clock the simulation may fall before the pacing anchor is rebased, dropping the
  *   accumulated debt; must be positive
  */
class LiveSim(
    newEngine: () => Engine,
    pacing: Pacing = Pacing(1.us, per = 1.second),
    onFault: FaultPolicy = FaultPolicy.Halt,
    maxCatchUp: FiniteDuration = 100.millis,
    // Test seam: the clock the paced loop and drive offer-stamps are measured against. Production uses the wall clock.
    nanoTime: () => Long = System.nanoTime
) extends Sim {
  require(maxCatchUp > Duration.Zero, "maxCatchUp must be positive")

  private type Action = Engine => Unit

  /** An inbox entry: the action plus the wall-clock instant it was offered. Drives and device attach/detach carry their
    * offer time so they can be applied at the corresponding simulated instant; entries with no timing meaning (the stop
    * wake-up, observer installs) carry `None` and apply at the current instant.
    */
  private case class InboxEntry(action: Action, offerNanos: Option[Long])

  // The engine itself. Its state is touched only by the simulation thread; host threads read only its observability
  // surface (pins/checkObservable), which Engine requires to be pure and thread-safe. Readers never see engine
  // state: they read the immutable snapshots published below.
  private val engine: Engine = newEngine()
  private val published = new AtomicReference[EngineState](engine.snapshot)
  private val inbox = new LinkedBlockingQueue[InboxEntry]()
  private val running = new AtomicBoolean(false)
  private val generation = new AtomicLong(0)

  // written by the simulation thread, read from any thread
  @volatile private var achievedSpeedValue = 0.0
  @volatile private var lagValue: FiniteDuration = Duration.Zero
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
  // Touched only by the simulation thread, in a bus watcher's join entry.
  private val observedBuses = scala.collection.mutable.Set.empty[Ports]
  private val busSubscribers = TrieMap.empty[Ports, CopyOnWriteArrayList[BusSubscriber]]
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

  def pins: Vector[Pin] = engine.pins

  // --- drives: callable from any thread ---

  /** Drive the port; the drive is queued with its offer time and applied by the simulation thread at the corresponding
    * simulated instant when the inbox is next drained.
    */
  def set(port: Port, value: Option[Boolean]): Unit = {
    engine.checkObservable(port)
    inbox.offer(InboxEntry(_.set(port, value), Some(nanoTime())))
  }

  /** Drive every port of the bus. All drives share one offer time and are applied together by the simulation thread at
    * the corresponding simulated instant when the inbox is next drained.
    */
  def set(bus: Ports, values: Seq[Boolean]): Unit = {
    bus.foreach(engine.checkObservable)
    inbox.offer(InboxEntry(_.set(bus, values), Some(nanoTime())))
  }

  /** Release every bit of the bus; queued with its offer time and applied together by the simulation thread at the
    * corresponding simulated instant when the inbox is next drained.
    */
  def releaseBits(bus: Ports): Unit = {
    PackedBus.requireWidth(bus)
    bus.foreach(engine.checkObservable)
    inbox.offer(InboxEntry(_.releaseBits(bus), Some(nanoTime())))
  }

  // --- reads ---

  /** The port's effective value in the last published state. */
  def get(port: Port): Option[Boolean] = {
    engine.checkObservable(port)
    published.get().get(port)
  }

  def get(bus: Ports): Vector[Option[Boolean]] = {
    bus.foreach(engine.checkObservable)
    published.get().get(bus)
  }

  /** The bus's packed value in the last published state. */
  override def readBits(bus: Ports): Long = {
    bus.foreach(engine.checkObservable)
    published.get().readBits(bus)
  }

  /** The bus's undefined mask in the last published state. */
  override def undefinedMask(bus: Ports): Long = {
    bus.foreach(engine.checkObservable)
    published.get().undefinedMask(bus)
  }

  // --- observation ---

  /** Run `callback` on every effective-value change of the port. Callbacks run sequentially on the notifier thread, in
    * simulation order. A callback must return quickly and must not throw (exceptions are printed and ignored). It may
    * drive inputs with [[set]]/[[unset]], but must not call [[start]] or [[stop]], which control the run loop.
    */
  def watch(port: Port)(callback: PortUpdate => Unit): AutoCloseable = {
    engine.checkObservable(port)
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
    engine.checkObservable(port)
    // Register before requesting observation: see watch.
    val queue = new LinkedBlockingQueue[PortUpdate]()
    val sub = new PollSubscriber(queue)
    subscribers.getOrElseUpdate(port, new CopyOnWriteArrayList[Subscriber]()).add(sub)
    ensureObserved(port)
    new PollSubscription(port, queue, () => unsubscribe(port, sub))
  }

  /** Run `callback` once per simulated instant in which the bus's packed value or undefined mask changes; the bus's
    * current packed value is reported to every new watcher first. Callbacks run sequentially on the notifier thread, in
    * simulation order.
    */
  def watch(bus: Ports)(callback: BusUpdate => Unit): AutoCloseable = {
    PackedBus.requireWidth(bus)
    bus.foreach(engine.checkObservable)
    val sub = new BusSubscriber(callback)
    // The join entry installs the engine watch (for the first watcher of the bus) and reads the initial value in one
    // step on the simulation thread, so no change can slip between the two; the callback itself is subscribed only
    // when the join is dispatched (see BusJoin).
    inbox.offer(
      InboxEntry(
        e => {
          if (observedBuses.add(bus)) e.watch(bus)(u => pendingNotifications += u)
          pendingNotifications += BusJoin(sub, BusUpdate(bus, e.readBits(bus), e.undefinedMask(bus)))
        },
        None
      )
    )
    () => unsubscribeBus(bus, sub)
  }

  // --- devices ---

  /** Attach a [[Device]]; see [[Sim.attach]]. */
  def attach(device: Device): DeviceHandle = {
    val handle = new LiveDeviceHandle
    inbox.offer(InboxEntry(e => handle.attachTo(e, device), Some(nanoTime())))
    handle
  }

  /** A [[DeviceHandle]] holding the engine handle its queued attach created, if any. */
  private final class LiveDeviceHandle extends DeviceHandle {
    private val detached = new AtomicBoolean(false)

    /** The engine's handle, set on the simulation thread when the attach entry applies; `None` until then, and after a
      * rejected attach, whose detach is a no-op. The detach entry is queued after the attach entry, so it reads this
      * after the attach applied, on the same thread.
      */
    private var engineHandle: Option[DeviceHandle] = None

    /** Apply the attach on the simulation thread, keeping the engine's handle for the detach entry. A device touching a
      * non-pin port during `onAttach` is rejected by the engine with a pin violation; the attach was queued, so the
      * rejection is reported as a device failure fault instead of thrown to the caller, and the device is not attached.
      */
    def attachTo(engine: Engine, device: Device): Unit =
      try engineHandle = Some(engine.attach(device))
      catch {
        case e: PinViolation =>
          // Faults the engine recorded before this rejection are delivered first, so subscribers see recording order
          // and `failure` completes with the first halting fault.
          pollEngineFaults()
          reportFaults(Seq(Fault.DeviceFailure(device.toString, e)))
      }

    def detach(): Unit =
      if (detached.compareAndSet(false, true))
        inbox.offer(InboxEntry(_ => engineHandle.foreach(_.detach()), Some(nanoTime())))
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

  /** A new bus watcher's join, at its place in the notification sequence: dispatching it subscribes the watcher and
    * reports the bus's value as read when the join entry applied. Changes before it in the sequence go out before the
    * watcher is subscribed, changes after it go to the watcher too, so its reports stay in simulation order.
    */
  private case class BusJoin(subscriber: BusSubscriber, update: BusUpdate)

  /** Port and bus changes and bus joins observed during the current pacing quantum, in simulation order. Buffered on
    * the simulation thread and dispatched only after the new state is published, so an observer that reads back through
    * [[get]] always sees the change it is being notified about — never the previous state.
    */
  private val pendingNotifications = ListBuffer.empty[PortUpdate | BusUpdate | BusJoin]

  /** Dispatch the quantum's buffered notifications, in order. Runs on the simulation thread, after publishing. */
  private def dispatchNotifications(): Unit = {
    val updates = pendingNotifications.toList
    pendingNotifications.clear()
    updates.foreach(dispatch)
  }

  /** Deduplicate the processor's port observer reports down to exactly one notification per effective-value change,
    * then fan out to subscribers. Bus updates need no deduplication: the engine watch fires only on a net change, so
    * consecutive updates of a bus always differ. Runs on the simulation thread; only touches concurrent structures.
    */
  private def dispatch(u: PortUpdate | BusUpdate | BusJoin): Unit = u match {
    case u: PortUpdate =>
      if (lastNotified.get(u.port) != Some(u.value)) {
        lastNotified.put(u.port, u.value)
        subscribers.get(u.port).foreach(_.forEach(_.deliver(u)))
      }
    case u: BusUpdate =>
      busSubscribers.get(u.bus).foreach(_.forEach(sub => deliverBus(sub.callback, u)))
    case BusJoin(sub, update) =>
      sub.synchronized {
        if (!sub.closed) {
          busSubscribers.getOrElseUpdate(update.bus, new CopyOnWriteArrayList[BusSubscriber]()).add(sub)
          deliverBus(sub.callback, update)
        }
      }
  }

  private def deliverBus(callback: BusUpdate => Unit, u: BusUpdate): Unit = {
    Future {
      try callback(u)
      catch { case e: Exception => e.printStackTrace() }
    }(notifierEc)
    ()
  }

  private def unsubscribe(port: Port, sub: Subscriber): Unit =
    subscribers.get(port).foreach(_.remove(sub))

  private def unsubscribeBus(bus: Ports, sub: BusSubscriber): Unit =
    sub.synchronized {
      // Closing before the join dispatches prevents the subscription; the flag and the removal are atomic against
      // dispatching the join, which holds the same lock.
      sub.closed = true
      busSubscribers.get(bus).foreach(_.remove(sub))
    }

  // --- pacing diagnostics ---

  /** Achieved speed relative to real time (1.0 is real time), as an exponentially weighted moving average over ~1
    * second.
    */
  def achievedSpeed: Double = achievedSpeedValue

  /** How far the simulation currently lags behind the wall clock, measured after each pacing quantum's advance: ~zero
    * when keeping up. When the lag grows past [[maxCatchUp]] the pacing anchor is rebased, dropping the debt.
    */
  def lag: FiniteDuration = lagValue

  /** How many times the pacing anchor was rebased since construction (see [[maxCatchUp]]). */
  def rebaseCount: Long = rebaseCountValue.get()

  // --- paced loop ---

  private final class PacingAnchor(var at: SimTime, var nanos: Long) {

    /** Wall-clock debt: elapsed wall time minus the wall time the simulated advance since the anchor should have taken
      * at this pacing.
      */
    def lag(now: Long): FiniteDuration =
      FiniteDuration(now - nanos, NANOSECONDS) - pacing.wallTime(engine.now - at)

    def timeAt(now: Long): SimTime = at + pacing.simTime(FiniteDuration(now - nanos, NANOSECONDS))

    def rebase(now: Long): Unit = { at = engine.now; nanos = now }
  }

  private def realtimeLoop(gen: Long): Unit = {
    simThread = Thread.currentThread()
    val anchor = new PacingAnchor(engine.now, nanoTime())
    var prevNanos = anchor.nanos
    var prevAt = anchor.at
    var haveRateSample = false
    while (running.get() && generation.get() == gen) {
      val now = nanoTime()
      // one poll quantum of debt is the steady state, so only debt beyond it counts against maxCatchUp
      if (anchor.lag(now) - QuantumMillis.millis > maxCatchUp) {
        anchor.rebase(now)
        rebaseCountValue.incrementAndGet()
      }
      drain(anchor)
      engine.runTo(anchor.timeAt(now))
      pollEngineFaults()
      // Lag after advancing to the deadline: ~zero when keeping up, however small maxCatchUp is. The max guards
      // rounding and stamped drives landing past the deadline.
      val lagNow = anchor.lag(nanoTime())
      lagValue = lagNow.max(Duration.Zero)
      // Pacing diagnostics, simulation thread only.
      val dtNanos = now - prevNanos
      val dSim = engine.now - prevAt
      if (dtNanos > 0) {
        val instant = Pacing.RealTime.wallTime(dSim).toNanos.toDouble / dtNanos
        val alpha = math.min(1.0, FiniteDuration(dtNanos, NANOSECONDS).toUnit(SECONDS)) // ~1 s EWMA window
        achievedSpeedValue =
          if (haveRateSample) achievedSpeedValue + alpha * (instant - achievedSpeedValue)
          else instant
        haveRateSample = true
      }
      prevNanos = now
      prevAt = engine.now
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

  /** Forward newly recorded engine faults to [[faults]] subscribers, in recording order. Runs on the simulation thread.
    */
  private def pollEngineFaults(): Unit = {
    val fresh = engine.faults.drop(engineFaultsSeen)
    if (fresh.nonEmpty) {
      engineFaultsSeen += fresh.size
      reportFaults(fresh)
    }
  }

  /** Deliver faults to [[faults]] subscribers in the order given and apply the halt policy: with [[FaultPolicy.Halt]]
    * (the default) the first fault stops the simulation loop and completes [[failure]]. Runs on the simulation thread.
    */
  private def reportFaults(faults: Seq[Fault]): Unit = {
    faults.foreach(dispatchFault)
    if (onFault == FaultPolicy.Halt) {
      failurePromise.trySuccess(faults.head)
      running.set(false)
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

  /** Apply one inbox entry. A stamped drive is advanced to its offer instant first — the simulated time corresponding
    * to the wall-clock instant it was offered — so drives land in simulated time when they were driven in wall-clock
    * time, even if the simulation thread was starved while they queued. The comparison keeps the engine from ever
    * moving backwards: a stale stamp (an offer predating the pacing anchor — including one predating a rebase of the
    * anchor — or a nanosecond race where the loop iterated between the `set` call and the enqueue) falls back to
    * applying at the current instant, exactly the case where the simulation is not starved anyway. Unstamped entries
    * apply at the current instant.
    */
  private def applyEntry(entry: InboxEntry, anchor: PacingAnchor): Unit = {
    entry.offerNanos match {
      case Some(nanos) =>
        val stamp = anchor.timeAt(nanos)
        if (stamp > engine.now) engine.runTo(stamp)
      case None => ()
    }
    entry.action(engine)
  }

  // --- internals ---

  /** One bus watcher registration. `closed` is guarded by this subscriber's lock, shared with dispatching its join. */
  private final class BusSubscriber(val callback: BusUpdate => Unit) {
    var closed = false
  }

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
