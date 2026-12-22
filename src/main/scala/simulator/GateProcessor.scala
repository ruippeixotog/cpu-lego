package simulator

import scala.annotation.tailrec
import scala.collection.immutable.TreeMap
import scala.compiletime.uninitialized
import scala.util.control.NonFatal

import core.*

import GateProcessor.Event.*

object GateProcessor {

  enum Event {
    case PortChange(port: Port, value: Option[Boolean])
    case DeviceDrive(ctx: DeviceContextImpl, port: Port, value: Option[Boolean])
    case PortGroupDrive(group: PortGroup)
    case PortGroupCheck(group: PortGroup)
  }

  // Shared instances, so `get` allocates nothing for a port driven by devices.
  private val SomeTrue: Option[Boolean] = Some(true)
  private val SomeFalse: Option[Boolean] = Some(false)

  /** A bus-level watch registration: notify once per instant in which the bus's packed value or undefined mask changes.
    */
  private[simulator] final case class BusWatcher(bus: Ports, callback: BusUpdate => Unit)

  /** Build a GateProcessor for the circuit: install gate behavior and tie the High/Low constant ports. High/Low wiring
    * is an implementation detail of this engine, not a general simulator concern.
    *
    * @param portNames
    *   hierarchical port names used in fault reports; ports missing from the map fall back to an identity-based
    *   placeholder
    * @param probes
    *   internal ports to keep observable, by port or hierarchical name (a bus name declares every bit)
    * @param strict
    *   reject host access to non-pin, non-probe ports; without it any port may be accessed, for debugging. Devices may
    *   only attach to pins either way
    */
  def setup(
      c: Circuit,
      conf: Config,
      portNames: Map[Port, String],
      probes: Set[Port | String] = Set.empty[Port | String],
      strict: Boolean = false
  ): GateProcessor = {
    val observability = Observability(c, probes, strict)
    val p = GateProcessor(c, conf, portNames = portNames, observability = observability).set(High, true).set(Low, false)
    import p.conf._

    c.components.foldLeft(p) {

      case (p, NAND(in1, in2, out)) =>
        binaryOp(p, in1, in2, out, gateDelay) {
          case (Some(false), _) => Some(true)
          case (_, Some(false)) => Some(true)
          case (Some(true), Some(true)) => Some(false)
          case _ => None
        }

      case (p, Clock(halfPeriod, out, initialLevel)) =>
        p.setUnchecked(out, Some(initialLevel))
          .watchUnchecked(out)(s => s.setAfterUnchecked(halfPeriod, out, s.getUnchecked(out).map(!_)))

      case (p, Switch(in, out, enable)) =>
        binaryOp(p, enable, in, out, SimDuration.Zero) {
          case (Some(true), v) => v
          case _ => None
        }
    }
  }

  private def binaryOp(p: GateProcessor, port1: Port, port2: Port, out: Port, delay: SimDuration)(
      f: (Option[Boolean], Option[Boolean]) => Option[Boolean]
  ): GateProcessor = {

    def propagate(s: GateProcessor): GateProcessor =
      s.setAfterUnchecked(delay, out, f(s.getUnchecked(port1), s.getUnchecked(port2)))

    p.watchUnchecked(port1)(propagate).watchUnchecked(port2)(propagate)
  }

  inline def setup(root: Component): GateProcessor = setup(root, Nil)

  inline def setup(root: Component, extraWires: List[(Port, Port)]): GateProcessor = {
    val portNames = Index(root).ports.map { case (name, port) => port -> name }.toMap
    setup(Circuit(root, extraWires), Config.default, portNames)
  }

  inline def setupAndRun(root: Component, until: Option[SimTime] = None): GateProcessor =
    setup(root).run(until)
}

/** The functional gate-level simulation engine.
  *
  * A GateProcessor is an immutable, deterministic discrete-event simulation of a [[Circuit]]: every method returns a
  * new processor, time only moves forward through [[step]], [[runTo]] and [[run]], and nothing is shared between
  * threads. It is the reusable engine underneath live simulators (see [[Sim]]) and the workhorse of the test suite.
  *
  * Delays are [[SimDuration]]s and timestamps [[SimTime]]s.
  *
  * It is deliberately not a [[Sim]]: a Sim is a live, running simulation that peripherals interact with concurrently,
  * while a GateProcessor is a pure value that tests and simulators drive explicitly.
  *
  * Enforces the pins-and-probes contract; see [[Observability]].
  */
final case class GateProcessor(
    c: Circuit,
    conf: Config = Config.default,
    private val t: SimTime = SimTime.Zero,
    private val events: TreeMap[SimTime, Vector[GateProcessor.Event]] = TreeMap(),
    private val portValues: Map[Port, Option[Boolean]] = Map.empty,
    private val portObservers: Map[Port, List[GateProcessor => GateProcessor]] = Map.empty,
    private val groupValues: Map[Port, Option[Boolean]] = Map.empty,
    private val portNames: Map[Port, String] = Map.empty,
    /** The pins-and-probes contract this processor enforces. */
    val observability: Observability,
    /** Faults recorded while processing events, in recording order: contention, non-convergence, device failures.
      * Recorded instead of printed or thrown, so callers observe them explicitly.
      */
    val faults: Vector[Fault] = Vector.empty,
    /** Attached devices' contexts, in attach order. */
    val devices: Vector[DeviceContextImpl] = Vector.empty,
    /** Pins currently driven by devices, indexed by port: each driving device's context and its value, matched by
      * context identity, so equal devices remain distinct drivers. Ports no device drives are absent, so reading a port
      * stays a map lookup, and the per-port list iterates without allocating.
      */
    private val deviceDrives: Map[Port, List[(DeviceContextImpl, Boolean)]] = Map.empty,
    /** Bus-level watch registrations, in registration order. Empty unless a bus watch was registered, so the packed
      * comparison in [[step]] costs nothing for simulations that never watch a bus.
      */
    private val busWatchers: Vector[GateProcessor.BusWatcher] = Vector.empty
) extends EngineState {

  private def schedule(after: SimDuration, ev: GateProcessor.Event): GateProcessor =
    copy(events = events + ((t + after, events.getOrElse(t + after, Vector()) :+ ev)))

  /** The current simulated instant. */
  inline def now: SimTime = t

  /** The circuit's pins: the guaranteed observation, drive and attach surface. */
  def pins: Vector[Pin] = observability.pins

  def get(port: Port): Option[Boolean] = {
    observability.checkObservable(port)
    getUnchecked(port)
  }

  /** The port's effective value, without the strict-mode observability check: the engine's own machinery and device
    * contexts (which check pin access themselves) read through here. A port with drivers of its own reads them
    * (agreeing: that value; disagreeing: no defined value); only an undriven port reads its wire group. Allocates
    * nothing, so packed reads allocate nothing per bit.
    */
  private[simulator] def getUnchecked(port: Port): Option[Boolean] = {
    val drives = deviceDrives.getOrElse(port, Nil)
    if (drives.isEmpty) {
      val own = portValue(port)
      if (own.isDefined) own else groupValue(c.rootOf(port))
    } else {
      // A match, not `getOrElse`: its by-name default would capture `drives` in a closure per call.
      val first = portValue(port) match {
        case Some(value) => value
        case None => drives.head._2
      }
      var rest = drives
      while (rest.nonEmpty && rest.head._2 == first) rest = rest.tail
      if (rest.isEmpty) (if (first) GateProcessor.SomeTrue else GateProcessor.SomeFalse) else None
    }
  }

  /** The port's own driven value. `getOrElse` on the plain map allocates nothing per lookup, unlike a
    * `withDefaultValue` map's `apply`, so packed reads stay allocation-free per bit.
    */
  private def portValue(port: Port): Option[Boolean] = portValues.getOrElse(port, None)

  /** The wire group's resolved value, keyed by the group's root port. */
  private def groupValue(root: Port): Option[Boolean] = groupValues.getOrElse(root, None)

  inline def get(bus: Ports): Vector[Option[Boolean]] = bus.map(get)

  inline def isLow(port: Port): Boolean = get(port) == Some(false)
  inline def isHigh(port: Port): Boolean = get(port) == Some(true)

  def set(port: Port, newValue: Option[Boolean]): GateProcessor = {
    observability.checkObservable(port)
    setUnchecked(port, newValue)
  }

  /** Drive the port without the strict-mode observability check, for the engine's own machinery. */
  private[simulator] def setUnchecked(port: Port, newValue: Option[Boolean]): GateProcessor =
    schedule(SimDuration.Zero, PortChange(port, newValue))

  inline def set(port: Port, newValue: Boolean): GateProcessor = set(port, Some(newValue))
  inline def unset(port: Port): GateProcessor = set(port, None)
  inline def toggle(port: Port): GateProcessor = set(port, get(port).map(!_))

  def set(bus: Ports, newValue: Seq[Boolean]): GateProcessor =
    bus.zip(newValue).foldLeft(this) { case (sim1, (p, v)) => sim1.set(p, v) }

  /** Release every bit of the bus at the current instant, one release per pin. */
  def releaseBits(bus: Ports): GateProcessor = {
    PackedBus.requireWidth(bus)
    bus.foldLeft(this)((sim1, port) => sim1.unset(port))
  }

  def setAfter(after: SimDuration, port: Port, newValue: Option[Boolean]): GateProcessor = {
    observability.checkObservable(port)
    setAfterUnchecked(after, port, newValue)
  }

  /** Schedule a drive without the strict-mode observability check, for the engine's own machinery. */
  private[simulator] def setAfterUnchecked(after: SimDuration, port: Port, newValue: Option[Boolean]): GateProcessor =
    schedule(after, PortChange(port, newValue))

  inline def setAfter(after: SimDuration, port: Port, newValue: Boolean): GateProcessor =
    setAfter(after, port, Some(newValue))
  inline def unsetAfter(after: SimDuration, port: Port): GateProcessor = setAfter(after, port, None)
  inline def toggleAfter(after: SimDuration, port: Port): GateProcessor = setAfter(after, port, get(port).map(!_))

  def watch(port: Port)(callback: GateProcessor => GateProcessor): GateProcessor = {
    observability.checkObservable(port)
    watchUnchecked(port)(callback)
  }

  /** Watch without the strict-mode observability check, for the engine's own machinery. */
  private[simulator] def watchUnchecked(port: Port)(callback: GateProcessor => GateProcessor): GateProcessor =
    copy(portObservers = portObservers + ((port, callback :: portObservers.getOrElse(port, Nil))))

  /** Watch a bus's packed value: `callback` runs once per instant in which the packed value or undefined mask changes,
    * after every event of the instant and after the device callbacks, carrying the post-instant packed value and mask.
    * An instant whose net change is none does not fire.
    */
  def watch(bus: Ports)(callback: BusUpdate => Unit): GateProcessor = {
    PackedBus.requireWidth(bus)
    bus.foreach(observability.checkObservable)
    copy(busWatchers = busWatchers :+ GateProcessor.BusWatcher(bus, callback))
  }

  /** Process every event batch with timestamp <= `deadline`, in timestamp order. Batches with timestamp > `deadline`
    * are not processed.
    */
  def runTo(deadline: SimTime): GateProcessor = {
    var s: GateProcessor = this
    var next = s.step(Some(deadline))
    while (next.isDefined) {
      s = next.get
      next = s.step(Some(deadline))
    }
    s
  }

  @tailrec def run(until: Option[SimTime] = None): GateProcessor =
    step(until) match {
      case None => this
      case Some(next) => next.run(until)
    }

  /** Process every event batch at the smallest timestamp with pending events, including zero-delay events those batches
    * schedule at the same instant. If no events are scheduled, return unchanged.
    */
  def step(): GateProcessor = step(None).getOrElse(this)

  def step(until: Option[SimTime] = None): Option[GateProcessor] = {
    if (events.isEmpty) return None

    val t1 = events.head._1
    if (until.exists(t1 > _)) return None

    // Drain batches while events remain at t1: zero-delay events (Switch outputs) form further batches at the same
    // instant, and device callbacks run once, after all of them. Device drives have positive delay, so callbacks
    // cannot add events at t1.
    var post = copy(t = t1)
    while (post.events.headOption.exists(_._1 == t1)) {
      val evs = post.events.head._2
      val sortedEvs = evs.sortBy {
        case PortGroupDrive(_) => 1
        case PortChange(_, _) | DeviceDrive(_, _, _) => 2
        case PortGroupCheck(_) => 3
      }
      post = post.copy(events = post.events.tail).processEvents(sortedEvs)
    }
    Some(post.runDeviceCallbacks(this).notifyBusWatchers(this))
  }

  /** Run the device callbacks for this instant's net changes, in attach order then registration order. Each callback
    * runs after every event of the instant, seeing the post-instant values, and drives issued through its context
    * schedule into the threaded processor. A throwing callback is recorded as a [[Fault.DeviceFailure]] fault and the
    * remaining callbacks still run; the device stays attached.
    */
  private def runDeviceCallbacks(before: GateProcessor): GateProcessor = {
    val fired = for {
      ctx <- devices
      reg <- ctx.registrations
      if reg.fires(before, this)
    } yield (ctx, reg)
    var s: GateProcessor = this
    fired.foreach { case (ctx, reg) =>
      ctx.current = s
      try reg.f()
      catch {
        case NonFatal(e) =>
          ctx.current = ctx.current.copy(faults = ctx.current.faults :+ Fault.DeviceFailure(ctx.device.toString, e))
      }
      s = ctx.current
    }
    s
  }

  /** Notify bus watchers whose bus's packed value or undefined mask changed since `before`, in registration order. */
  private def notifyBusWatchers(before: GateProcessor): GateProcessor = {
    var i = 0
    while (i < busWatchers.length) {
      val watcher = busWatchers(i)
      val bits = readBits(watcher.bus)
      val mask = undefinedMask(watcher.bus)
      if (bits != before.readBits(watcher.bus) || mask != before.undefinedMask(watcher.bus))
        watcher.callback(BusUpdate(watcher.bus, bits, mask))
      i += 1
    }
    this
  }

  /** Attach a device: settle the simulation to the current instant so `onAttach` sees the current levels, then run
    * `onAttach` at the current instant. Attaching an already-attached device is a no-op. A throwing `onAttach` is
    * recorded as a [[Fault.DeviceFailure]] fault; the device stays attached. The exception is a device touching a
    * non-pin port during `onAttach`: the attach is rejected, the device is not attached, and the
    * `IllegalArgumentException` reaches the caller.
    */
  def attach(device: Device): GateProcessor = attachNew(device)._1

  /** Attach as [[attach]], also returning the new attachment's context, or `None` if none was created. */
  private[simulator] def attachNew(device: Device): (GateProcessor, Option[DeviceContextImpl]) = {
    if (devices.exists(_.device eq device)) (this, None)
    else {
      val settled = runTo(t)
      val ctx = new DeviceContextImpl(device)
      val withDevice = settled.copy(devices = settled.devices :+ ctx)
      ctx.current = withDevice
      try device.onAttach(ctx)
      catch {
        // A pin violation rejects the attach outright: the device is not attached and the caller sees the throw.
        case e: PinViolation => throw e
        case NonFatal(e) =>
          ctx.current = ctx.current.copy(faults = ctx.current.faults :+ Fault.DeviceFailure(device.toString, e))
      }
      (ctx.current, Some(ctx))
    }
  }

  /** Detach a device: cancel its pending drives, release every pin it currently drives, remove its sensitivities, then
    * run `onDetach`. Detaching a device that is not attached is a no-op. The release takes effect at once: the pins'
    * groups re-resolve after the wire delay, and no synthetic device callbacks fire for the release itself. Bus
    * watchers are notified of the release like any other change at this instant. A throwing `onDetach` is recorded as a
    * [[Fault.DeviceFailure]] fault; the detach still completes.
    */
  def detach(device: Device): GateProcessor =
    devices.find(_.device eq device) match {
      case None => this
      case Some(ctx) => detachContext(ctx)
    }

  /** Detach the attachment `ctx` identifies, as [[detach]]; a no-op if it is no longer attached. */
  private[simulator] def detachContext(ctx: DeviceContextImpl): GateProcessor =
    if (!devices.exists(_ eq ctx)) this
    else {
      val device = ctx.device
      val noPending = copy(events = cancelDrives(ctx, SimTime.Zero, None))
      val drivenPorts = deviceDrives.collect { case (port, drives) if drives.exists(_._1 eq ctx) => port }
      val remainingDrives = drivenPorts.foldLeft(deviceDrives)((drives, port) => withoutDrive(drives, port, ctx))
      val removed = noPending.copy(
        devices = noPending.devices.filterNot(_ eq ctx),
        deviceDrives = remainingDrives
      )
      val released = drivenPorts
        .map(c.groupOf)
        .toSet
        .foldLeft(removed) { (s, group) => s.schedule(conf.wireDelay, PortGroupDrive(group)) }
      val afterDetach =
        try {
          device.onDetach()
          released
        } catch {
          case NonFatal(e) =>
            released.copy(faults = released.faults :+ Fault.DeviceFailure(device.toString, e))
        }
      afterDetach.notifyBusWatchers(this)
    }

  /** Schedule a device drive, cancelling the device's pending drives of the same pin scheduled at or after the new
    * drive's time (inertial drives). Called only through a [[DeviceContext]], which enforces a positive delay.
    */
  private[simulator] def driveDevice(
      ctx: DeviceContextImpl,
      port: Port,
      value: Option[Boolean],
      delay: SimDuration
  ): GateProcessor = {
    copy(events = cancelDrives(ctx, t + delay, Some(port))).schedule(delay, DeviceDrive(ctx, port, value))
  }

  private def processEvents(evs: Seq[GateProcessor.Event]): GateProcessor =
    evs.foldLeft(this)(_.processEvent(_))

  private def processEvent(ev: GateProcessor.Event): GateProcessor = ev match {
    case PortChange(port, newValue) =>
      applyPortChange(port, newValue)

    case DeviceDrive(ctx, port, newValue) =>
      applyDeviceDrive(ctx, port, newValue)

    case PortGroupDrive(group) =>
      val (sim1, newValue) = groupDrivenValues(group) match {
        case Nil => (this, None)
        case v :: Nil => (this, Some(v))
        case vs =>
          (
            schedule(conf.scTolerance, PortGroupCheck(group)),
            vs.distinct match {
              case v :: Nil => Some(v)
              case _ => None
            }
          )
      }
      if (newValue == sim1.groupValue(group.root)) sim1
      else {
        sim1
          .copy(groupValues = sim1.groupValues + ((group.root, newValue)))
          .runObservers(group)
      }

    case PortGroupCheck(group) =>
      // The check runs scTolerance after the drive: a contention that settled on its own is not a fault. A
      // persistent disagreement is recorded as a Contention fault instead of being thrown; agreeing multiple drivers
      // are not a fault at all.
      groupDrivenValues(group).distinct match {
        case Nil | List(_) => this
        case values =>
          val nets = c.portsOf(group).toList.map(nameOf).sorted
          copy(faults = faults :+ Fault.Contention(nets, values.sorted))
      }
  }

  /** Apply a port drive: update the driven value, propagate through watching gates, and schedule the group
    * re-resolution after the wire delay. A drive to the current value is a no-op.
    */
  private def applyPortChange(port: Port, newValue: Option[Boolean]): GateProcessor =
    if (newValue == portValue(port)) this
    else copy(portValues = portValues + ((port, newValue))).propagateDrive(port)

  /** Propagate a drive of `port` through watching gates and schedule the group re-resolution after the wire delay. */
  private def propagateDrive(port: Port): GateProcessor =
    runObservers(port).schedule(conf.wireDelay, PortGroupDrive(c.groupOf(port)))

  /** The pending events with `ctx`'s drives at or after `from` cancelled, restricted to `port` when given. */
  private def cancelDrives(
      ctx: DeviceContextImpl,
      from: SimTime,
      port: Option[Port]
  ): TreeMap[SimTime, Vector[GateProcessor.Event]] =
    events.flatMap { case (at, evs) =>
      if (at < from) Some(at -> evs)
      else {
        val kept = evs.filterNot {
          case DeviceDrive(c, p, _) => (c eq ctx) && port.forall(_ eq p)
          case _ => false
        }
        if (kept.nonEmpty) Some(at -> kept) else None
      }
    }

  /** `ctx`'s current drive in a port's drive list, matched by context identity. */
  private def deviceDriveValue(
      drives: List[(DeviceContextImpl, Boolean)],
      ctx: DeviceContextImpl
  ): Option[Boolean] = {
    var rest = drives
    while (rest.nonEmpty) {
      if (rest.head._1 eq ctx) return Some(rest.head._2)
      rest = rest.tail
    }
    None
  }

  /** A port's drive list with `ctx` driving `value`, replacing its previous drive of the port. */
  private def withDrive(
      drives: List[(DeviceContextImpl, Boolean)],
      ctx: DeviceContextImpl,
      value: Boolean
  ): List[(DeviceContextImpl, Boolean)] =
    (ctx, value) :: drives.filterNot(_._1 eq ctx)

  /** `drives` without `ctx`'s drive of `port`, dropping the port when no device drives remain. */
  private def withoutDrive(
      drives: Map[Port, List[(DeviceContextImpl, Boolean)]],
      port: Port,
      ctx: DeviceContextImpl
  ): Map[Port, List[(DeviceContextImpl, Boolean)]] = {
    val remaining = drives(port).filterNot(_._1 eq ctx)
    if (remaining.isEmpty) drives - port else drives + ((port, remaining))
  }

  /** Apply a device drive: record it in the port's device drives (never in `portValues`, so two drivers of the same
    * port contend like any others), propagate through watching gates, and schedule the group re-resolution after the
    * wire delay. A drive to the value the device already drives is a no-op. Pending drives of a detached device are
    * cancelled at detach, so the device is always attached here.
    */
  private def applyDeviceDrive(ctx: DeviceContextImpl, port: Port, newValue: Option[Boolean]): GateProcessor = {
    val drives = deviceDrives.getOrElse(port, Nil)
    if (deviceDriveValue(drives, ctx) == newValue) this
    else {
      val updated =
        newValue match {
          case Some(v) => deviceDrives + ((port, withDrive(drives, ctx, v)))
          case None => withoutDrive(deviceDrives, port, ctx)
        }
      copy(deviceDrives = updated).propagateDrive(port)
    }
  }

  /** The hierarchical name of the port for fault reports, from the netlist name table; ports with no registered name
    * fall back to an identity-based placeholder.
    */
  private def nameOf(port: Port): String =
    portNames.getOrElse(port, s"<${Integer.toHexString(System.identityHashCode(port))}>")

  private def groupDrivenValues(group: PortGroup): List[Boolean] =
    c.portsOf(group).toList.flatMap { port =>
      portValue(port).toList ++ deviceDrives.getOrElse(port, Nil).map(_._2)
    }

  private def runObservers(group: PortGroup): GateProcessor =
    c.portsOf(group).foldLeft(this)(_.runObservers(_))

  private def runObservers(port: Port): GateProcessor =
    portObservers.getOrElse(port, Nil).foldLeft(this) { (sim1, f) => f(sim1) }
}

/** A sensitivity registration: when it fires for an instant's changes, and what to run. */
private[simulator] sealed trait DeviceRegistration {
  def f: () => Unit
  def fires(before: GateProcessor, after: GateProcessor): Boolean
}

private[simulator] final case class OnRiseRegistration(port: Port, f: () => Unit) extends DeviceRegistration {
  def fires(before: GateProcessor, after: GateProcessor): Boolean =
    before.getUnchecked(port) != Some(true) && after.getUnchecked(port) == Some(true)
}

private[simulator] final case class OnFallRegistration(port: Port, f: () => Unit) extends DeviceRegistration {
  def fires(before: GateProcessor, after: GateProcessor): Boolean =
    before.getUnchecked(port) != Some(false) && after.getUnchecked(port) == Some(false)
}

private[simulator] final case class OnChangeRegistration(ports: Vector[Port], f: () => Unit)
    extends DeviceRegistration {
  def fires(before: GateProcessor, after: GateProcessor): Boolean =
    ports.exists(p => before.getUnchecked(p) != after.getUnchecked(p))
}

/** The [[DeviceContext]] implementation: a thin facade over the processor the engine is currently threading through a
  * batch. The engine sets [[current]] before invoking `onAttach` or a callback and reads it back after, so drives
  * issued through the context land in the threaded processor. Registrations accumulate in call order.
  */
private[simulator] final class DeviceContextImpl(val device: Device) extends DeviceContext {
  private[simulator] var current: GateProcessor = uninitialized
  private[simulator] var registrations: Vector[DeviceRegistration] = Vector.empty

  def onRise(port: Port)(f: => Unit): Unit = {
    current.observability.checkDevicePin(port)
    registrations :+= OnRiseRegistration(port, () => f)
  }

  def onFall(port: Port)(f: => Unit): Unit = {
    current.observability.checkDevicePin(port)
    registrations :+= OnFallRegistration(port, () => f)
  }

  def onChange(ports: Port*)(f: => Unit): Unit = {
    ports.foreach(current.observability.checkDevicePin)
    registrations :+= OnChangeRegistration(ports.toVector, () => f)
  }

  def read(port: Port): Option[Boolean] = {
    current.observability.checkDevicePin(port)
    current.getUnchecked(port)
  }

  def drive(port: Port, value: Option[Boolean], delay: SimDuration = SimDuration.Tick): Unit = {
    current.observability.checkDevicePin(port)
    require(delay > SimDuration.Zero, "delay must be positive")
    current = current.driveDevice(this, port, value, delay)
  }

  def release(port: Port, delay: SimDuration = SimDuration.Tick): Unit = drive(port, None, delay)
}
