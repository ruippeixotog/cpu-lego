package simulator

import scala.annotation.tailrec
import scala.collection.immutable.TreeMap
import scala.compiletime.uninitialized

import core.*

import GateProcessor.Event.*

object GateProcessor {

  enum Event {
    case PortChange(port: Port, value: Option[Boolean])

    /** A packed host drive of a whole bus: bits set in `mask` drive to `bits`, bits clear in `mask` release. */
    case BusChange(bus: Ports, bits: Long, mask: Long)
    case DeviceDrive(ctx: DeviceContextImpl, port: Port, value: Option[Boolean])

    /** A packed device drive of a whole bus, issued as one event: bits set in `mask` drive to `bits`, bits clear in
      * `mask` release. `activeMask` is the set of bits still pending: a later drive superseding some pins of the bus
      * clears their bits here, leaving the rest to land.
      */
    case DeviceDriveBits(ctx: DeviceContextImpl, bus: Ports, bits: Long, mask: Long, activeMask: Long)
    case PortGroupDrive(group: PortGroup)
    case PortGroupCheck(group: PortGroup)
  }

  /** A bus-level watch registration: notify once per tick in which the bus's packed value or floating mask changes. */
  private[simulator] final case class BusWatcher(bus: Ports, callback: BusUpdate => Unit)

  /** Build a GateProcessor for the circuit: install gate behavior and tie the High/Low constant ports. High/Low wiring
    * is an implementation detail of this engine, not a general simulator concern.
    *
    * @param portNames
    *   hierarchical port names used in fault reports; ports missing from the map fall back to an identity-based
    *   placeholder
    */
  def setup(c: Circuit, conf: Config, portNames: Map[Port, String]): GateProcessor = {
    val p = GateProcessor(c, conf, portNames = portNames).set(High, true).set(Low, false)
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
        p.set(out, initialLevel).watch(out)(_.toggleAfter(halfPeriod, out))

      case (p, Switch(in, out, enable)) =>
        binaryOp(p, enable, in, out, 0) {
          case (Some(true), v) => v
          case _ => None
        }
    }
  }

  private def binaryOp(p: GateProcessor, port1: Port, port2: Port, out: Port, delay: Int)(
      f: (Option[Boolean], Option[Boolean]) => Option[Boolean]
  ): GateProcessor = {

    def propagate(s: GateProcessor): GateProcessor =
      s.setAfter(delay, out, f(s.get(port1), s.get(port2)))

    p.watch(port1)(propagate).watch(port2)(propagate)
  }

  inline def setup(root: Component, extraWires: List[(Port, Port)] = Nil): GateProcessor = {
    val portNames = Index(root).ports.map { case (name, port) => port -> name }.toMap
    setup(Circuit(root, extraWires), Config.default, portNames)
  }

  inline def setupAndRun(root: Component, maxTicks: Option[Long] = None): GateProcessor =
    setup(root).run(maxTicks)
}

/** The functional gate-level simulation engine.
  *
  * A GateProcessor is an immutable, deterministic discrete-event simulation of a [[Circuit]]: every method returns a
  * new processor, time only moves forward through [[step]], [[runTo]] and [[run]], and nothing is shared between
  * threads. It is the reusable engine underneath live simulators (see [[Sim]]) and the workhorse of the test suite.
  *
  * Simulation time is measured in ticks; delays and timestamps throughout are in ticks.
  *
  * It is deliberately not a [[Sim]]: a Sim is a live, running simulation that peripherals interact with concurrently,
  * while a GateProcessor is a pure value that tests and simulators drive explicitly.
  */
final case class GateProcessor(
    c: Circuit,
    conf: Config = Config.default,
    private val t: Long = 0,
    private val events: TreeMap[Long, Vector[GateProcessor.Event]] = TreeMap(),
    private val portValues: Map[Port, Option[Boolean]] = Map.empty,
    private val portObservers: Map[Port, List[GateProcessor => GateProcessor]] = Map.empty,
    private val groupValues: Map[Port, Option[Boolean]] = Map.empty,
    private val portNames: Map[Port, String] = Map.empty,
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

  private def schedule(after: Long, ev: GateProcessor.Event): GateProcessor =
    copy(events = events + ((t + after, events.getOrElse(t + after, Vector()) :+ ev)))

  inline def tick = t

  def get(port: Port): Option[Boolean] =
    valueCode(port) match {
      case 1 => Some(true)
      case 0 => Some(false)
      case _ => None
    }

  /** The port's effective value as a code: 1 for true, 0 for false, -1 for no defined value. A port with drivers of its
    * own reads them (agreeing: that value; disagreeing: no defined value); only an undriven port reads its wire group.
    * Primitive throughout, so packed reads allocate nothing per bit.
    */
  private def valueCode(port: Port): Int = {
    val drives = deviceDrives.getOrElse(port, Nil)
    if (drives.isEmpty)
      portValue(port).orElse(groupValue(c.rootOf(port))) match {
        case Some(true) => 1
        case Some(false) => 0
        case None => -1
      }
    else {
      var result = portValue(port) match {
        case Some(true) => 1
        case Some(false) => 0
        case None => -1
      }
      var rest = drives
      while (rest.nonEmpty) {
        val v = if (rest.head._2) 1 else 0
        if (result == -1) result = v
        else if (result != v) return -1
        rest = rest.tail
      }
      result
    }
  }

  /** The port's own driven value. `getOrElse` on the plain map allocates nothing per lookup, unlike a
    * `withDefaultValue` map's `apply`, so packed reads stay allocation-free per bit.
    */
  private def portValue(port: Port): Option[Boolean] = portValues.getOrElse(port, None)

  /** The wire group's resolved value, keyed by the group's root port. */
  private def groupValue(root: Port): Option[Boolean] = groupValues.getOrElse(root, None)

  inline def get(bus: Ports): Vector[Option[Boolean]] = bus.map(get)

  override def readBits(bus: Ports): Long = {
    PackedBus.requireWidth(bus)
    var bits = 0L
    var i = 0
    while (i < bus.length) {
      if (valueCode(bus(i)) == 1) bits |= 1L << i
      i += 1
    }
    bits
  }

  override def floatingMask(bus: Ports): Long = {
    PackedBus.requireWidth(bus)
    var mask = 0L
    var i = 0
    while (i < bus.length) {
      if (valueCode(bus(i)) == -1) mask |= 1L << i
      i += 1
    }
    mask
  }
  inline def isLow(port: Port): Boolean = get(port) == Some(false)
  inline def isHigh(port: Port): Boolean = get(port) == Some(true)

  def set(port: Port, newValue: Option[Boolean]): GateProcessor =
    schedule(0, PortChange(port, newValue))

  inline def set(port: Port, newValue: Boolean): GateProcessor = set(port, Some(newValue))
  inline def unset(port: Port): GateProcessor = set(port, None)
  inline def toggle(port: Port): GateProcessor = set(port, get(port).map(!_))

  def set(bus: Ports, newValue: Seq[Boolean]): GateProcessor =
    bus.zip(newValue).foldLeft(this) { case (sim1, (p, v)) => sim1.set(p, v) }

  /** Drive every bit of the bus from `bits` at the current tick, applied together as one event. */
  def setBits(bus: Ports, bits: Long): GateProcessor = {
    PackedBus.requireWidth(bus)
    schedule(0, BusChange(bus, bits, -1L))
  }

  /** Release every port of the bus at the current tick, applied together as one event. */
  def release(bus: Ports): GateProcessor =
    schedule(0, BusChange(bus, 0L, 0L))

  /** Release every bit of the bus at the current tick, applied together as one event. */
  def releaseBits(bus: Ports): GateProcessor = {
    PackedBus.requireWidth(bus)
    release(bus)
  }

  def setAfter(after: Long, port: Port, newValue: Option[Boolean]): GateProcessor =
    schedule(after, PortChange(port, newValue))

  inline def setAfter(after: Long, port: Port, newValue: Boolean): GateProcessor = setAfter(after, port, Some(newValue))
  inline def unsetAfter(after: Long, port: Port): GateProcessor = setAfter(after, port, None)
  inline def toggleAfter(after: Long, port: Port): GateProcessor = setAfter(after, port, get(port).map(!_))

  def watch(port: Port)(callback: GateProcessor => GateProcessor): GateProcessor =
    copy(portObservers = portObservers + ((port, callback :: portObservers.getOrElse(port, Nil))))

  /** Watch a bus's packed value: `callback` runs once per tick in which the packed value or floating mask changes,
    * after every event of the tick and after the device callbacks, carrying the post-tick packed value and mask. A tick
    * whose net change is none does not fire.
    */
  def watch(bus: Ports)(callback: BusUpdate => Unit): GateProcessor = {
    PackedBus.requireWidth(bus)
    copy(busWatchers = busWatchers :+ GateProcessor.BusWatcher(bus, callback))
  }

  /** Process every event batch with timestamp <= `deadline`, in timestamp order. Batches with timestamp > `deadline`
    * are not processed.
    */
  def runTo(deadline: Long): GateProcessor = {
    var s: GateProcessor = this
    var next = s.step(Some(deadline))
    while (next.isDefined) {
      s = next.get
      next = s.step(Some(deadline))
    }
    s
  }

  @tailrec def run(maxTicks: Option[Long] = None): GateProcessor =
    step(maxTicks) match {
      case None => this
      case Some(next) => next.run(maxTicks)
    }

  /** Process every event batch at the smallest timestamp with pending events, including zero-delay events those batches
    * schedule at the same tick. If no events are scheduled, return unchanged.
    */
  def step(): GateProcessor = step(None).getOrElse(this)

  def step(maxTicks: Option[Long] = None): Option[GateProcessor] = {
    if (events.isEmpty) return None

    val t1 = events.head._1
    if (maxTicks.exists(t1 > _)) return None

    // Drain batches while events remain at t1: zero-delay events (Switch outputs) form further batches at the same
    // tick, and device callbacks run once, after all of them. Device drives have delay >= 1, so callbacks cannot
    // add events at t1.
    var post = copy(t = t1)
    while (post.events.headOption.exists(_._1 == t1)) {
      val evs = post.events.head._2
      val sortedEvs = evs.sortBy {
        case PortGroupDrive(_) => 1
        case PortChange(_, _) | BusChange(_, _, _) | DeviceDrive(_, _, _) | DeviceDriveBits(_, _, _, _, _) => 2
        case PortGroupCheck(_) => 3
      }
      post = post.copy(events = post.events.tail).processEvents(sortedEvs)
    }
    Some(post.runDeviceCallbacks(this).notifyBusWatchers(this))
  }

  /** Run the device callbacks for this tick's net changes, in attach order then registration order. Each callback runs
    * after every event of the tick, seeing the post-tick values, and drives issued through its context schedule into
    * the threaded processor.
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
      reg.f()
      s = ctx.current
    }
    s
  }

  /** Notify bus watchers whose bus's packed value or floating mask changed since `before`, in registration order. */
  private def notifyBusWatchers(before: GateProcessor): GateProcessor = {
    var i = 0
    while (i < busWatchers.length) {
      val watcher = busWatchers(i)
      val bits = readBits(watcher.bus)
      val mask = floatingMask(watcher.bus)
      if (bits != before.readBits(watcher.bus) || mask != before.floatingMask(watcher.bus))
        watcher.callback(BusUpdate(watcher.bus, bits, mask))
      i += 1
    }
    this
  }

  /** Attach a device: settle the simulation to the current tick so `onAttach` sees the current levels, then run
    * `onAttach` at the current instant. Attaching an already-attached device is a no-op.
    */
  def attach(device: Device): GateProcessor = {
    if (devices.exists(_.device eq device)) this
    else {
      val settled = runTo(t)
      val ctx = new DeviceContextImpl(device)
      val withDevice = settled.copy(devices = settled.devices :+ ctx)
      ctx.current = withDevice
      device.onAttach(ctx)
      ctx.current
    }
  }

  /** Detach a device: cancel its pending drives, release every pin it currently drives, remove its sensitivities, then
    * run `onDetach`. Detaching a device that is not attached is a no-op. The release takes effect at once: the pins'
    * groups re-resolve after the wire delay, and no synthetic device callbacks fire for the release itself. Bus
    * watchers are notified of the release like any other change at this instant.
    */
  def detach(device: Device): GateProcessor =
    devices.find(_.device eq device) match {
      case None => this
      case Some(ctx) =>
        val noPending = copy(events = cancelDrives(ctx, Long.MinValue, None))
        val drivenPorts = deviceDrives.collect { case (port, drives) if drives.exists(_._1 eq ctx) => port }
        val remainingDrives = drivenPorts.foldLeft(deviceDrives)((drives, port) => withoutDrive(drives, port, ctx))
        val removed = noPending.copy(
          devices = noPending.devices.filterNot(_.device eq device),
          deviceDrives = remainingDrives
        )
        val released = drivenPorts
          .map(c.groupOf)
          .toSet
          .foldLeft(removed) { (s, group) => s.schedule(conf.wireDelay, PortGroupDrive(group)) }
        device.onDetach()
        released.notifyBusWatchers(this)
    }

  /** Schedule a device drive, cancelling the device's pending drives of the same pin scheduled at or after the new
    * drive's time (inertial drives). Called only through a [[DeviceContext]], which enforces `delay >= 1`.
    */
  private[simulator] def driveDevice(
      ctx: DeviceContextImpl,
      port: Port,
      value: Option[Boolean],
      delay: Int
  ): GateProcessor = {
    copy(events = cancelDrives(ctx, t + delay, Some(port))).schedule(delay, DeviceDrive(ctx, port, value))
  }

  /** Schedule a packed device drive of a whole bus as one event, cancelling the device's pending drives of the bus's
    * pins scheduled at or after the new drive's time (inertial drives, pin by pin). Called only through a
    * [[DeviceContext]], which enforces `delay >= 1`.
    */
  private[simulator] def driveDeviceBits(
      ctx: DeviceContextImpl,
      bus: Ports,
      bits: Long,
      mask: Long,
      delay: Int
  ): GateProcessor = {
    val activeMask = if (bus.length == 64) -1L else (1L << bus.length) - 1L
    copy(events = cancelBusDrives(ctx, t + delay, bus)).schedule(
      delay,
      DeviceDriveBits(ctx, bus, bits, mask, activeMask)
    )
  }

  private def processEvents(evs: Seq[GateProcessor.Event]): GateProcessor =
    evs.foldLeft(this)(_.processEvent(_))

  private def processEvent(ev: GateProcessor.Event): GateProcessor = ev match {
    case PortChange(port, newValue) =>
      applyPortChange(port, newValue)

    case BusChange(bus, bits, mask) =>
      applyBusChange(bus, bits, mask)

    case DeviceDrive(ctx, port, newValue) =>
      applyDeviceDrive(ctx, port, newValue)

    case DeviceDriveBits(ctx, bus, bits, mask, activeMask) =>
      applyDeviceDriveBits(ctx, bus, bits, mask, activeMask)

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

  /** Apply a packed host drive: update every driven value first, then propagate the changed ports, so watching gates
    * see the whole bus update together, never a half-applied bus.
    */
  private def applyBusChange(bus: Ports, bits: Long, mask: Long): GateProcessor = {
    var values = portValues
    var changed = Vector.empty[Port]
    var i = 0
    while (i < bus.length) {
      val newValue =
        if (((mask >>> i) & 1L) != 0L) Some(((bits >>> i) & 1L) != 0L) else None
      if (values.getOrElse(bus(i), None) != newValue) {
        values = values + ((bus(i), newValue))
        changed = changed :+ bus(i)
      }
      i += 1
    }
    changed.foldLeft(copy(portValues = values))((s, port) => s.propagateDrive(port))
  }

  /** Apply a packed device drive: record every still-active bit's drive first, then propagate the changed ports, so
    * watching gates see the whole bus update together, never a half-applied bus.
    */
  private def applyDeviceDriveBits(
      ctx: DeviceContextImpl,
      bus: Ports,
      bits: Long,
      mask: Long,
      activeMask: Long
  ): GateProcessor = {
    var drives = deviceDrives
    var changed = Vector.empty[Port]
    var i = 0
    while (i < bus.length) {
      if (((activeMask >>> i) & 1L) != 0L) {
        val port = bus(i)
        val newValue =
          if (((mask >>> i) & 1L) != 0L) Some(((bits >>> i) & 1L) != 0L) else None
        val current = drives.getOrElse(port, Nil)
        if (deviceDriveValue(current, ctx) != newValue) {
          drives = newValue match {
            case Some(v) => drives + ((port, withDrive(current, ctx, v)))
            case None => withoutDrive(drives, port, ctx)
          }
          changed = changed :+ port
        }
      }
      i += 1
    }
    changed.foldLeft(copy(deviceDrives = drives))((s, port) => s.propagateDrive(port))
  }

  /** Propagate a drive of `port` through watching gates and schedule the group re-resolution after the wire delay. */
  private def propagateDrive(port: Port): GateProcessor =
    runObservers(port).schedule(conf.wireDelay, PortGroupDrive(c.groupOf(port)))

  /** The pending events with `ctx`'s drives at or after tick `from` cancelled, restricted to `port` when given. A
    * packed drive loses only the cancelled pins; its remaining bits still land.
    */
  private def cancelDrives(
      ctx: DeviceContextImpl,
      from: Long,
      port: Option[Port]
  ): TreeMap[Long, Vector[GateProcessor.Event]] =
    transformPending(from) {
      case DeviceDrive(c, p, _) if (c eq ctx) && port.forall(_ eq p) => None
      case e @ DeviceDriveBits(c, _, _, _, _) if c eq ctx =>
        port match {
          case None => None
          case Some(p) => withoutPins(e, q => q eq p)
        }
      case e => Some(e)
    }

  /** The pending events with `ctx`'s drives of `bus`'s pins at or after tick `from` cancelled. A packed drive loses
    * only the cancelled pins; its remaining bits still land.
    */
  private def cancelBusDrives(
      ctx: DeviceContextImpl,
      from: Long,
      bus: Ports
  ): TreeMap[Long, Vector[GateProcessor.Event]] =
    transformPending(from) {
      case DeviceDrive(c, p, _) if (c eq ctx) && bus.exists(_ eq p) => None
      case e @ DeviceDriveBits(c, _, _, _, _) if c eq ctx =>
        withoutPins(e, q => bus.exists(_ eq q))
      case e => Some(e)
    }

  /** A pending packed drive with the pins matching `cancelled` removed, or `None` when no bits remain pending. */
  private def withoutPins(
      e: GateProcessor.Event.DeviceDriveBits,
      cancelled: Port => Boolean
  ): Option[GateProcessor.Event] = {
    var activeMask = e.activeMask
    var i = 0
    while (i < e.bus.length) {
      if (cancelled(e.bus(i))) activeMask &= ~(1L << i)
      i += 1
    }
    if (activeMask == 0L) None
    else if (activeMask == e.activeMask) Some(e)
    else Some(e.copy(activeMask = activeMask))
  }

  /** The pending events at or after tick `from` mapped through `f`, dropping the ones `f` maps to `None`. */
  private def transformPending(
      from: Long
  )(f: GateProcessor.Event => Option[GateProcessor.Event]): TreeMap[Long, Vector[GateProcessor.Event]] =
    events.flatMap { case (tick, evs) =>
      if (tick < from) Some(tick -> evs)
      else {
        val kept = evs.flatMap(f)
        if (kept.nonEmpty) Some(tick -> kept) else None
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

/** A sensitivity registration: when it fires for a tick's changes, and what to run. */
private[simulator] sealed trait DeviceRegistration {
  def f: () => Unit
  def fires(before: GateProcessor, after: GateProcessor): Boolean
}

private[simulator] final case class OnRiseRegistration(port: Port, f: () => Unit) extends DeviceRegistration {
  def fires(before: GateProcessor, after: GateProcessor): Boolean =
    before.get(port) != Some(true) && after.get(port) == Some(true)
}

private[simulator] final case class OnFallRegistration(port: Port, f: () => Unit) extends DeviceRegistration {
  def fires(before: GateProcessor, after: GateProcessor): Boolean =
    before.get(port) != Some(false) && after.get(port) == Some(false)
}

private[simulator] final case class OnChangeRegistration(ports: Vector[Port], f: () => Unit)
    extends DeviceRegistration {
  def fires(before: GateProcessor, after: GateProcessor): Boolean =
    ports.exists(p => before.get(p) != after.get(p))
}

/** The [[DeviceContext]] implementation: a thin facade over the processor the engine is currently threading through a
  * batch. The engine sets [[current]] before invoking `onAttach` or a callback and reads it back after, so drives
  * issued through the context land in the threaded processor. Registrations accumulate in call order.
  */
private[simulator] final class DeviceContextImpl(val device: Device) extends DeviceContext {
  private[simulator] var current: GateProcessor = uninitialized
  private[simulator] var registrations: Vector[DeviceRegistration] = Vector.empty

  def onRise(port: Port)(f: => Unit): Unit =
    registrations :+= OnRiseRegistration(port, () => f)

  def onFall(port: Port)(f: => Unit): Unit =
    registrations :+= OnFallRegistration(port, () => f)

  def onChange(ports: Port*)(f: => Unit): Unit =
    registrations :+= OnChangeRegistration(ports.toVector, () => f)

  def read(port: Port): Option[Boolean] = current.get(port)

  def drive(port: Port, value: Option[Boolean], delay: Int = 1): Unit = {
    if (delay < 1) throw new IllegalArgumentException("delay must be >= 1")
    current = current.driveDevice(this, port, value, delay)
  }

  def release(port: Port, delay: Int = 1): Unit = drive(port, None, delay)

  override def readBits(bus: Ports): Long = current.readBits(bus)

  override def floatingMask(bus: Ports): Long = current.floatingMask(bus)

  override def driveBits(bus: Ports, bits: Long, mask: Long, delay: Int): Unit = {
    PackedBus.requireWidth(bus)
    if (delay < 1) throw new IllegalArgumentException("delay must be >= 1")
    current = current.driveDeviceBits(this, bus, bits, mask, delay)
  }

  override def release(bus: Ports, delay: Int): Unit =
    driveBits(bus, 0L, 0L, delay)
}
