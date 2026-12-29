package simulator

import core.*

/** A peripheral that lives in simulated time, like a chip on the board.
  *
  * A device reacts to pin changes at the simulated instant they happen and drives pins after a propagation delay, so it
  * can answer a CPU bus cycle within a bounded simulated time, which an asynchronous watcher running in wall-clock time
  * cannot.
  *
  * The hardware rule shapes the API. A device sees pins only: it reads levels, reacts to edges, and drives outputs with
  * a delay, as a real chip does through its package pins. It never sees simulated time, stepping, or pacing — a device
  * that needs time counts edges of a clock pin wired to it, or uses its own delayed drives as a timer, the way a
  * monostable or oscillator chip would.
  *
  * A device's callbacks must be deterministic functions of their callback history plus explicitly queued host input, so
  * golden runs and parity between engines hold. Host threads (UI, audio, files) are reached only through non-blocking
  * structures, never by blocking, and a device never starts or stops the simulation. Callbacks run on the thread
  * driving the engine, synchronously, at the simulated instant; they must return quickly and must not drive the engine
  * except through the [[DeviceContext]] they were given.
  *
  * Attach and detach are not context operations. Through an [[Engine]] they take effect at the current simulated
  * instant, outside any callback; through a [[Sim]], as [[Sim.attach]] describes. A device attached before the first
  * `runTo` gets `onAttach` at power-on and sees the initial levels. Detach cancels the device's pending drives,
  * releases every pin it drives, removes its sensitivities, and then runs `onDetach`. An exception from `onAttach`, a
  * callback, or `onDetach` is recorded as a [[Fault.DeviceFailure]] fault; a device whose `onAttach` or callback throws
  * stays attached.
  *
  * Pins only is enforced, in every mode: a context operation on a port that is not a pin (see [[Observability]]) throws
  * `IllegalArgumentException`. During `onAttach` that rejects the attach — through an [[Engine]] the throw reaches the
  * caller and the device is not attached; through a [[Sim]] the queued attach reports it as a [[Fault.DeviceFailure]]
  * instead. In a callback it follows the device-failure rule above: recorded as a fault, the operation rejected, the
  * device stays attached. Probes do not help a device: they are a host debugging exception, not a device attach point.
  */
trait Device {

  /** Register sensitivities on `ctx` and read the current pin levels. Runs once, at attach, at the current simulated
    * instant. No synthetic edges fire for pins that are already high.
    */
  def onAttach(ctx: DeviceContext): Unit

  /** Runs once, at detach, after the device's drives are cancelled, its pins released, and its sensitivities removed.
    */
  def onDetach(): Unit = ()
}

/** What a [[Device]] may do, and only what it may do.
  *
  * The context is valid only while `onAttach` or a callback runs: reads return values at the current simulated instant,
  * and drives schedule into the simulation from that instant. Holding a context past the call that received it and
  * using it later reads stale state.
  *
  * Callback timing: a callback for a change at an instant runs after all events of that instant are processed — never
  * mid-instant — and sees the post-instant values. A registration fires at most once per instant: a port that changes
  * twice within one instant fires for its net change only. Multiple callbacks at the same instant run in a
  * deterministic order: device attach order, then registration order.
  *
  * Edges: `onRise` fires on `Some(false)` or `None` to `Some(true)`; `onFall` fires on `Some(true)` or `None` to
  * `Some(false)`. A transition to `None` fires neither edge — only `onChange` sees it — and a transition from `None`
  * counts as an edge into the new level.
  *
  * Undefined inputs: a pin with no defined value — floating, unknown or contended — reads as `None`, and
  * [[undefinedMask]] marks the undefined bits of a bus. Neither has a physical counterpart: a real chip's input always
  * reads as some 0 or 1, so it cannot detect an undefined input. They are visible so that a device can do what a NAND
  * gate does — let an undefined input make its output undefined — instead of silently computing with a made-up 0. A
  * device may therefore propagate or report undefined inputs, but must not use them as information: a RAM that drives
  * nothing while its address is undefined is fine, but a device that concludes a socket is empty because its bus floats
  * is not, as no circuit could do that.
  *
  * Drives: a device acts as a driver in the wire group, like a gate output, so multiple disagreeing drivers are
  * contention. `delay` is a simulated duration and must be positive: a drive lands exactly `delay` after the instant it
  * was issued, never sooner. The default, [[SimDuration.Tick]], is the next instant at the time base's resolution, not
  * a physical delay; a device modelling a propagation delay writes it in units, e.g. `delay = 10.ns`. Drives are
  * inertial per device and pin: a new drive of a pin by a device cancels that device's pending drives of the same pin
  * scheduled at or after the new drive's time. A drive of `None` releases the pin. Packed drives (`driveBits`,
  * `release(bus)`) are per-pin drives issued together, so the same inertial rule applies pin by pin.
  */
trait DeviceContext {

  /** Run `f` when `port` rises. */
  def onRise(port: Port)(f: => Unit): Unit

  /** Run `f` when `port` falls. */
  def onFall(port: Port)(f: => Unit): Unit

  /** Run `f` once per simulated instant in which any of `ports` changes. */
  def onChange(ports: Port*)(f: => Unit): Unit

  /** The port's effective value at the current simulated instant.
    *
    * `None` means the pin has no defined value (floating, unknown or contended): a simulator value with no physical
    * counterpart, under the undefined-inputs rule above.
    */
  def read(port: Port): Option[Boolean]

  /** Drive the port to `value` after `delay`; `None` releases it. */
  def drive(port: Port, value: Option[Boolean], delay: SimDuration = SimDuration.Tick): Unit

  /** Release the port after `delay`. */
  def release(port: Port, delay: SimDuration = SimDuration.Tick): Unit

  /** The bus's effective values packed into a `Long`: `bus(0)` is bit 0 (the LSB), and a bit with no defined value
    * (floating, unknown or contended) reads as 0. [[undefinedMask]] says which bits those are. The bus may be at most
    * 64 bits wide.
    */
  def readBits(bus: Ports): Long = PackedBus.readBits(bus, read)

  /** A mask of the bus bits with no defined value (floating, unknown or contended): `bus(0)` is bit 0. Like `None` from
    * [[read]], a set bit is a simulator value with no physical counterpart, under the undefined-inputs rule above. The
    * bus may be at most 64 bits wide.
    */
  def undefinedMask(bus: Ports): Long = PackedBus.undefinedMask(bus, read)

  /** Drive every bit of the bus from `bits` after `delay`: `bus(0)` takes bit 0. Bits of `bits` above the bus width are
    * ignored. The bus may be at most 64 bits wide.
    */
  def driveBits(bus: Ports, bits: Long, delay: SimDuration = SimDuration.Tick): Unit =
    driveBits(bus, bits, -1L, delay)

  /** Drive the bus from `bits` after `delay`, releasing the bits where `mask` is 0: `bus(0)` takes bit 0. Bits of
    * `bits` and `mask` above the bus width are ignored. The bus may be at most 64 bits wide.
    */
  def driveBits(bus: Ports, bits: Long, mask: Long, delay: SimDuration): Unit = {
    PackedBus.requireWidth(bus)
    var i = 0
    while (i < bus.length) {
      if (((mask >>> i) & 1L) != 0L) drive(bus(i), Some(((bits >>> i) & 1L) != 0L), delay)
      else release(bus(i), delay)
      i += 1
    }
  }

  /** Release every bit of the bus after `delay`. The bus may be at most 64 bits wide. */
  def release(bus: Ports, delay: SimDuration): Unit = {
    PackedBus.requireWidth(bus)
    var i = 0
    while (i < bus.length) {
      release(bus(i), delay)
      i += 1
    }
  }
}

/** The result of attaching a device: detaching through it removes that attachment. A handle detaches only the
  * attachment that produced it — attaching an already-attached device is a no-op whose handle detaches nothing, and a
  * stale handle cannot detach a later re-attachment of the same device. Detach is idempotent.
  */
trait DeviceHandle {

  /** Detach the device: cancel its pending drives, release its pins, remove its sensitivities, run `onDetach`. */
  def detach(): Unit
}
