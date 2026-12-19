package simulator

import core.*

/** A peripheral that lives in simulated time, like a chip on the board.
  *
  * A device reacts to pin changes at the simulated instant they happen and drives pins after a propagation delay, so it
  * can answer a CPU bus cycle within a bounded number of simulated ticks, which an asynchronous watcher running in
  * wall-clock time cannot.
  *
  * The hardware rule shapes the API. A device sees pins only: it reads levels, reacts to edges, and drives outputs with
  * a delay, as a real chip does through its package pins. It never sees ticks, stepping, or pacing — a device that
  * needs time counts edges of a clock pin wired to it, or uses its own delayed drives as a timer, the way a monostable
  * or oscillator chip would.
  *
  * A device's callbacks must be deterministic functions of their callback history plus explicitly queued host input, so
  * golden runs and parity between engines hold. Host threads (UI, audio, files) are reached only through non-blocking
  * structures, never by blocking, and a device never starts or stops the simulation. Callbacks run on the thread
  * driving the engine, synchronously, at the simulated instant; they must return quickly and must not drive the engine
  * except through the [[DeviceContext]] they were given.
  *
  * Attach and detach are engine operations, not context operations: they take effect at the current simulated instant,
  * outside any callback. A device attached before the first `runTo` gets `onAttach` at tick 0 and sees the initial
  * levels. Detach cancels the device's pending drives, releases every pin it drives, removes its sensitivities, and
  * then runs `onDetach`.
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
  * Callback timing: a callback for a change at tick `t` runs after all events of tick `t` are processed — never
  * mid-tick — and sees the post-tick values. A registration fires at most once per tick: a port that changes twice
  * within one tick fires for its net change only. Multiple callbacks at the same tick run in a deterministic order:
  * device attach order, then registration order.
  *
  * Edges: `onRise` fires on `Some(false)` or `None` to `Some(true)`; `onFall` fires on `Some(true)` or `None` to
  * `Some(false)`. A transition to `None` fires neither edge — only `onChange` sees it — and a transition from `None`
  * counts as an edge into the new level.
  *
  * Drives: a device acts as a driver in the wire group, like a gate output, so multiple disagreeing drivers are
  * contention. `delay` is in ticks and must be at least 1: a drive lands exactly `delay` ticks after the instant it was
  * issued, never sooner. Drives are inertial per device and pin: a new drive of a pin by a device cancels that device's
  * pending drives of the same pin scheduled at or after the new drive's time. A drive of `None` releases the pin.
  * Packed drives (`driveBits`, `release(bus)`) are per-pin drives issued together, so the same inertial rule applies
  * pin by pin.
  */
trait DeviceContext {

  /** Run `f` when `port` rises. */
  def onRise(port: Port)(f: => Unit): Unit

  /** Run `f` when `port` falls. */
  def onFall(port: Port)(f: => Unit): Unit

  /** Run `f` once per tick in which any of `ports` changes. */
  def onChange(ports: Port*)(f: => Unit): Unit

  /** The port's effective value at the current simulated instant.
    *
    * `None` means the pin is floating, unknown or contended. It is a simulator value with no physical counterpart, so a
    * device modelling a real chip decides how to treat it, e.g. by ignoring the input or holding its last level.
    */
  def read(port: Port): Option[Boolean]

  /** Drive the port to `value` after `delay` ticks; `None` releases it. */
  def drive(port: Port, value: Option[Boolean], delay: Int = 1): Unit

  /** Release the port after `delay` ticks. */
  def release(port: Port, delay: Int = 1): Unit

  /** The bus's effective values packed into a `Long`: `bus(0)` is bit 0 (the LSB), and a bit with no defined value
    * (floating, unknown or contended) reads as 0. [[floatingMask]] says which bits those are. The bus may be at most 64
    * bits wide.
    */
  def readBits(bus: Ports): Long = {
    PackedBus.requireWidth(bus)
    var bits = 0L
    var i = 0
    while (i < bus.length) {
      if (read(bus(i)).contains(true)) bits |= 1L << i
      i += 1
    }
    bits
  }

  /** A mask of the bus bits with no defined value (floating, unknown or contended): `bus(0)` is bit 0. The bus may be
    * at most 64 bits wide.
    */
  def floatingMask(bus: Ports): Long = {
    PackedBus.requireWidth(bus)
    var mask = 0L
    var i = 0
    while (i < bus.length) {
      if (read(bus(i)).isEmpty) mask |= 1L << i
      i += 1
    }
    mask
  }

  /** Drive every bit of the bus from `bits` after `delay` ticks: `bus(0)` takes bit 0. Bits of `bits` above the bus
    * width are ignored. The bus may be at most 64 bits wide.
    */
  def driveBits(bus: Ports, bits: Long, delay: Int = 1): Unit =
    driveBits(bus, bits, -1L, delay)

  /** Drive the bus from `bits` after `delay` ticks, releasing the bits where `mask` is 0: `bus(0)` takes bit 0. Bits of
    * `bits` and `mask` above the bus width are ignored. The bus may be at most 64 bits wide.
    */
  def driveBits(bus: Ports, bits: Long, mask: Long, delay: Int): Unit = {
    PackedBus.requireWidth(bus)
    var i = 0
    while (i < bus.length) {
      if (((mask >>> i) & 1L) != 0L) drive(bus(i), Some(((bits >>> i) & 1L) != 0L), delay)
      else release(bus(i), delay)
      i += 1
    }
  }

  /** Release every bit of the bus after `delay` ticks. The bus may be at most 64 bits wide. */
  def release(bus: Ports, delay: Int): Unit = {
    PackedBus.requireWidth(bus)
    var i = 0
    while (i < bus.length) {
      release(bus(i), delay)
      i += 1
    }
  }
}

/** The result of attaching a device: detaching through it removes the device from the engine. Detach is idempotent.
  */
trait DeviceHandle {

  /** Detach the device: cancel its pending drives, release its pins, remove its sensitivities, run `onDetach`. */
  def detach(): Unit
}
