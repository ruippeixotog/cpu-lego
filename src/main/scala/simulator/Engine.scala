package simulator

import core.*

/** Packed bus access shared by [[Engine]], [[Sim]] and [[DeviceContext]]: a bus is packed into a `Long` with `bus(0)`
  * as bit 0 (the LSB), so a packed bus is at most 64 bits wide.
  */
private[simulator] object PackedBus {

  // Not `require`: its by-name message allocates a closure per call, which packed reads must not do.
  inline def requireWidth(bus: Ports): Unit =
    if (bus.length > 64)
      throw new IllegalArgumentException(s"packed bus access supports at most 64 bits, got ${bus.length}")

  /** The default packed read, over a per-port getter: `bus(0)` is bit 0, and a bit with no defined value reads as 0. */
  inline def readBits(bus: Ports, inline get: Port => Option[Boolean]): Long = {
    requireWidth(bus)
    var bits = 0L
    var i = 0
    while (i < bus.length) {
      if (get(bus(i)).contains(true)) bits |= 1L << i
      i += 1
    }
    bits
  }

  /** The default floating mask, over a per-port getter: a bit is set where the port has no defined value. */
  inline def floatingMask(bus: Ports, inline get: Port => Option[Boolean]): Long = {
    requireWidth(bus)
    var mask = 0L
    var i = 0
    while (i < bus.length) {
      if (get(bus(i)).isEmpty) mask |= 1L << i
      i += 1
    }
    mask
  }
}

/** A read-only, immutable view of an [[Engine]]'s state.
  *
  * A snapshot is immutable and detached from the engine, so it can be shared freely across threads.
  */
trait EngineState {

  /** The port's effective value: the last driven value, else its wire-group value, else None. */
  def get(port: Port): Option[Boolean]

  /** The effective value of every port of the bus. */
  def get(bus: Ports): Vector[Option[Boolean]]

  /** The bus's effective values packed into a `Long`: `bus(0)` is bit 0, and a bit with no defined value (floating,
    * unknown or contended) reads as 0. [[floatingMask]] says which bits those are. The bus may be at most 64 bits wide.
    */
  def readBits(bus: Ports): Long = PackedBus.readBits(bus, get)

  /** A mask of the bus bits with no defined value (floating, unknown or contended): `bus(0)` is bit 0. The bus may be
    * at most 64 bits wide.
    */
  def floatingMask(bus: Ports): Long = PackedBus.floatingMask(bus, get)
}

/** A deterministic, single-threaded discrete-event simulation engine.
  *
  * Not thread-safe: an engine must be driven from one thread at a time.
  */
trait Engine {

  /** Drive the port to `value`; `None` releases it. */
  def set(port: Port, value: Option[Boolean]): Unit

  /** Drive every port of the bus. All drives are applied together, at the current simulated instant. */
  def set(bus: Ports, values: Seq[Boolean]): Unit

  /** Release every port of the bus. All releases are applied together, at the current simulated instant. */
  def release(bus: Ports): Unit

  /** The port's effective value: the last driven value, else its wire-group value, else None. */
  def get(port: Port): Option[Boolean]

  /** The effective value of every port of the bus. */
  def get(bus: Ports): Vector[Option[Boolean]]

  /** The bus's effective values packed into a `Long`: `bus(0)` is bit 0, and a bit with no defined value (floating,
    * unknown or contended) reads as 0. [[floatingMask]] says which bits those are. The bus may be at most 64 bits wide.
    */
  def readBits(bus: Ports): Long = PackedBus.readBits(bus, get)

  /** A mask of the bus bits with no defined value (floating, unknown or contended): `bus(0)` is bit 0. The bus may be
    * at most 64 bits wide.
    */
  def floatingMask(bus: Ports): Long = PackedBus.floatingMask(bus, get)

  /** Drive every bit of the bus from `bits`: `bus(0)` takes bit 0. Bits of `bits` above the bus width are ignored. All
    * drives are applied together. The bus may be at most 64 bits wide.
    */
  def setBits(bus: Ports, bits: Long): Unit = {
    PackedBus.requireWidth(bus)
    set(bus, Vector.tabulate(bus.length)(i => ((bits >>> i) & 1L) != 0L))
  }

  /** Release every bit of the bus. All releases are applied together. The bus may be at most 64 bits wide. */
  def releaseBits(bus: Ports): Unit = {
    PackedBus.requireWidth(bus)
    release(bus)
  }

  /** Advance the simulation to `deadline`, processing every event batch with timestamp <= `deadline`. */
  def runTo(deadline: Long): Unit

  /** Process the next scheduled event batch. If no events are scheduled, do nothing. */
  def step(): Unit

  /** The current simulation tick. */
  def tick: Long

  /** Faults the engine has recorded since it was created, in recording order. */
  def faults: Seq[Fault]

  /** An immutable view of the engine's current state, unaffected by later changes to the engine. */
  def snapshot: EngineState

  /** Run `callback` with the port's new effective value on every change, in simulation order. The callback runs
    * synchronously, on the thread driving the engine, while the engine is mid-step; it must not drive the engine or
    * block — use it only to observe.
    */
  def watch(port: Port)(callback: Option[Boolean] => Unit): Unit

  /** Run `callback` once per simulated instant in which the bus's packed value or floating mask changes, carrying the
    * post-instant packed value and mask — even when several bits change in that instant, and not at all when the
    * instant's net change is none. The callback runs synchronously, on the thread driving the engine; it must not drive
    * the engine or block — use it only to observe. The bus may be at most 64 bits wide.
    */
  def watch(bus: Ports)(callback: BusUpdate => Unit): Unit

  /** Attach a [[Device]]. The device's `onAttach` runs at the current simulated instant, after the simulation settles
    * to the current tick, and its callbacks then run after every tick in which a watched pin changes. Returns a handle;
    * detaching through it removes the device.
    */
  def attach(device: Device): DeviceHandle
}
