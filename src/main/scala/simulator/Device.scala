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
  * Attach and detach are not context operations. Through an [[Engine]] they take effect at the current simulated
  * instant, outside any callback; through a [[Sim]] they are queued like drives and take effect at the matching
  * simulated instant (see [[Sim.attach]]). A device attached before the first `runTo` gets `onAttach` at tick 0 and
  * sees the initial levels. Detach cancels the device's pending drives, releases every pin it drives, removes its
  * sensitivities, and then runs `onDetach`. An exception from `onAttach`, a callback, or `onDetach` is recorded as a
  * [[Fault.DeviceFailure]] fault; a device whose `onAttach` or callback throws stays attached.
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
}

/** The result of attaching a device: detaching through it removes that attachment. A handle detaches only the
  * attachment that produced it — attaching an already-attached device is a no-op whose handle detaches nothing, and a
  * stale handle cannot detach a later re-attachment of the same device. Detach is idempotent.
  */
trait DeviceHandle {

  /** Detach the device: cancel its pending drives, release its pins, remove its sensitivities, run `onDetach`. */
  def detach(): Unit
}
