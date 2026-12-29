package simulator

import core.*

/** An [[Engine]] adapter over the functional [[GateProcessor]].
  *
  * The gate-level simulation itself stays purely functional: every `GateProcessor` operation returns a new processor,
  * and this adapter just swaps the current one in.
  */
final class GateEngine(private var p: GateProcessor) extends Engine {

  def pins: Vector[Pin] = p.pins

  def checkObservable(port: Port): Unit = p.observability.checkObservable(port)

  def set(port: Port, value: Option[Boolean]): Unit = p = p.set(port, value)

  def set(bus: Ports, values: Seq[Boolean]): Unit = p = p.set(bus, values)

  def get(port: Port): Option[Boolean] = p.get(port)

  def get(bus: Ports): Vector[Option[Boolean]] = p.get(bus)

  def releaseBits(bus: Ports): Unit = p = p.releaseBits(bus)

  def runTo(deadline: SimTime): Unit = p = p.runTo(deadline)

  def step(): Unit = p = p.step()

  def now: SimTime = p.now

  def faults: Seq[Fault] = p.faults

  def snapshot: EngineState = p

  def watch(port: Port)(callback: Option[Boolean] => Unit): Unit =
    p = p.watch(port) { q =>
      callback(q.get(port)); q
    }

  def watch(bus: Ports)(callback: BusUpdate => Unit): Unit =
    p = p.watch(bus)(callback)

  def attach(device: Device): DeviceHandle = {
    val (next, ctx) = p.attachNew(device)
    p = next
    new GateDeviceHandle(this, ctx)
  }

  private[simulator] def detachDevice(ctx: DeviceContextImpl): Unit =
    p = p.detachContext(ctx)
}

/** A [[DeviceHandle]] holding the attachment context its `attach` created, if any. */
private final class GateDeviceHandle(engine: GateEngine, ctx: Option[DeviceContextImpl]) extends DeviceHandle {
  def detach(): Unit = ctx.foreach(engine.detachDevice)
}
