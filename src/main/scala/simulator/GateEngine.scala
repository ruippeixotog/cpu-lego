package simulator

import core.*

/** An [[Engine]] adapter over the functional [[GateProcessor]].
  *
  * The gate-level simulation itself stays purely functional: every `GateProcessor` operation returns a new processor,
  * and this adapter just swaps the current one in.
  */
final class GateEngine(private var p: GateProcessor) extends Engine {

  def set(port: Port, value: Option[Boolean]): Unit = p = p.set(port, value)

  def set(bus: Ports, values: Seq[Boolean]): Unit = p = p.set(bus, values)

  def release(bus: Ports): Unit = p = p.release(bus)

  def get(port: Port): Option[Boolean] = p.get(port)

  def get(bus: Ports): Vector[Option[Boolean]] = p.get(bus)

  override def readBits(bus: Ports): Long = p.readBits(bus)

  override def floatingMask(bus: Ports): Long = p.floatingMask(bus)

  override def setBits(bus: Ports, bits: Long): Unit = p = p.setBits(bus, bits)

  override def releaseBits(bus: Ports): Unit = p = p.releaseBits(bus)

  def runTo(deadline: Long): Unit = p = p.runTo(deadline)

  def step(): Unit = p = p.step()

  def tick: Long = p.tick

  def faults: Seq[Fault] = p.faults

  def snapshot: EngineState = p

  def watch(port: Port)(callback: Option[Boolean] => Unit): Unit =
    p = p.watch(port) { q =>
      callback(q.get(port)); q
    }

  def watch(bus: Ports)(callback: BusUpdate => Unit): Unit =
    p = p.watch(bus)(callback)

  def attach(device: Device): DeviceHandle = {
    p = p.attach(device)
    new GateDeviceHandle(this, device)
  }

  private[simulator] def detachDevice(device: Device): Unit =
    p = p.detach(device)
}

/** A [[DeviceHandle]] over a [[GateEngine]]: detaching swaps the engine's processor for one without the device. */
private final class GateDeviceHandle(engine: GateEngine, device: Device) extends DeviceHandle {
  def detach(): Unit = engine.detachDevice(device)
}
