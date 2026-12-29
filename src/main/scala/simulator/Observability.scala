package simulator

import core.*

/** A package pin of the top-level component: hierarchical name, direction, and the port itself. Bus pins are flattened,
  * one pin per bit, named `name[i]`.
  */
final case class Pin(name: String, direction: Option[Direction], port: Port)

/** A device touched a port that is not a pin. An [[IllegalArgumentException]] so synchronous attach rejects with the
  * documented exception type; the distinct class lets the live simulator tell a pin violation apart from other device
  * failures when the attach was queued. Engines reject a non-pin attach with this class (see [[Engine]]).
  */
final class PinViolation(message: String) extends IllegalArgumentException(message)

/** The pins-and-probes observability contract of an engine or sim.
  *
  * Pins are the guaranteed observation, drive and attach surface: the top-level component's named ports (plus any board
  * pins declared on a flat [[Circuit]]). Probes are internal ports declared at construction to stay observable for
  * debugging. In strict mode, host access (`get`/`set`/`watch`/`subscribe`) to a port that is neither a pin nor a probe
  * is rejected; without strict mode any port may be accessed, for debugging. Devices may only attach to pins in every
  * mode: probes are a host debugging exception, not a device attach point.
  *
  * Access is judged by net, not by port identity: a port wired to a pin's net is pin-accessible, exactly as probing
  * that net on a board would be. The [[High]] and [[Low]] constant ports are always accessible, like power and ground
  * rails.
  */
final class Observability private[simulator] (
    val pins: Vector[Pin],
    probes: Set[Port],
    strict: Boolean,
    circuit: Circuit
) {

  // Net representatives, not PortGroups: the pin check runs on every device read, and packed reads allocate nothing.
  private val pinRoots: Set[Port] = pins.map(pin => circuit.rootOf(pin.port)).toSet
  private val probeRoots: Set[Port] = probes.map(circuit.rootOf)

  /** Reject host access to a non-pin, non-probe port in strict mode; a no-op otherwise. */
  def checkObservable(port: Port): Unit =
    if (
      strict && !isConstant(port) && !pinRoots.contains(circuit.rootOf(port)) &&
      !probeRoots.contains(circuit.rootOf(port))
    )
      throw new IllegalArgumentException(s"port ${nameOf(port)} is internal; declare it as a probe")

  /** Reject a device touching a non-pin port, in every mode. */
  def checkDevicePin(port: Port): Unit =
    if (!isConstant(port) && !pinRoots.contains(circuit.rootOf(port)))
      throw new PinViolation(s"port ${nameOf(port)} is not a pin; devices may only attach to pins")

  /** The hierarchical name of the port's net, for error messages; unnamed nets fall back to an identity placeholder. */
  private def nameOf(port: Port): String =
    circuit.toNetlist
      .nameOf(circuit.toNetlist.netOf(port))
      .getOrElse(s"<${Integer.toHexString(System.identityHashCode(port))}>")

  private def isConstant(port: Port): Boolean = (port eq High) || (port eq Low)
}

object Observability {

  /** The observability contract for `circuit`: its pins, the declared `probes` (ports, or hierarchical names — a bus
    * name declares every bit), and whether strict mode rejects internal access. An unknown probe name is rejected at
    * construction.
    */
  def apply(
      circuit: Circuit,
      probes: Set[Port | String] = Set.empty[Port | String],
      strict: Boolean = false
  ): Observability = {
    val resolved = probes.flatMap {
      case port: Port => Set(port)
      case name: String => resolve(circuit, name)
    }
    new Observability(circuit.pins, resolved, strict, circuit)
  }

  /** The ports a probe name declares: the named port, or every bit of the named bus. */
  private def resolve(circuit: Circuit, name: String): Set[Port] = {
    val netlist = circuit.toNetlist
    def representative(net: Int): Port = netlist.ports(netlist.netRepresentative(net))
    netlist.names.get(name) match {
      case Some(net) => Set(representative(net))
      case None =>
        val bits = Iterator
          .from(0)
          .map(i => netlist.names.get(s"$name[$i]"))
          .takeWhile(_.isDefined)
          .flatten
          .toVector
        if (bits.isEmpty)
          throw new IllegalArgumentException(s"unknown probe '$name': no port or bus with that hierarchical name")
        bits.map(representative).toSet
    }
  }
}
