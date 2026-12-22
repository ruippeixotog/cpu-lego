package simulator

import core.*

/** A group of ports joined by wires: every port on the same net, named by a canonical representative port. */
case class PortGroup(root: Port)

/** A flattened circuit: the primitive components in depth-first order, the original wire pairs, the [[Netlist]] they
  * were built from, and the circuit's [[Pin]]s — the top-level component's named ports, plus any board pins declared
  * explicitly for a flat circuit.
  */
final class Circuit private (
    val components: List[BaseComponent],
    val wires: List[(Port, Port)],
    private val netlist: Netlist,
    val pins: Vector[Pin]
) {

  /** The flat netlist this circuit was built from. */
  def toNetlist: Netlist = netlist

  /** The net group `port` belongs to. Ports unknown to the circuit form singleton groups. */
  lazy val groupOf: Port => PortGroup =
    (port: Port) => PortGroup(rootOf(port))

  /** The canonical representative port of `port`'s net; ports unknown to the circuit represent themselves. */
  def rootOf(port: Port): Port = netlist.representativeOrSelf(port)

  /** Every port on the same net as `group.root`. */
  lazy val portsOf: PortGroup => Set[Port] =
    (group: PortGroup) => netlist.netPorts(group.root).getOrElse(Set(group.root))

  /** The same circuit with additional board pins declared: the ports devices may attach to on a flat circuit, or extra
    * attach points wired to a hierarchical circuit's nets.
    */
  def withPins(extra: Vector[Pin]): Circuit =
    new Circuit(components, wires, netlist, pins ++ extra)
}

object Circuit {

  /** Build from an already-flat component and wire list. A flat circuit has no top-level component, so it starts with
    * no pins; declare board pins with [[Circuit.withPins]].
    */
  def apply(components: List[BaseComponent], wires: List[(Port, Port)]): Circuit = {
    val netlist = Netlist.fromFlat(components, wires)
    new Circuit(components, wires, netlist, Vector.empty)
  }

  /** Flatten a component hierarchy. The traversal is iterative and linear; `components` come out in depth-first
    * traversal order and `wires` keep their original pairing (`extraWires` first).
    */
  def apply(root: Component, extraWires: List[(Port, Port)] = Nil): Circuit = {
    val (netlist, components, wires) = Netlist.parts(root, extraWires)
    new Circuit(components, wires, netlist, netlist.pins)
  }
}
