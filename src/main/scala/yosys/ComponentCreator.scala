package yosys

import java.nio.file.{Files, Path}

import scala.collection.mutable
import scala.sys.process.*

import component.*
import component.BuilderAPI.*
import core.*
import yosys.Design.Direction as DesignDirection

case class ComponentCreator(design: Design) {

  def create(moduleName: String, inPorts: Map[String, Port | Ports]): Spec[Map[String, Port | Ports]] = {
    val env = summon[BuilderEnv]
    val module = design.modules(moduleName)
    val portReg = mutable.Map[Int | String, Port]("0" -> Low, "1" -> High)

    val visibleNets = ComponentCreator.visibleNets(module)

    // First visible net naming a bit wins, for debuggable wire-port names.
    val netNamesByBit: Map[Int, String] =
      visibleNets.foldLeft(Map.empty[Int, String]) { case (byBit, (name, bits)) =>
        bits.foldLeft(byBit)((acc, bit) => if (acc.contains(bit)) acc else acc + (bit -> name))
      }

    // Wire port for a net bit, named from the netnames when the bit has a visible name.
    def netPort(bit: Int | String): Port =
      portReg.getOrElseUpdate(
        bit,
        bit match {
          case b: Int =>
            netNamesByBit.get(b).fold(new Port())(n => BuilderAPIMacros.NamedPort(Some(moduleName), n))
          case _ => new Port()
        }
      )

    // Register visible nets as named ports (no direction: they are internal, not boundary), so the
    // Index and future fault/lint reports show RTL-meaningful names. Each bus keeps its netname's
    // declared width and bit order, aliases included. Boundary ports registered below take
    // precedence on name collisions.
    visibleNets.foreach { case (name, bits) =>
      val ports = bits.map(netPort)
      if (ports.length == 1) env.register(name, ports.head, None)
      else env.register(name, ports, None)
    }

    inPorts.foreach { case (name, p) =>
      val dir = module.ports(name).direction match {
        case DesignDirection.Input => Direction.Input
        case DesignDirection.Output => Direction.Output
        case DesignDirection.Inout => Direction.Inout
      }
      env.register(name, p, Some(dir))
    }

    inPorts.foreach {
      case (name, p: Port) =>
        // println(s"[in] Connecting $name to ${module.ports(name).bits.head}")
        p ~> netPort(module.ports(name).bits.head)
      case (name, p: Ports) =>
        module.ports(name).bits.zipWithIndex.foreach { (bit, i) => p(i) ~> netPort(bit) }
    }

    val components = module.cells.map { case (compName, cell) =>
      val portDirs =
        if (cell.portDirections.nonEmpty) cell.portDirections
        else ComponentCreator.knownPortDirections(cell.`type`)

      val cellInPorts = portDirs
        .filter(_._2 != DesignDirection.Output)
        .map { case (name, _) =>
          name -> (cell.connections(name) match {
            case Vector(bit) => netPort(bit)
            case bits => bits.map(netPort)
          })
        }

      val outPorts = createFromType(compName, cell, cellInPorts)

      outPorts.foreach {
        case (name, p: Port) =>
          // println(s"[comp $compName] Connecting $name to ${cell.connections(name).head}")
          p ~> netPort(cell.connections(name).head)
        case (name, p: Ports) =>
          cell.connections(name).zipWithIndex.foreach { (bit, i) => p(i) ~> netPort(bit) }
      }
    }

    val outPorts = module.ports.toList.flatMap { case (name, port) =>
      port.direction match {
        case DesignDirection.Input =>
          None
        case DesignDirection.Output | DesignDirection.Inout =>
          val dir = if (port.direction == DesignDirection.Inout) Direction.Inout else Direction.Output
          val p = port.bits match {
            case Vector(bit) =>
              if (port.direction == DesignDirection.Inout) netPort(bit) else portReg(bit)
            case _ =>
              if (port.direction == DesignDirection.Inout) port.bits.map(netPort) else port.bits.map(portReg)
          }
          Some((name, dir, p))
      }
    }
    outPorts.foreach { case (name, dir, p) => env.register(name, p, Some(dir)) }
    outPorts.map { case (name, _, p) => name -> p }.toMap
  }

  def orNot(in1: Port, in2: Port): Spec[Port] = newSpec {
    or(in1, not(in2))
    // nand(not(in1), in2)
  }

  def andNot(in1: Port, in2: Port): Spec[Port] = newSpec {
    and(in1, not(in2))
  }

  private def createFromType(
      compName: String,
      cell: Design.Cell,
      inPorts: Map[String, Port | Ports]
  ): Spec[Map[String, Port | Ports]] = {
    // https://yosyshq.readthedocs.io/projects/yosys/en/0.32/CHAPTER_CellLib.html
    // Semantics below transcribed from techlibs/common/simcells.v.
    def inPort(name: String): Port = inPorts(name).asInstanceOf[Port]
    def inPortsOf(names: String): Vector[Port] = names.map(c => inPort(c.toString)).toVector
    // Cell types instantiated directly in Verilog keep Yosys's backslash escape (e.g. `\$_TBUF_`).
    cell.`type`.stripPrefix("\\") match {
      case "$_AND_" =>
        Map("Y" -> and(inPort("A"), inPort("B")))
      case "$_ANDNOT_" =>
        Map("Y" -> andNot(inPort("A"), inPort("B")))
      case "$_AOI3_" =>
        Map("Y" -> not(or(and(inPort("A"), inPort("B")), inPort("C"))))
      case "$_AOI4_" =>
        Map(
          "Y" -> not(
            or(and(inPort("A"), inPort("B")), and(inPort("C"), inPort("D")))
          )
        )
      case "$_BUF_" =>
        Map("Y" -> inPort("A"))
      case "$_MUX_" =>
        Map("Y" -> mux(Bus(inPort("A"), inPort("B")), Bus(inPort("S"))))
      case "$_MUX4_" =>
        Map("Y" -> mux(Bus.of(4)(inPortsOf("ABCD")), Bus.of(2)(inPortsOf("ST"))))
      case "$_MUX8_" =>
        Map("Y" -> mux(Bus.of(8)(inPortsOf("ABCDEFGH")), Bus.of(3)(inPortsOf("STU"))))
      case "$_MUX16_" =>
        Map("Y" -> mux(Bus.of(16)(inPortsOf("ABCDEFGHIJKLMNOP")), Bus.of(4)(inPortsOf("STUV"))))
      case "$_NAND_" =>
        Map("Y" -> nand(inPort("A"), inPort("B")))
      case "$_NMUX_" =>
        Map("Y" -> not(mux(Bus(inPort("A"), inPort("B")), Bus(inPort("S")))))
      case "$_NOR_" =>
        Map("Y" -> nor(inPort("A"), inPort("B")))
      case "$_NOT_" =>
        Map("Y" -> not(inPort("A")))
      case "$_OAI3_" =>
        Map("Y" -> not(and(or(inPort("A"), inPort("B")), inPort("C"))))
      case "$_OAI4_" =>
        Map(
          "Y" -> not(
            and(or(inPort("A"), inPort("B")), or(inPort("C"), inPort("D")))
          )
        )
      case "$_OR_" =>
        Map("Y" -> or(inPort("A"), inPort("B")))
      case "$_ORNOT_" =>
        Map("Y" -> orNot(inPort("A"), inPort("B")))
      case "$_SR_PP_" =>
        Map("Q" -> norLatch(inPort("S"), inPort("R"))._1)
      case "$_TBUF_" =>
        // Tri-state buffer: several TBUFs driving one net form a normal shared bus, which the
        // wire group resolves (at most one driver enabled at a time).
        Map("Y" -> switch(inPort("A"), inPort("E")))
      case "$tribuf" =>
        // WIDTH-bit tri-state buffer: one switch per A/Y bit pair, sharing E.
        inPorts("A") match {
          case a: Port => Map("Y" -> switch(a, inPort("E")))
          case a: Ports => Map("Y" -> a.map(switch(_, inPort("E"))))
        }
      case "$_DFF_P_" =>
        Map("Q" -> dLatch(inPort("D"), inPort("C"))._1)
      case "$_DFFSR_PNN_" =>
        Map(
          "Q" -> dLatch(
            inPort("D"),
            inPort("C"),
            inPort("R"),
            inPort("S")
          )._1
        )
      case "$_XNOR_" =>
        Map("Y" -> xnor(inPort("A"), inPort("B")))
      case "$_XOR_" =>
        Map("Y" -> xor(inPort("A"), inPort("B")))
      case m if !m.startsWith("$") =>
        // Submodule instance: keep it as a named subcomponent (unless its name is hidden) so the
        // Index and future fault/lint reports show RTL-meaningful paths.
        if (cell.hideName == 1) create(m, inPorts)
        else {
          val outerEnv = summon[BuilderEnv]
          val innerSpec: Spec[Map[String, Port | Ports]] = create(m, inPorts)
          val (subOut, subComp) = buildComponent(Some(compName), innerSpec)
          outerEnv.add(compName, subComp)
          subOut
        }
      case _ =>
        val src = cell.attributes.get("src").map(s => s", src $s").getOrElse("")
        throw new IllegalArgumentException(s"Unsupported component type: ${cell.`type`} (cell $compName$src)")
    }
  }
}

object ComponentCreator {

  /** The module's visible nets as (display name, bits) pairs, in the order `create` registers them: sorted by net name
    * for determinism, hidden names (`hide_name: 1`) skipped, the display name preferring the `hdlname` attribute, and
    * only the first net of each display name kept. Bits keep the netname's declared order.
    */
  private[yosys] def visibleNets(module: Design.Module): List[(String, Vector[Int])] = {
    val seenNames = mutable.Set[String]()
    module.netnames.toList.sortBy(_._1).flatMap { case (name, net) =>
      val display = net.attributes.get("hdlname").getOrElse(name)
      if (net.hideName != 1 && net.bits.forall(_.isInstanceOf[Int]) && seenNames.add(display))
        Some(display -> net.bits.collect { case bit: Int => bit })
      else None
    }
  }

  /** Port directions for the cell types `createFromType` maps, whose JSON omits `port_directions` when instantiated
    * directly in Verilog rather than produced by techmap (e.g. `$_TBUF_`). Unknown types map to empty, and
    * `createFromType` then throws naming the type.
    */
  private def knownPortDirections(cellType: String): Map[String, Design.Direction] = {
    def dirs(ins: String, outs: String): Map[String, Design.Direction] =
      ins.map(c => c.toString -> Design.Direction.Input).toMap ++
        outs.map(c => c.toString -> Design.Direction.Output)
    cellType.stripPrefix("\\") match {
      case "$_AND_" | "$_ANDNOT_" | "$_NAND_" | "$_NOR_" | "$_OR_" | "$_ORNOT_" | "$_XNOR_" | "$_XOR_" =>
        dirs("AB", "Y")
      case "$_AOI3_" | "$_OAI3_" => dirs("ABC", "Y")
      case "$_AOI4_" | "$_OAI4_" => dirs("ABCD", "Y")
      case "$_BUF_" | "$_NOT_" => dirs("A", "Y")
      case "$_MUX_" | "$_NMUX_" => dirs("ABS", "Y")
      case "$_MUX4_" => dirs("ABCDST", "Y")
      case "$_MUX8_" => dirs("ABCDEFGHSTU", "Y")
      case "$_MUX16_" => dirs("ABCDEFGHIJKLMNOPSTUV", "Y")
      case "$_SR_PP_" => dirs("SR", "Q")
      case "$_TBUF_" | "$tribuf" => dirs("AE", "Y")
      case "$_DFF_P_" => dirs("DC", "Q")
      case "$_DFFSR_PNN_" => dirs("DCRS", "Q")
      case _ => Map.empty
    }
  }

  def fromVerilog(vFile: Path): ComponentCreator = {
    val tmpDir = Files.createTempDirectory("cpu-lego")
    val jsonFile = tmpDir.resolve("out.json")

    Files.writeString(
      tmpDir.resolve("script.ys"),
      s"""
      | read_verilog "${vFile.toAbsolutePath}"
      | proc; opt
      | fsm; opt 
      | memory; opt 
      | techmap; opt
      | dfflegalize -cell $$_SR_PP_ x -cell $$_DFF_P_ x -cell $$_DFFSR_PNN_ x
      | clean
      | write_json "${jsonFile.toAbsolutePath}"
    """.stripMargin
    )

    val procLogger = ProcessLogger(_ => ())
    Process("yosys -p 'script script.ys'", tmpDir.toFile).!(procLogger) match {
      case 0 => // Success
      case _ => throw new RuntimeException(s"Yosys failed to process $vFile")
    }
    fromYosysJsonFile(jsonFile)
  }

  def fromYosysJsonFile(jsonFile: Path): ComponentCreator =
    ComponentCreator(Design.fromJsonFile(jsonFile))
}
