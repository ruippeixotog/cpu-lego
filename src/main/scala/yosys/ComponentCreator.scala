package yosys

import java.nio.file.{Files, Path}

import scala.collection.mutable
import scala.sys.process.*

import component.*
import component.BuilderAPI.*
import core.*
import yosys.Design.Direction as DesignDirection

case class ComponentCreator(design: Design) {

  /** Builds module `moduleName`, wiring `inPorts` to its input ports and returning its output ports.
    *
    * Sequential cells map onto the synchronous kit: every flip-flop on the same clock net shares one [[ClockDomain]]
    * (one phase generator per clock, not per bit), the enable is [[reg]]'s load multiplexer, and asynchronous set/reset
    * pins drive [[reg]]'s asynchronous overrides. `$_DFFSR_PPP_` implements the simcells.v priority exactly: reset wins
    * over set when both are asserted. `$_SR_PP_` latches stay [[norLatch]]es: both inputs High drives `Q` Low (reset
    * wins, as in simcells.v), but releasing both at the same instant is forbidden — release one at a time.
    *
    * `init` values power up unset like any flip-flop; they are applied by the designated `resetPin` (active Low):
    * assert it, clock the design once so every flip-flop with an `init` value captures it, then release it. Latches
    * with an `init` value are forced to it for as long as `resetPin` is asserted. A design with `init` values and no
    * `resetPin` fails here instead of silently powering up unset.
    */
  def create(
      moduleName: String,
      inPorts: Map[String, Port | Ports],
      resetPin: Option[Port] = None
  ): Spec[Map[String, Port | Ports]] = {
    val env = summon[BuilderEnv]
    inPorts.foreach(env.register(_, _, Some(Direction.Input)))

    val module = design.modules(moduleName)
    val portReg = mutable.Map[Int | String, Port]("0" -> Low, "1" -> High) // .withDefault(_ => new Port())

    inPorts.foreach {
      case (name, p: Port) =>
        // println(s"[in] Connecting $name to ${module.ports(name).bits.head}")
        p ~> portReg.getOrElseUpdate(module.ports(name).bits.head, new Port())
      case (name, p: Ports) =>
        module.ports(name).bits.zipWithIndex.foreach { (bit, i) => p(i) ~> portReg.getOrElseUpdate(bit, new Port()) }
    }

    val initByBit = ComponentCreator.initValues(module)
    def initOf(cell: Design.Cell): Option[Boolean] =
      cell.connections.get("Q").flatMap(_.headOption).collect { case bit: Int => bit }.flatMap(initByBit.get)

    // Flip-flops with an init value need the domain's reset synchroniser; other
    // domains build none.
    val resetClockPorts = mutable.Set[Port]()
    module.cells.foreach { case (compName, cell) =>
      if (ComponentCreator.SequentialCells.contains(cell.`type`)) {
        initOf(cell).foreach { init =>
          if (resetPin.isEmpty)
            throw new IllegalArgumentException(
              s"Cell $compName (${cell.`type`}) has init value ${if (init) 1 else 0} but no reset pin was given: " +
                "pass resetPin to create so the init value is applied at power-on"
            )
          if (ComponentCreator.FlipFlopCells.contains(cell.`type`))
            resetClockPorts += portReg.getOrElseUpdate(cell.connections("C").head, new Port())
        }
      }
    }

    val domains = mutable.Map[Port, ClockDomain]()
    def domainFor(clk: Port): ClockDomain =
      domains.getOrElseUpdate(clk, clockDomain(clk, if (resetClockPorts.contains(clk)) resetPin else None))

    val components = module.cells.map { case (compName, cell) =>
      val inPorts = cell.portDirections
        .filter(_._2 != DesignDirection.Output)
        .map { case (name, dir) =>
          name -> (cell.connections(name) match {
            case Vector(bit) => portReg.getOrElseUpdate(bit, new Port())
            case bits => bits.map { b => portReg.getOrElseUpdate(b, new Port()) }
          })
        }

      val outPorts = createFromType(compName, cell, inPorts, initOf(cell), domainFor, resetPin)

      outPorts.foreach {
        case (name, p: Port) =>
          // println(s"[comp $compName] Connecting $name to ${cell.connections(name).head}")
          p ~> portReg.getOrElseUpdate(cell.connections(name).head, new Port())
        case (name, p: Ports) =>
          cell.connections(name).zipWithIndex.foreach { (bit, i) => p(i) ~> portReg.getOrElseUpdate(bit, new Port()) }
      }
    }

    val outPorts = module.ports.filter(_._2.direction == DesignDirection.Output).map { case (name, port) =>
      name -> (port.bits match {
        case Vector(bit) => portReg(bit)
        case _ => port.bits.map(portReg)
      })
    }
    outPorts.foreach(env.register(_, _, Some(Direction.Output)))
    outPorts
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
      inPorts: Map[String, Port | Ports],
      init: Option[Boolean],
      domainFor: Port => ClockDomain,
      resetPin: Option[Port]
  ): Spec[Map[String, Port | Ports]] = {
    // https://yosyshq.readthedocs.io/projects/yosys/en/0.32/CHAPTER_CellLib.html
    // Semantics below transcribed from techlibs/common/simcells.v.
    def inPort(name: String): Port = inPorts(name).asInstanceOf[Port]
    def inPortsOf(names: String): Vector[Port] = names.map(c => inPort(c.toString)).toVector

    def flipFlop(en: Port = High, asyncClear: Port = High, asyncPreset: Port = High): Spec[Port] = {
      val dom = domainFor(inPort("C"))
      given ClockDomain = dom
      reg(
        Bus(inPort("D")),
        en,
        syncReset = if (init.isDefined) dom.resetSync else Low,
        resetValue = if (init.contains(true)) 1 else 0,
        asyncClear = asyncClear,
        asyncPreset = asyncPreset
      )(0)
    }

    def latch(set: Port, reset: Port): Spec[Port] = {
      // An asserted reset pin forces the init value, winning over set/reset.
      val (s, r) = (init, resetPin) match {
        case (Some(true), Some(pin)) => (or(set, not(pin)), and(reset, pin))
        case (Some(false), Some(pin)) => (and(set, pin), or(reset, not(pin)))
        case _ => (set, reset)
      }
      norLatch(s, r)._1
    }

    cell.`type` match {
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
        Map("Q" -> latch(inPort("S"), inPort("R")))
      case "$_DLATCH_P_" =>
        val en = inPort("E")
        val d = inPort("D")
        Map("Q" -> latch(and(en, d), and(en, not(d))))
      case "$_DFF_P_" =>
        Map("Q" -> flipFlop())
      case "$_DFFE_PP_" =>
        Map("Q" -> flipFlop(en = inPort("E")))
      case "$_DFF_PP0_" =>
        Map("Q" -> flipFlop(asyncClear = not(inPort("R"))))
      case "$_DFF_PP1_" =>
        Map("Q" -> flipFlop(asyncPreset = not(inPort("R"))))
      case "$_DFFSR_PPP_" =>
        // Reset wins over set: the preset is gated off while R is asserted, so
        // both asserted clears instead of holding.
        Map(
          "Q" -> flipFlop(
            asyncClear = not(inPort("R")),
            asyncPreset = or(not(inPort("S")), inPort("R"))
          )
        )
      case "$_XNOR_" =>
        Map("Y" -> xnor(inPort("A"), inPort("B")))
      case "$_XOR_" =>
        Map("Y" -> xor(inPort("A"), inPort("B")))
      case m if !m.startsWith("$") =>
        create(m, inPorts, resetPin)
      case _ =>
        val src = cell.attributes.get("src").map(s => s", src $s").getOrElse("")
        throw new IllegalArgumentException(s"Unsupported component type: ${cell.`type`} (cell $compName$src)")
    }
  }
}

object ComponentCreator {

  private val FlipFlopCells: Set[String] =
    Set("$_DFF_P_", "$_DFFE_PP_", "$_DFF_PP0_", "$_DFF_PP1_", "$_DFFSR_PPP_")

  private val SequentialCells: Set[String] = FlipFlopCells ++ Set("$_SR_PP_", "$_DLATCH_P_")

  /** The `init` attribute of every net bit that has one: bit id to init value.
    *
    * The attribute is a binary string, most significant bit first, over the net's bits (least significant first);
    * `x`/`z` digits and constant bits carry no init value.
    */
  private def initValues(module: Design.Module): Map[Int, Boolean] = {
    val entries = module.netnames.values.toSeq.flatMap { net =>
      net.attributes.get("init").toSeq.flatMap { init =>
        if (init.length != net.bits.length)
          throw new IllegalArgumentException(
            s"init attribute '$init' does not match the ${net.bits.length} bits of its net"
          )
        net.bits.zipWithIndex.flatMap { case (bit, i) =>
          (bit, init(init.length - 1 - i)) match {
            case (b: Int, '0') => Some(b -> false)
            case (b: Int, '1') => Some(b -> true)
            case (_, 'x' | 'X' | 'z' | 'Z') => None
            case ("0" | "1", '0' | '1') => None
            case _ =>
              throw new IllegalArgumentException(s"Unsupported init attribute '$init'")
          }
        }
      }
    }
    entries.groupBy(_._1).map { case (bit, values) =>
      val distinct = values.map(_._2).distinct
      if (distinct.length > 1)
        throw new IllegalArgumentException(s"Conflicting init values for net bit $bit")
      bit -> distinct.head
    }
  }

  def fromVerilog(vFile: Path): ComponentCreator = {
    val tmpDir = Files.createTempDirectory("cpu-lego")
    val jsonFile = tmpDir.resolve("out.json")

    // The legalised sequential set, and why each cell is in it:
    //   $_SR_PP_     asynchronous set/reset latches
    //   $_DLATCH_P_  level-sensitive latches
    //   $_DFF_P_     plain positive-edge flip-flops
    //   $_DFFE_PP_   the enable is absorbed instead of a load mux per bit
    //   $_DFF_PP0_   asynchronous reset to 0
    //   $_DFF_PP1_   asynchronous set to 1
    //   $_DFFSR_PPP_ asynchronous set and reset (reset wins)
    // `01` keeps init values in the JSON for create's reset pin to apply.
    // Everything else (negative edge, synchronous set/reset, enable combined
    // with asynchronous pins) unmaps onto these cells plus combinational logic.
    Files.writeString(
      tmpDir.resolve("script.ys"),
      s"""
      | read_verilog "${vFile.toAbsolutePath}"
      | proc; opt
      | fsm; opt
      | memory; opt
      | techmap; opt
      | dfflegalize -cell $$_SR_PP_ 01 -cell $$_DLATCH_P_ 01 -cell $$_DFF_P_ 01 -cell $$_DFFE_PP_ 01 -cell $$_DFF_PP0_ 01 -cell $$_DFF_PP1_ 01 -cell $$_DFFSR_PPP_ 01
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
