package computer.sap1

import component.*
import component.BuilderAPI.*
import component.sap1.*
import component.sap1.ControlBus.Bit.*
import computer.sap1.Instr.*
import core.*
import simulator.*
import testkit.*
import util.Implicits.*

/** A RAM chip as a [[Device]]: a combinational-read memory that answers on the bus after a propagation delay. While
  * `we` is high it writes the data bus into the addressed word; while `ce` is high and `we` is low it drives the
  * addressed word onto the data bus; otherwise it releases the bus. Words with a floating address or data bit are never
  * written, and a floating address is never driven.
  */
class RamDevice(addr: Ports, data: Ports, we: Port, ce: Port) extends Device {
  private val mem = Array.fill(1 << addr.length)(0)

  def onAttach(ctx: DeviceContext): Unit = {
    ctx.onChange(addr*)(respond(ctx))
    ctx.onChange(data*)(respond(ctx))
    ctx.onChange(we)(respond(ctx))
    ctx.onChange(ce)(respond(ctx))
    respond(ctx)
  }

  private def respond(ctx: DeviceContext): Unit =
    if (ctx.read(we) == Some(true)) {
      for {
        address <- readWord(ctx, addr)
        word <- readWord(ctx, data)
      } mem(address) = word
      releaseData(ctx)
    } else if (ctx.read(ce) == Some(true)) {
      readWord(ctx, addr) match {
        case Some(address) =>
          data.zipWithIndex.foreach { case (port, i) => ctx.drive(port, Some(((mem(address) >> i) & 1) == 1)) }
        case None => releaseData(ctx)
      }
    } else releaseData(ctx)

  /** The bus value, bit `i` from bus port `i`, or `None` when any port floats. */
  private def readWord(ctx: DeviceContext, bus: Ports): Option[Int] =
    bus.zipWithIndex.foldLeft(Option(0)) { case (acc, (port, i)) =>
      for {
        value <- acc
        bit <- ctx.read(port)
      } yield if (bit) value | (1 << i) else value
    }

  private def releaseData(ctx: DeviceContext): Unit =
    data.foreach(port => ctx.release(port))
}

/** The SAP-1 with its gate-level RAM replaced by exposed RAM-side ports: the address bus, the system bus, and the RAM
  * chip-enable. The programmer's data bus joins the system bus group, so programming writes through the bus a RAM chip
  * would see. The program counter is disconnected from the bus while programming: it would otherwise drive the bus
  * against the programmer. Execution with programming off is unchanged.
  */
def sap1WithRamPorts(clkSig: Port, clr: Port, ramIn: Input): Spec[(Port, Bus[8], Bus[4], Bus[8], Port)] = newSpec {
  val bus = newBus(8)

  val instr = newBus(4)
  val hlt = andM(instr*)
  val clk = component.sap1.clock(clkSig, clr, hlt)
  val con = sequencer(instr, clk, clr)

  instrRegister(bus, con(Li), clk, clr, con(Ei)) ~> instr

  progCounter(bus, con(Cp), not(clk), clr, and(con(Ep), not(ramIn.prog)))

  val mOut = inputAndMar(bus, con(Lm), ramIn, clk)
  val ramCe = and(con(Ce), not(ramIn.prog))

  val aOut = accumulator(bus, clk, con(La), con(Ea))
  val bOut = register(bus, con(Lb), clk)
  alu(bus, aOut, bOut, con(Su), con(Eu))

  val oOut = register(bus, con(Lo), clk)
  (hlt, oOut, mOut, bus, ramCe)
}

class RamDeviceSap1Spec extends BaseSpec {

  // 10 + 14 + 18 - 20 = 22
  val prog: List[MemEntry] = List(
    LDA(9),
    ADD(10),
    ADD(11),
    SUB(12),
    OUT,
    HLT,
    Data(0),
    Data(0),
    Data(0),
    Data(10),
    Data(14),
    Data(18),
    Data(20)
  )

  "A SAP-1 with a RAM device" should {

    "run the demo program to out = 22" in {
      val (sim, out) = runDeviceSap1(prog)
      sim.get(out).sequence.map(_.toSignedInt) must beEqualTo(Some(22))
    }
  }

  "A RAM device" should {

    "write the word when attached with we already high" in {
      val addr = Vector(new Port, new Port)
      val data = Vector.fill(8)(new Port)
      val we, ce = new Port
      val ram = new RamDevice(addr, data, we, ce)
      val attached = GateProcessor
        .setup(Circuit(Nil, Nil).withPins(boardPins(addr ++ data ++ Seq(we, ce))), Config.default, Map.empty)
        .set(addr, 1.toBoolVec(2))
        .set(data, 42.toBoolVec(8))
        .set(we, true)
        .set(ce, false)
        .run()
        .attach(ram)
        .run()
      val released = data.foldLeft(attached)((s, p) => s.unset(p)).run()
      val read = released.set(we, false).set(ce, true).run()
      read.get(data).sequence.map(_.toInt) must beEqualTo(Some(42))
    }

    "drive the bus when attached with ce already high" in {
      val addr = Vector(new Port, new Port)
      val data = Vector.fill(8)(new Port)
      val we, ce = new Port
      val ram = new RamDevice(addr, data, we, ce)
      val attached = GateProcessor
        .setup(Circuit(Nil, Nil).withPins(boardPins(addr ++ data ++ Seq(we, ce))), Config.default, Map.empty)
        .set(addr, 1.toBoolVec(2))
        .set(we, false)
        .set(ce, true)
        .run()
        .attach(ram)
        .run()
      attached.get(data).sequence.map(_.toInt) must beEqualTo(Some(0))
    }
  }

  /** Functional harness for the device SAP-1: program the RAM device and toggle the clock to quiescence until the
    * program halts. Mirrors the gate-level harness, with the RAM device attached from power-on.
    */
  private def runDeviceSap1(prog: List[MemEntry]): (GateProcessor, Bus[8]) = {
    val ramIn = {
      val progP, write = newPort()
      val addr = newBus(4)
      val data = newBus(8)
      Input(progP, write, addr, data)
    }

    val clkSig, clr = newPort()
    val ((hlt, out, mOut, bus, ramCe), comp) = buildComponent { sap1WithRamPorts(clkSig, clr, ramIn) }

    val addrD = newBus(4)
    val dataD = newBus(8)
    val weD, ceD = newPort()
    val extraWires =
      (addrD.zip(mOut) ++ dataD.zip(bus) ++ dataD.zip(ramIn.data) ++ List(weD -> ramIn.write, ceD -> ramCe)).toList
    val ram = new RamDevice(addrD, dataD, weD, ceD)

    def load(sim: GateProcessor, prog: List[MemEntry], addr: Int = 0): GateProcessor =
      prog match {
        case entry :: rest =>
          load(
            sim
              .set(ramIn.prog, true)
              .set(ramIn.addr, addr.toBoolVec(4))
              .set(
                ramIn.data,
                entry match {
                  case instr: Instr => instr.repr
                  case Data(value) => value.toBoolVec(8)
                }
              )
              .run()
              .set(ramIn.write, true)
              .run()
              .set(ramIn.write, false)
              .run(),
            rest,
            addr + 1
          )
        case Nil =>
          // Release the programmer's data bus: its ports share the system bus group, so leaving them driven
          // would contend with the RAM device on every read during execution.
          ramIn.data.ports.foldLeft(sim.set(ramIn.prog, false)) { (s, p) => s.unset(p) }.run()
      }

    // The RAM device's ports and the board-level ports the harness drives and reads are pins of the flattened
    // circuit, and the harness runs in strict mode.
    val boardPorts =
      addrD.ports ++ dataD.ports ++ ramIn.addr.ports ++ ramIn.data.ports ++ out.ports ++
        Seq(weD, ceD, clkSig, clr, ramIn.prog, ramIn.write, hlt)
    val circuit = Circuit(comp, extraWires).withPins(boardPins(boardPorts))
    val portNames = Index(comp).ports.map { case (name, port) => port -> name }.toMap
    var sim = load(
      GateProcessor
        .setup(circuit, Config.default, portNames, strict = true)
        .attach(ram)
        .set(clkSig, false)
        .set(clr, false)
        .run()
        .set(clr, true)
        .run(),
      prog
    )
    while (sim.get(hlt) != Some(true))
      sim = sim.toggle(clkSig).run().toggle(clkSig).run()
    (sim, out)
  }
}
