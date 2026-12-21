package component

import component.BuilderAPI.*
import core.*

/** A synchronous clock domain: one shared two-phase clock generator for the kit's storage elements.
  *
  * `resetSync` is the active-High reset, synchronised from [[clockDomain]]'s `resetN` pin; `Low` when the domain has no
  * reset pin.
  */
case class ClockDomain(clkM: Port, clkS: Port, resetSync: Port)

/** Builds a [[ClockDomain]] from `clk`: one shared [[nonOverlapClock]] plus a two-flip-flop reset synchroniser on the
  * active-low `resetN` pin (no pin by default: `resetSync` is `Low` and no synchroniser is built).
  *
  * Asserting `resetN` (Low) asserts `resetSync` immediately; on release, the de-asserted level takes two rising clock
  * edges to propagate, so every flip-flop in the domain sees the release on the same clock edge. Wire `resetSync` to
  * [[reg]]'s `syncReset`.
  *
  * Use the asynchronous reset for power-on reset only. Everything else — including resets raised while the machine is
  * running — must use the synchronous `syncReset` of [[reg]]: releasing an asynchronous reset near a clock edge can
  * otherwise leave different flip-flops resetting on different edges.
  */
def clockDomain(clk: Port, resetN: Option[Port] = None): Spec[ClockDomain] = newSpec {
  val (clkM, clkS) = nonOverlapClock(clk)
  val resetSync = resetN match {
    case None => Low
    case Some(pin) =>
      val (s1, _) = dLatchWithPhases(High, clkM, clkS, clear = pin)
      val (s2, _) = dLatchWithPhases(s1, clkM, clkS, clear = pin)
      not(s2)
  }
  ClockDomain(clkM, clkS, resetSync)
}

/** `sel ? ifHigh : ifLow` per bit. */
private def select[N <: Int](sel: Port, ifHigh: Bus[N], ifLow: Bus[N]): Spec[Bus[N]] = newSpec {
  orB(andB(ifHigh, sel), andB(ifLow, not(sel)))
}

/** The bits of `value` as constant ports, `width` of them (`bits(0)` is the LSB).
  *
  * Bits at or above 64 are `Low`: a `Long` has no bits there, so widths past 63 still build.
  */
private def constBits[N <: Int](width: N, value: Long): Bus[N] =
  Bus.tabulate(width)(i => if (i < 64 && ((value >>> i) & 1L) != 0) High else Low)

/** A synchronous register: captures `d` on the rising edge of the domain clock.
  *
  * The enable is a load multiplexer (`q' = en ? d : q`) sampled by the flip-flop — it never gates the clock. The
  * synchronous reset wins over the enable (`q' = syncReset ? resetBit : (en ? d : q)`), with each bit resetting to the
  * corresponding bit of `resetValue`. For the asynchronous (power-on) reset, pass the domain's `resetSync` as
  * `syncReset`.
  *
  * Timing contract: `d`, `en` and `syncReset` must be stable around the rising clock edge.
  */
def reg[N <: Int](d: Bus[N], en: Port = High, syncReset: Port = Low, resetValue: Long = 0)(using
    dom: ClockDomain
): Spec[Bus[N]] = newSpec {
  val qs = newBus(d.length)
  val next = select(syncReset, constBits(d.length, resetValue), select(en, d, qs))
  val out = next.map(bit => dLatchWithPhases(bit, dom.clkM, dom.clkS)._1)
  out ~> qs
  out
}

/** A synchronous binary counter: every bit is clocked by the domain clock — no ripple.
  *
  * With `en` High, each rising edge advances the count by one (wrapping around); with `en` Low the count holds. A High
  * `load` synchronously loads `loadValue` on the rising edge, winning over both counting and `en`.
  *
  * The counter powers up unset like any flip-flop: drive `load` (wired to the domain's `resetSync` for power-on reset)
  * to reach a known state.
  *
  * Timing contract: `en`, `load` and the domain clock follow the [[reg]] contract.
  */
def syncCounter(width: Int, en: Port = High, load: Port = Low, loadValue: Long = 0)(using
    dom: ClockDomain
): Spec[Bus[width.type]] = newSpec {
  assert(width >= 0, s"syncCounter width must be non-negative, got $width")
  val qs = newBus(width)

  // carry into bit i is the AND of qs(0) .. qs(i-1); bit i toggles when its carry is High.
  val (toggled, _) = qs.mapAccum(High: Port) { (carry, q) => (xor(q, carry), and(carry, q)) }
  val out = reg(toggled, en, syncReset = load, resetValue = loadValue)
  out ~> qs
  out
}

/** A synchronous shift register.
  *
  * On each rising clock edge with `en` High, every bit takes its neighbour's value: toward the MSB when `dir` is Low
  * (`in` enters at bit 0), toward the LSB when `dir` is High (`in` enters at the top bit). With `en` Low the contents
  * hold.
  *
  * Like any flip-flop it powers up unset: shift in `width` known bits (or hold `en` Low and accept the unknown initial
  * contents) to reach a known state.
  *
  * Timing contract: `in`, `en`, `dir` and the domain clock follow the [[reg]] contract.
  */
def shiftReg(width: Int, in: Port, en: Port = High, dir: Port = Low)(using
    dom: ClockDomain
): Spec[Bus[width.type]] =
  newSpec {
    assert(width >= 0, s"shiftReg width must be non-negative, got $width")
    val qs = newBus(width)
    val out = reg(select(dir, qs.shiftDown(1, in), qs.shiftUp(1, in)), en)
    out ~> qs
    out
  }

/** A multi-port register file: `2^A` registers of `W` bits, one combinational read output per address in `readAddrs`.
  *
  * Reads are multiplexers selected by each read address, so a read output follows its address combinationally and shows
  * the register's current contents — during a write to the same register, the old value until the clock edge captures
  * the new one. The write is synchronous: on the rising edge of the domain clock, the register selected by `writeAddr`
  * captures `writeData` when `writeEn` is High, and every other register holds. The write enable is sampled by the
  * registers, never gating a clock.
  *
  * `writeEnLo`/`writeEnHi` are per-byte write enables for 16-bit registers (bits 0–7 and 8–15): a half captures only
  * when `writeEn`, the address decode and its byte enable are all High. A half with no byte enable follows `writeEn`
  * alone; giving either byte enable requires `writeData` to be 16 bits wide.
  *
  * Like any flip-flop the registers power up unset: write a register before reading a known value from it.
  *
  * Timing contract: `writeAddr`, `writeData`, `writeEn` and the byte enables follow the [[reg]] contract.
  */
def regFile[W <: Int, A <: Int](
    readAddrs: Seq[Bus[A]],
    writeAddr: Bus[A],
    writeData: Bus[W],
    writeEn: Port,
    writeEnLo: Option[Port] = None,
    writeEnHi: Option[Port] = None
)(using dom: ClockDomain): Spec[Seq[Bus[W]]] = newSpec {
  assert(writeAddr.length <= 30, s"regFile address width must be at most 30, got ${writeAddr.length}")
  assert(
    writeEnLo.isEmpty && writeEnHi.isEmpty || writeData.length == 16,
    s"regFile byte enables need a 16-bit writeData, got ${writeData.length} bits"
  )

  // One decoder for the write side: select i is High exactly when `writeEn` is High and
  // `writeAddr == i`, which is register i's enable. Each read port likewise shares one decoder across its bits.
  val regs = decoder(writeAddr, writeEn).ports.map { sel =>
    if (writeEnLo.isEmpty && writeEnHi.isEmpty) reg(writeData, sel)
    else {
      val data = Bus.sized[16](16)(writeData.ports)
      val lo = reg(data.take(8), writeEnLo.fold(sel)(and(sel, _)))
      val hi = reg(data.drop(8), writeEnHi.fold(sel)(and(sel, _)))
      Bus.sized[W](writeData.length)(lo.ports ++ hi.ports)
    }
  }
  readAddrs.map(addr => oneHotMux(regs, decoder(addr, High)))
}
