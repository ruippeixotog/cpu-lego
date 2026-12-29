package component

import component.BuilderAPI.*
import core.*
import org.scalacheck.Prop.forAll
import org.scalacheck.{Arbitrary, Gen}
import simulator.GateProcessor
import testkit.*
import util.Implicits.*

class MemorySpec extends BaseSpec with SequentialScenarios {

  given Arbitrary[Vector[LogicLevel]] = Arbitrary(
    for {
      n <- Gen.choose(1, 20)
      xs <- Gen.listOfN(n, summon[Arbitrary[LogicLevel]].arbitrary)
    } yield xs.toVector
  )

  "A latchClocked" should {

    "start unset" in {
      val ((q, nq), comp) = buildComponent { latchClocked(new Port, new Port, clock(100.ns)) }
      val sim = GateProcessor.setupAndRun(comp, Some(SimTime.Zero + 1.us))
      sim.get(q) must beNone
      sim.get(nq) must beNone
    }

    "remain unset while clk is Low" in {
      val ((q, nq), sim) = buildAndRun { latchClocked(High, Low, Low) }
      sim.get(q) must beNone
      sim.get(nq) must beNone
    }

    "be set to High when S is set to High and clk is High" in {
      val ((q, nq), sim) = buildAndRun { latchClocked(High, Low, High) }
      sim.get(q) must beSome(true)
      sim.get(nq) must beSome(false)
    }

    "be set unconditionally to High when preset is Low" in {
      val ((q, nq), sim) = buildAndRun { latchClocked(Low, High, Low, preset = Low) }
      sim.get(q) must beSome(true)
      sim.get(nq) must beSome(false)
    }

    "be set to Low when R is set to High and clk is High" in {
      val ((q, nq), sim) = buildAndRun { latchClocked(Low, High, High) }
      sim.get(q) must beSome(false)
      sim.get(nq) must beSome(true)
    }

    "be set unconditionally to Low when clear is Low" in {
      val ((q, nq), sim) = buildAndRun { latchClocked(High, Low, Low, clear = Low) }
      sim.get(q) must beSome(false)
      sim.get(nq) must beSome(true)
    }

    "retain its original value when both S and R are Low" in {
      val set, reset = new Port
      val ((q, nq), comp) = buildComponent { latchClocked(set, reset, clock(100.ns)) }

      def setInputs(s: Boolean, r: Boolean)(sim: GateProcessor) =
        sim.set(set, s).set(reset, r)

      runPlan(
        comp,
        50 -> { _.get(q) must beNone },
        150 -> setInputs(false, false),
        250 -> { _.get(q) must beNone },
        350 -> setInputs(true, false),
        375 -> { _.get(q) must beNone },
        450 -> { _.get(q) must beSome(true) },
        550 -> setInputs(false, false),
        650 -> { _.get(q) must beSome(true) },
        750 -> setInputs(false, true),
        775 -> { _.get(q) must beSome(true) },
        850 -> { _.get(q) must beSome(false) }
      )
    }

    "behave well under any combination of the above" in {
      val set, reset, clock = newPort()
      val ((q, nq), comp) = buildComponent { latchClocked(set, reset, clock) }

      var expectedQ = Option.empty[Boolean]

      SequentialScenario(comp)
        .withPorts(set, reset, clock -> true)
        .onStart { _ => expectedQ = None }
        .beforeAction {
          // ensure `set` and `reset` are not High at the same time
          case (sim, `set`, true, _) => sim.set(reset, false)
          case (sim, `reset`, true, _) => sim.set(set, false)
          case (sim, _, _, _) => sim
        }
        .whenHigh(clock) { sim =>
          expectedQ = (sim.get(set), sim.get(reset)) match {
            case (Some(true), _) => Some(true)
            case (_, Some(true)) => Some(false)
            case _ => expectedQ
          }
        }
        .check { sim =>
          sim.get(q) must beEqualTo(expectedQ)
          sim.get(nq) must beEqualTo(expectedQ.map(!_))
        }
        .run()
    }
  }

  "A nandLatch" should {

    "start unset" in {
      val ((q, nq), sim) = buildAndRun { nandLatch(new Port, new Port) }
      sim.get(q) must beNone
      sim.get(nq) must beNone
    }

    "set q high when set is driven low" in {
      val ((q, nq), sim) = buildAndRun { nandLatch(Low, High) }
      sim.get(q) must beSome(true)
      sim.get(nq) must beSome(false)
    }

    "set q low when reset is driven low" in {
      val ((q, nq), sim) = buildAndRun { nandLatch(High, Low) }
      sim.get(q) must beSome(false)
      sim.get(nq) must beSome(true)
    }

    "retain its value when both inputs are released" in {
      val set, reset = newPort()
      val ((q, nq), comp) = buildComponent { nandLatch(set, reset) }

      runPlan(
        comp,
        10 -> { _.set(set, Some(true)).set(reset, Some(true)) },
        20 -> { st => st.get(q) must beNone },
        30 -> { _.set(set, Some(false)) },
        40 -> { st => (st.get(q) must beSome(true)) and (st.get(nq) must beSome(false)) },
        50 -> { _.set(set, Some(true)) },
        60 -> { st => st.get(q) must beSome(true) },
        70 -> { _.set(reset, Some(false)) },
        80 -> { st => (st.get(q) must beSome(false)) and (st.get(nq) must beSome(true)) },
        90 -> { _.set(reset, Some(true)) },
        100 -> { st => st.get(q) must beSome(false) }
      )
    }
  }

  "A norLatch" should {

    "start unset" in {
      val ((q, nq), sim) = buildAndRun { norLatch(new Port, new Port) }
      sim.get(q) must beNone
      sim.get(nq) must beNone
    }

    "set q high when set is driven high" in {
      val ((q, nq), sim) = buildAndRun { norLatch(High, Low) }
      sim.get(q) must beSome(true)
      sim.get(nq) must beSome(false)
    }

    "set q low when reset is driven high" in {
      val ((q, nq), sim) = buildAndRun { norLatch(Low, High) }
      sim.get(q) must beSome(false)
      sim.get(nq) must beSome(true)
    }

    "retain its value when both inputs are released" in {
      val set, reset = newPort()
      val ((q, nq), comp) = buildComponent { norLatch(set, reset) }

      runPlan(
        comp,
        10 -> { _.set(set, Some(false)).set(reset, Some(false)) },
        20 -> { st => st.get(q) must beNone },
        30 -> { _.set(set, Some(true)) },
        40 -> { st => (st.get(q) must beSome(true)) and (st.get(nq) must beSome(false)) },
        50 -> { _.set(set, Some(false)) },
        60 -> { st => st.get(q) must beSome(true) },
        70 -> { _.set(reset, Some(true)) },
        80 -> { st => (st.get(q) must beSome(false)) and (st.get(nq) must beSome(true)) },
        90 -> { _.set(reset, Some(false)) },
        100 -> { st => st.get(q) must beSome(false) }
      )
    }
  }

  "A buffered" should {

    "pass the bus through when enable is High" in forAll { (ins: Vector[LogicLevel]) =>
      val (outs, sim) = buildAndRun { buffered(High)(ins) }
      sim.get(outs).sequence must beSome(ins.map(_.toBool))
    }

    "leave the bus floating when enable is Low" in forAll { (ins: Vector[LogicLevel]) =>
      val (outs, sim) = buildAndRun { buffered(Low)(ins) }
      foreach(outs) { out => sim.get(out) must beNone }
    }

    "leave the bus floating when enable is unset" in forAll { (ins: Vector[LogicLevel]) =>
      val (outs, sim) = buildAndRun { buffered(new Port)(ins) }
      foreach(outs) { out => sim.get(out) must beNone }
    }
  }

  "A dLatch" should {

    "start unset" in {
      val ((q, nq), comp) = buildComponent { dLatch(new Port, clock(100.ns)) }
      val sim = GateProcessor.setupAndRun(comp, Some(SimTime.Zero + 1.us))
      sim.get(q) must beNone
      sim.get(nq) must beNone
    }

    "be set to the input on positive edge trigger" in forAll { (in: LogicLevel) =>
      val ((q, nq), comp) = buildComponent { dLatch(in, clock(100.ns)) }
      val sim = GateProcessor.setupAndRun(comp, Some(SimTime.Zero + 250.ns))
      sim.get(q) must beSome(in.toBool)
      sim.get(nq) must beSome(!in.toBool)
    }

    "retain its original value outside positive edges" in {
      val in = new Port
      val ((q, nq), comp) = buildComponent { dLatch(in, clock(100.ns)) }

      runPlan(
        comp,
        25 -> { _.get(q) must beNone },
        50 -> { _.set(in, true) },
        75 -> { _.get(q) must beNone },
        150 -> { _.get(q) must beNone },
        250 -> { _.get(q) must beSome(true) },
        300 -> { _.set(in, false) },
        350 -> { _.get(q) must beSome(true) },
        450 -> { _.get(q) must beSome(false) }
      )
    }

    "behave well under any combination of the above" in {
      val d, clock = newPort()
      val ((q, nq), comp) = buildComponent { dLatch(d, clock) }

      var expectedQ = Option.empty[Boolean]

      SequentialScenario(comp)
        .withPorts(d, clock -> true)
        .onStart { _ => expectedQ = None }
        .onPosEdge(clock) { sim =>
          expectedQ = sim.get(d).orElse(expectedQ)
        }
        .check { sim =>
          sim.get(q) must beEqualTo(expectedQ)
          sim.get(nq) must beEqualTo(expectedQ.map(!_))
        }
        .run()
    }
  }

  "A jkFlipFlop" should {

    "start unset" in {
      val ((q, nq), comp) = buildComponent { jkFlipFlop(new Port, new Port, clock(100.ns), High) }
      val sim = GateProcessor.setupAndRun(comp, Some(SimTime.Zero + 1.us))
      sim.get(q) must beNone
      sim.get(nq) must beNone
    }

    "toggle the output when both inputs are High" in {
      val j, k, clear = newPort()
      val ((q, nq), comp) = buildComponent { jkFlipFlop(j, k, clock(100.ns), clear) }

      def setInput(set: Boolean, reset: Boolean)(sim: GateProcessor) =
        sim.set(j, set).set(k, reset)

      runPlan(
        comp,
        10 -> { _.set(clear, false) },
        20 -> { _.set(clear, true) },
        50 -> { _.get(q) must beSome(false) },
        50 -> setInput(true, false),
        75 -> { _.get(q) must beSome(false) },
        150 -> { _.get(q) must beSome(false) },
        250 -> { _.get(q) must beSome(true) },
        300 -> setInput(false, true),
        350 -> { _.get(q) must beSome(true) },
        450 -> { _.get(q) must beSome(false) },
        500 -> setInput(true, true),
        650 -> { _.get(q) must beSome(true) },
        850 -> { _.get(q) must beSome(false) }
      )
    }

    "behave as a JK flip-flop" in {
      val j, k, clk, clear = newPort()
      val ((q, nq), comp) = buildComponent { jkFlipFlop(j, k, clk, clear) }

      var expectedQ = Option.empty[Boolean]

      SequentialScenario(comp)
        .withPorts(j -> false, k -> false, clk -> true, clear -> false)
        .onStart { _ => expectedQ = Some(false) }
        .onPosEdge(clk) { sim =>
          expectedQ = (sim.get(j), sim.get(k)) match {
            case (Some(true), Some(false)) => Some(true)
            case (Some(false), Some(true)) => Some(false)
            case (Some(true), Some(true)) => expectedQ.map(!_)
            case _ => expectedQ
          }
        }
        .whenLow(clear) { _ => expectedQ = Some(false) }
        .check { sim =>
          sim.get(q) must beEqualTo(expectedQ)
          sim.get(nq) must beEqualTo(expectedQ.map(!_))
        }
        .run()
    }
  }

  "A register" should {

    "start unset" in forAll(Gen.choose(1, 20)) { n =>
      val ins = newBus(n)
      val (outs, comp) = buildComponent { register(ins, Low, clock(100.ns)) }
      val sim = GateProcessor.setupAndRun(comp, Some(SimTime.Zero + 1.us))
      foreach(outs) { out => sim.get(out) must beNone }
    }

    "remain unset while clk is Low" in forAll { (ins: Vector[LogicLevel]) =>
      val (outs, sim) = buildAndRun { register(ins, High, Low) }
      foreach(outs) { out => sim.get(out) must beNone }
    }

    "remain unset while load is Low" in forAll { (ins: Vector[LogicLevel]) =>
      val (outs, comp) = buildComponent { register(ins, Low, clock(100.ns)) }
      val sim = GateProcessor.setupAndRun(comp, Some(SimTime.Zero + 1.us))
      foreach(outs) { out => sim.get(out) must beNone }
    }

    "be set to the input on clock positive edge when load is High" in forAll { (ins: Vector[LogicLevel]) =>
      val (outs, comp) = buildComponent { register(ins, High, clock(100.ns)) }
      val sim = GateProcessor.setupAndRun(comp, Some(SimTime.Zero + 250.ns))
      sim.get(outs).sequence must beSome.which { bools =>
        bools must beEqualTo(ins.map(_.toBool))
      }
    }

    "be set unconditionally to Low when clear is Low" in forAll { (ins: Vector[LogicLevel]) =>
      val (outs, sim) = buildAndRun { register(ins, Low, Low, clear = Low) }
      sim.get(outs).sequence must beSome(List.fill(ins.length)(false))
    }

    "retain its original value outside positive edges or when load is Low" in {
      val ins = newBus(4)
      val load = newPort()
      val (outs, comp) = buildComponent { register(ins, load, clock(100.ns)) }

      def setInputs(load0: Boolean, ins0: List[Boolean])(sim: GateProcessor) = {
        val st0 = sim.set(load, load0)
        ins.zip(ins0).foldLeft(st0) { case (st, (port, v)) => st.set(port, v) }
      }

      val val1 = List(true, false, false, true)
      val val2 = List(true, false, true, false)

      runPlan(
        comp,
        25 -> { st => foreach(outs) { st.get(_) must beNone } },
        50 -> setInputs(false, val1),
        250 -> { st => foreach(outs) { st.get(_) must beNone } },
        275 -> setInputs(true, val1),
        300 -> { st => foreach(outs) { st.get(_) must beNone } },
        350 -> { st => foreach(outs) { st.get(_) must beNone } },
        450 -> { st => outs.ports.map(st.get).sequence must beSome(val1) },
        475 -> setInputs(false, val2),
        650 -> { st => outs.ports.map(st.get).sequence must beSome(val1) },
        675 -> setInputs(true, val2),
        750 -> { st => outs.ports.map(st.get).sequence must beSome(val1) },
        850 -> { st => outs.ports.map(st.get).sequence must beSome(val2) }
      )
    }

    "behave well under any combination of the above" in {
      forAll(Gen.choose(1, 10)) { n =>
        val xs = newBus(n)
        val load, clk, clear = newPort()
        val (outs, comp) = buildComponent { register(xs, load, clk, clear) }

        var expectedOuts = Vector.fill(n)(Option.empty[Boolean])

        SequentialScenario(comp)
          .withPorts(load -> false, clk -> true, clear -> false, xs.ports -> false)
          .onStart { _ => expectedOuts = Vector.fill(n)(Some(false)) }
          .onPosEdge(clk) { sim =>
            if (sim.isHigh(load)) {
              expectedOuts = xs.zip(expectedOuts).map { case (x, curr) =>
                sim.get(x).orElse(curr)
              }
            }
          }
          .whenLow(clear) { _ =>
            expectedOuts = Vector.fill(n)(Some(false))
          }
          .check { sim =>
            sim.get(outs) must beEqualTo(expectedOuts)
          }
          .run()
      }
    }

    "be empty for an empty input bus" in {
      val (outs, _) = buildAndRun { register(Vector(), Low, Low) }
      outs.ports must beEmpty
    }
  }

  "A counter" should {

    "be empty for a zero width" in {
      val (outs, _) = buildAndRun { counter(0, High, Low, High) }
      outs.ports must beEmpty
    }

    "count the number of clock cycles when count is High" in {
      val clear = newPort()
      val (outs, comp) = buildComponent { counter(2, High, clock(100.ns), clear) }
      outs.ports must haveLength(2)

      def getOutAsInt(sim: GateProcessor): Option[Int] =
        sim.get(outs).sequence.map(_.toInt)

      runPlan(
        comp,
        0 -> { _.set(clear, false) },
        25 -> { _.set(clear, true) },
        50 -> { st => getOutAsInt(st) must beSome(0) },
        125 -> { st => getOutAsInt(st) must beSome(1) },
        250 -> { st => getOutAsInt(st) must beSome(1) },
        350 -> { st => getOutAsInt(st) must beSome(2) },
        550 -> { st => getOutAsInt(st) must beSome(3) },
        750 -> { st => getOutAsInt(st) must beSome(0) },
        950 -> { st => getOutAsInt(st) must beSome(1) }
      )
    }

    "behave as a controlled binary counter" in {
      forAll(Gen.choose(1, 10)) { n =>
        val count, clk, clear = newPort()
        val (outs, comp) = buildComponent { counter(n, count, clk, clear) }
        outs.ports must haveLength(n)

        var expectedOut = 0

        SequentialScenario(comp)
          .withPorts(count -> false, clk -> true, clear -> false)
          .onStart { _ => expectedOut = 0 }
          .onNegEdge(clk) { sim =>
            if (sim.isHigh(count)) {
              expectedOut = (expectedOut + 1) % (1 << n)
            }
          }
          .whenLow(clear) { _ => expectedOut = 0 }
          .check { sim =>
            sim.get(outs).sequence.map(_.toInt) must beSome(expectedOut)
          }
          .run()
      }
    }

    "be empty for an empty preset bus" in {
      val (outs, _) = buildAndRun { presettableCounter(Vector(), Low, Low, High) }
      outs.ports must beEmpty
    }
  }

  "A presettableCounter" should {

    "behave as a pressetable binary counter" in {
      forAll(Gen.choose(1, 10)) { n =>
        val ps = newBus(n)
        val load, clk, clear = newPort()
        val (outs, comp) = buildComponent { presettableCounter(ps, load, clk, clear) }
        outs.ports must haveLength(n)

        var expectedOut = 0

        SequentialScenario(comp)
          .withPorts(load -> false, clk -> true, clear -> false, ps.ports -> false)
          .onStart { _ => expectedOut = 0 }
          .onNegEdge(clk) { sim =>
            expectedOut = (expectedOut + 1) % (1 << n)
          }
          .whenHigh(load) { sim => expectedOut = sim.get(ps).sequence.get.toInt }
          .whenLow(clear) { _ => expectedOut = 0 }
          .check { sim =>
            sim.get(outs).sequence.map(_.toInt) must beSome(expectedOut)
          }
          .run()
      }
    }
  }

  "A ring counter" should {

    "behave as a ring counter" in {
      forAll(Gen.choose(1, 10)) { n =>
        val clk, clear = newPort()
        val (outs, comp) = buildComponent { ringCounter(n, clk, clear) }
        outs.ports must haveLength(n)

        var expectedIdx = 0

        SequentialScenario(comp)
          .withPorts(clk -> true, clear -> false)
          .onStart { _ => expectedIdx = 0 }
          .onNegEdge(clk) { _ => expectedIdx = (expectedIdx + 1) % n }
          .whenLow(clear) { _ => expectedIdx = 0 }
          .check { sim =>
            foreach(outs.zipWithIndex) { case (out, idx) =>
              sim.get(out) must beSome(idx == expectedIdx)
            }
          }
          .run()
      }
    }
  }

  "A RAM" should {

    "behave as a read-write random access memory" in {
      forAll(Gen.choose(1, 4), Gen.choose(1, 6)) { (inN, addrN) =>
        val ins = newBus(inN)
        val addr = newBus(addrN)
        val we, ce = newPort()
        val (outs, comp) = buildComponent { ram(ins, addr, we, ce) }
        outs.ports must haveLength(inN)

        var mem: Array[Vector[Option[Boolean]]] = Array.fill(1 << addrN)(Vector.fill(inN)(None))

        def addrIdx(sim: GateProcessor) = sim.get(addr).sequence.get.toInt

        SequentialScenario(comp)
          .withPorts(we -> false, ce -> false, ins.ports -> false, addr.ports -> false)
          .onStart { _ => mem = Array.fill(1 << addrN)(Vector.fill(inN)(None)) }
          .whenHigh(we) { sim => mem(addrIdx(sim)) = sim.get(ins) }
          .check { sim =>
            sim.get(outs) must beEqualTo(
              if (sim.isHigh(ce)) mem(addrIdx(sim))
              else Vector.fill(inN)(None)
            )
          }
          .run()
      }
    }

    "address a single word with an empty address bus" in {
      val ins = newBus(4)
      val we, ce = newPort()
      val (outs, comp) = buildComponent { ram(ins, Vector(), we, ce) }
      outs.ports must haveLength(4)

      runPlan(
        comp,
        10 -> { _.set(we, true).set(ce, true).set(ins, Seq(true, false, true, false)) },
        50 -> { st => st.get(outs).sequence must beSome(Vector(true, false, true, false)) },
        60 -> { _.set(ce, false) },
        100 -> { st => foreach(st.get(outs)) { _ must beNone } }
      )
    }
  }

  "A ROM" should {

    "behave as a read-only memory" in {

      forAll(Gen.choose(1, 6)) { addrN =>
        forAll(Gen.listOfN(1 << addrN, Gen.listOfN(4, Gen.oneOf(false, true)))) { data =>
          val addr = newBus(addrN)
          val (outs, comp) = buildComponent { rom(data.head.length, data, addr) }
          outs.ports must haveLength(data.head.length)

          def addrIdx(sim: GateProcessor) = sim.get(addr).sequence.get.toInt

          SequentialScenario(comp)
            .withPorts(addr.ports -> false)
            .check { sim =>
              sim.get(outs) must beEqualTo(data(addrIdx(sim)).map(Some.apply))
            }
            .run()
        }
      }
    }

    "throw when data and address bus sizes do not match" in {
      val addr = newBus(2)
      buildAndRun { rom(1, Seq(Seq(true)), addr) } must throwAn[AssertionError]
    }

    "throw when a data entry has the wrong size" in {
      val addr = newBus(1)
      buildAndRun { rom(1, Seq(Seq(true), Seq(true, false)), addr) } must throwAn[AssertionError]
    }

    "read a single word with an empty address bus" in {
      val data = Seq(Seq(true, false, true))
      val (outs, sim) = buildAndRun { rom(3, data, Vector()) }
      outs.ports must haveLength(3)
      sim.get(outs).sequence must beSome(Vector(true, false, true))
    }
  }

  "A romFolded" should {

    "match rom on random 16x8 and 64x4 contents" in {
      forAll(Gen.listOfN(16, Gen.listOfN(8, Gen.oneOf(false, true)))) { data =>
        assertRomMatches(data.map(_.toVector).toVector, 4)
      }
      forAll(Gen.listOfN(64, Gen.listOfN(4, Gen.oneOf(false, true)))) { data =>
        assertRomMatches(data.map(_.toVector).toVector, 6)
      }
    }

    "match rom on sparse contents (PLA path)" in {
      // few enough non-empty words to take the PLA path: words * (n-1) <= 2^(n+1) - 2
      forAll(Gen.choose(0, 12), Gen.choose(1, 100)) { (ones, seed) =>
        val rnd = new scala.util.Random(seed)
        val positions =
          rnd.shuffle((0 until 32).flatMap(w => (0 until 8).map(b => (w, b)))).take(ones)
        var data = Vector.fill(32)(Vector.fill(8)(false))
        positions.foreach { case (w, b) => data = data.updated(w, data(w).updated(b, true)) }
        assertRomMatches(data, 5)
      }
    }

    "read a single word with an empty address bus" in {
      assertRomMatches(Vector(Vector(true, false, true)), 0)
    }

    "tie all-zero columns low" in {
      assertRomMatches(Vector.fill(8)(Vector.fill(4)(false)), 3)
    }

    "tie an all-zero column low on the dense path" in {
      // 16 non-empty words: 16 * 3 > 2^5 - 2, so the decoder path is taken
      assertRomMatches(Vector.fill(16)(Vector(true, true, true, false)), 4)
    }

    "throw when data and address bus sizes do not match" in {
      val addr = newBus(2)
      buildAndRun { romFolded(1, Seq(Seq(true)), addr) } must throwAn[AssertionError]
    }

    "throw when words have different widths" in {
      val addr = newBus(1)
      buildAndRun { romFolded(1, Seq(Seq(true), Seq(true, false)), addr) } must throwAn[AssertionError]
    }

    "emit one term per non-empty word" in {
      val data = Vector.fill(48)(true) +: Vector.fill(63)(Vector.fill(48)(false))
      val addr = newBus(6)
      val (_, comp) = buildComponent { romFolded(48, data, addr) }
      // one term: 6 shared inverters + 5 ANDs (2 NANDs each), outputs driven directly
      countNands(comp) must beEqualTo(16)
    }

    "use fewer NANDs than rom on a 512x48 random-ish ROM" in {
      val rnd = new scala.util.Random(42)
      val data = Vector.fill(512)(Vector.fill(48)(rnd.nextDouble() < 0.05))
      val addr = newBus(9)
      val (_, romComp) = buildComponent { rom(48, data, addr) }
      val (_, foldedComp) = buildComponent { romFolded(48, data, addr) }
      countNands(foldedComp) must beLessThan(countNands(romComp))
    }
  }

  "A pla" should {

    "match a Scala evaluator on random term tables" in {
      forAll(genPlaCase) { case (n, outN, terms) =>
        val ins = newBus(n)
        val (outs, comp) = buildComponent { pla(ins, terms, outN) }
        var sim = GateProcessor.setupAndRun(comp, Some(100000))
        for (v <- 0 until (1 << n)) {
          val inBits = v.toBoolVec(n).toVector
          sim = sim.set(ins, inBits).run()
          val expected = (0 until outN).map { o =>
            terms.exists(t => t.outputs.contains(o) && evalTerm(t, inBits))
          }
          sim.get(outs).sequence must beSome(expected)
        }
      }
    }

    "leave undriven outputs low" in {
      val ins = newBus(2)
      val (outs, comp) = buildComponent {
        pla(ins, Seq(Term(Vector(Some(true), Some(false)), Set(0))), 2)
      }
      var sim = GateProcessor.setupAndRun(comp, Some(100000))
      sim = sim.set(ins, Seq(true, false)).run()
      sim.get(outs).sequence must beSome(Seq(true, false))
      sim = sim.set(ins, Seq(true, true)).run()
      sim.get(outs).sequence must beSome(Seq(false, false))
    }

    "drive an all-don't-care term constantly high" in {
      val (outs, sim) = buildAndRun { pla(newBus(2), Seq(Term(Vector(None, None), Set(0))), 1) }
      sim.get(outs).sequence must beSome(Seq(true))
    }

    "build no inverters for inputs no driving term inverts" in {
      val ins = newBus(9)
      val (_, comp) = buildComponent {
        pla(
          ins,
          Seq(
            Term(Vector.fill(9)(Some(true)), Set(0)),
            Term(Vector.fill(9)(Some(false)), Set.empty)
          ),
          1
        )
      }
      // 8 ANDs (2 NANDs each); the empty-output term is not built
      countNands(comp) must beEqualTo(16)
    }

    "reject a term wider than the inputs" in {
      buildAndRun {
        pla(newBus(2), Seq(Term(Vector(Some(true), None, Some(false)), Set(0))), 1)
      } must throwAn[AssertionError]
    }

    "reject a term narrower than the inputs" in {
      buildAndRun {
        pla(newBus(2), Seq(Term(Vector(Some(true)), Set(0))), 1)
      } must throwAn[AssertionError]
    }

    "reject a term driving an out-of-range output" in {
      buildAndRun {
        pla(newBus(2), Seq(Term(Vector(Some(true), None), Set(2))), 2)
      } must throwAn[AssertionError]
    }

    "reject a term driving a negative output" in {
      buildAndRun {
        pla(newBus(2), Seq(Term(Vector(Some(true), None), Set(-1))), 2)
      } must throwAn[AssertionError]
    }

    "reject a negative output count" in {
      buildAndRun { pla(newBus(2), Seq.empty, -1) } must throwAn[AssertionError]
    }
  }

  private def countNands(comp: Component): Int = comp match {
    case NAND(_, _, _) => 1
    case CompositeComponent(_, comps, _, _) => comps.values.map(countNands).sum
    case _ => 0
  }

  private def assertRomMatches(data: Seq[Seq[Boolean]], addrN: Int): Unit = {
    val addr = newBus(addrN)
    val width = data.head.length
    val ((romOuts, foldedOuts), comp) = buildComponent { (rom(width, data, addr), romFolded(width, data, addr)) }
    var sim = GateProcessor.setupAndRun(comp, Some(100000))
    data.indices.foreach { w =>
      sim = sim.set(addr, w.toBoolVec(addrN)).run()
      val expected = data(w)
      sim.get(romOuts).sequence must beSome(expected)
      sim.get(foldedOuts).sequence must beSome(expected)
    }
  }

  private def evalTerm(t: Term, in: Vector[Boolean]): Boolean =
    t.pattern.zip(in).forall {
      case (Some(b), v) => b == v
      case (None, _) => true
    }

  private val genLiteral: Gen[Option[Boolean]] = Gen.frequency(
    2 -> Gen.oneOf(true, false).map(b => Some(b)),
    1 -> Gen.const(Option.empty[Boolean])
  )

  private def genTerm(n: Int, outN: Int): Gen[Term] = for {
    pattern <- Gen.listOfN(n, genLiteral)
    outputs <-
      if (outN == 0) Gen.const(Set.empty[Int])
      else Gen.listOf(Gen.choose(0, outN - 1)).map(_.toSet)
  } yield Term(pattern.toVector, outputs)

  private val genPlaCase: Gen[(Int, Int, Vector[Term])] = for {
    n <- Gen.choose(1, 5)
    outN <- Gen.choose(0, 4)
    termCount <- Gen.choose(0, 8)
    terms <- Gen.listOfN(termCount, genTerm(n, outN))
  } yield (n, outN, terms.toVector)
}
