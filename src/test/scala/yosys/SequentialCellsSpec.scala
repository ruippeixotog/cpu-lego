package yosys

import component.BuilderAPI.*
import core.*
import simulator.Netlist
import testkit.*
import yosys.Design.Direction as DesignDirection

/** Scenario tests for every yosys sequential cell mapped by [[ComponentCreator]].
  *
  * Expected behaviour is transcribed from the `always` blocks in `techlibs/common/simcells.v` in the Yosys source tree
  * (https://github.com/YosysHQ/yosys/blob/main/techlibs/common/simcells.v): in particular, asynchronous reset wins over
  * set when both are asserted.
  */
class SequentialCellsSpec extends BaseSpec {

  /** A one-cell design: module "dut" with the given single-bit input ports, output "Q", and an optional `init`
    * attribute on the Q net.
    */
  def designFor(cellType: String, inputs: List[String], init: Option[String] = None): Design = {
    val nets = (inputs :+ "Q").zipWithIndex.toMap
    def bit(name: String): Vector[Int] = Vector(nets(name))
    val module = Design.Module(
      Map.empty,
      inputs.map(n => n -> Design.Port(DesignDirection.Input, bit(n))).toMap +
        ("Q" -> Design.Port(DesignDirection.Output, bit("Q"))),
      Map(
        "cell0" -> Design.Cell(
          0,
          cellType,
          Map.empty,
          Map.empty,
          inputs.map(_ -> DesignDirection.Input).toMap + ("Q" -> DesignDirection.Output),
          inputs.map(n => n -> bit(n)).toMap + ("Q" -> bit("Q"))
        )
      ),
      init.map(v => Map("Q" -> Design.Net(0, bit("Q"), Map("init" -> v)))).getOrElse(Map.empty)
    )
    Design("test", Map("dut" -> module))
  }

  /** Builds the cell with free input `Port`s, returning the ports, the Q port and the component. */
  def buildCell(
      cellType: String,
      inputs: List[String],
      init: Option[String] = None,
      resetPin: Option[Port] = None
  ): (Map[String, Port], Port, Component) = {
    val design = designFor(cellType, inputs, init)
    val ((ins, q), comp) = buildComponent {
      val ports: Map[String, Port] = inputs.map(n => n -> new Port()).toMap
      val out = ComponentCreator(design).create("dut", ports, resetPin)("Q").asInstanceOf[Port]
      (ports, out)
    }
    (ins, q, comp)
  }

  "$_DFF_P_" should {
    "capture D on the rising clock edge and hold otherwise" in {
      val (ins, q, comp) = buildCell("$_DFF_P_", List("D", "C"))
      val d = ins("D")
      val c = ins("C")
      runPlan(
        comp,
        10 -> { _.set(c, false).set(d, true) },
        50 -> { _.get(q) must beNone }, // powers up unset
        100 -> { _.set(c, true) },
        150 -> { _.get(q) must beSome(true) },
        200 -> { _.set(d, false) },
        250 -> { _.get(q) must beSome(true) }, // D changes while C is High: no capture
        300 -> { _.set(c, false) },
        350 -> { _.get(q) must beSome(true) }, // falling edge: no capture
        400 -> { _.set(c, true) },
        450 -> { _.get(q) must beSome(false) }
      )
    }
  }

  "$_DFFE_PP_" should {
    "capture D on the rising edge only while E is High" in {
      val (ins, q, comp) = buildCell("$_DFFE_PP_", List("D", "C", "E"))
      val d = ins("D")
      val c = ins("C")
      val e = ins("E")
      runPlan(
        comp,
        10 -> { _.set(c, false).set(d, true).set(e, false) },
        100 -> { _.set(c, true) },
        150 -> { _.get(q) must beNone }, // disabled: still unset
        200 -> { _.set(c, false).set(e, true) },
        300 -> { _.set(c, true) },
        350 -> { _.get(q) must beSome(true) },
        400 -> { _.set(c, false).set(d, false).set(e, false) },
        500 -> { _.set(c, true) },
        550 -> { _.get(q) must beSome(true) } // disabled: holds
      )
    }
  }

  "$_DFF_PP0_" should {
    "reset asynchronously, winning over D at the clock edge" in {
      val (ins, q, comp) = buildCell("$_DFF_PP0_", List("D", "C", "R"))
      val d = ins("D")
      val c = ins("C")
      val r = ins("R")
      runPlan(
        comp,
        10 -> { _.set(c, false).set(d, true).set(r, false) },
        100 -> { _.set(c, true) },
        150 -> { _.get(q) must beSome(true) },
        200 -> { _.set(c, false) },
        250 -> { _.set(r, true) },
        300 -> { _.get(q) must beSome(false) }, // no clock edge needed
        350 -> { _.set(c, true) },
        400 -> { _.get(q) must beSome(false) }, // reset wins over D = 1
        450 -> { _.set(r, false).set(c, false) },
        500 -> { _.get(q) must beSome(false) }, // stays reset until the next edge
        550 -> { _.set(c, true) },
        600 -> { _.get(q) must beSome(true) }
      )
    }
  }

  "$_DFF_PP1_" should {
    "set asynchronously, winning over D at the clock edge" in {
      val (ins, q, comp) = buildCell("$_DFF_PP1_", List("D", "C", "R"))
      val d = ins("D")
      val c = ins("C")
      val r = ins("R")
      runPlan(
        comp,
        10 -> { _.set(c, false).set(d, false).set(r, false) },
        100 -> { _.set(c, true) },
        150 -> { _.get(q) must beSome(false) },
        200 -> { _.set(c, false) },
        250 -> { _.set(r, true) },
        300 -> { _.get(q) must beSome(true) }, // no clock edge needed
        350 -> { _.set(c, true) },
        400 -> { _.get(q) must beSome(true) }, // set wins over D = 0
        450 -> { _.set(r, false).set(c, false) },
        500 -> { _.get(q) must beSome(true) },
        550 -> { _.set(c, true) },
        600 -> { _.get(q) must beSome(false) }
      )
    }
  }

  "$_DFFSR_PPP_" should {
    "set and reset asynchronously, with reset winning when both are asserted" in {
      val (ins, q, comp) = buildCell("$_DFFSR_PPP_", List("C", "S", "R", "D"))
      val c = ins("C")
      val s = ins("S")
      val r = ins("R")
      val d = ins("D")
      runPlan(
        comp,
        10 -> { _.set(c, false).set(s, false).set(r, false).set(d, false) },
        50 -> { _.set(s, true) },
        100 -> { _.get(q) must beSome(true) }, // asynchronous set
        150 -> { _.set(r, true) },
        200 -> { _.get(q) must beSome(false) }, // both asserted: reset wins
        250 -> { _.set(r, false) },
        300 -> { _.get(q) must beSome(true) }, // S still asserted: set takes over
        350 -> { _.set(s, false) },
        400 -> { _.get(q) must beSome(true) }, // neither asserted: holds
        450 -> { _.set(r, true) },
        500 -> { _.get(q) must beSome(false) }, // asynchronous reset
        550 -> { _.set(r, false).set(d, true) },
        600 -> { _.set(c, true) },
        650 -> { _.get(q) must beSome(true) } // clock captures D when neither is asserted
      )
    }
  }

  "$_DLATCH_P_" should {
    "follow D while E is High and hold while E is Low" in {
      val (ins, q, comp) = buildCell("$_DLATCH_P_", List("E", "D"))
      val e = ins("E")
      val d = ins("D")
      runPlan(
        comp,
        10 -> { _.set(e, false).set(d, true) },
        50 -> { _.get(q) must beNone },
        100 -> { _.set(e, true) },
        150 -> { _.get(q) must beSome(true) },
        200 -> { _.set(d, false) },
        250 -> { _.get(q) must beSome(false) }, // transparent while E is High
        300 -> { _.set(e, false).set(d, true) },
        350 -> { _.get(q) must beSome(false) } // holds while E is Low
      )
    }
  }

  "$_SR_PP_" should {
    "set, reset and hold, with reset winning when both are asserted" in {
      val (ins, q, comp) = buildCell("$_SR_PP_", List("S", "R"))
      val s = ins("S")
      val r = ins("R")
      runPlan(
        comp,
        10 -> { _.set(s, false).set(r, false) },
        50 -> { _.get(q) must beNone },
        100 -> { _.set(s, true) },
        150 -> { _.get(q) must beSome(true) },
        200 -> { _.set(s, false) },
        250 -> { _.get(q) must beSome(true) }, // holds
        300 -> { _.set(r, true) },
        350 -> { _.get(q) must beSome(false) },
        400 -> { _.set(s, true) },
        450 -> { _.get(q) must beSome(false) }, // both asserted: reset wins
        500 -> { _.set(r, false) },
        550 -> { _.get(q) must beSome(true) }, // S still asserted: set takes over
        600 -> { _.set(s, false) },
        650 -> { _.get(q) must beSome(true) }
      )
    }
  }

  "init values" should {
    "be applied to a flip-flop by the reset pin" in {
      val resetPin = new Port()
      val (ins, q, comp) = buildCell("$_DFF_P_", List("D", "C"), init = Some("1"), resetPin = Some(resetPin))
      val d = ins("D")
      val c = ins("C")
      runPlan(
        comp,
        10 -> { _.set(c, false).set(d, false).set(resetPin, true) },
        50 -> { _.get(q) must beNone }, // unset until the reset pin is used
        100 -> { _.set(resetPin, false) },
        150 -> { _.get(q) must beNone }, // asserted but not yet clocked
        200 -> { _.set(c, true) },
        250 -> { _.get(q) must beSome(true) }, // init value captured
        300 -> { _.set(c, false).set(resetPin, true) },
        400 -> { _.set(c, true) },
        450 -> { _.get(q) must beSome(true) }, // release still propagating through the synchroniser
        500 -> { _.set(c, false) },
        600 -> { _.set(c, true) },
        650 -> { _.get(q) must beSome(true) },
        700 -> { _.set(c, false) },
        800 -> { _.set(c, true) },
        850 -> { _.get(q) must beSome(false) } // reset released: D is captured again
      )
    }

    "apply a two-bit init value most significant digit first" in {
      // Two flip-flops whose Q bits (3 and 4, least significant first) share a
      // netname with init "10": bit 1 powers up High, bit 0 Low.
      def cell(d: Int, q: Int): Design.Cell = Design.Cell(
        0,
        "$_DFF_P_",
        Map.empty,
        Map.empty,
        Map("D" -> DesignDirection.Input, "C" -> DesignDirection.Input, "Q" -> DesignDirection.Output),
        Map("D" -> Vector(d), "C" -> Vector(0), "Q" -> Vector(q))
      )
      val module = Design.Module(
        Map.empty,
        Map(
          "C" -> Design.Port(DesignDirection.Input, Vector(0)),
          "D0" -> Design.Port(DesignDirection.Input, Vector(1)),
          "D1" -> Design.Port(DesignDirection.Input, Vector(2)),
          "Q" -> Design.Port(DesignDirection.Output, Vector(3, 4))
        ),
        Map("ff0" -> cell(1, 3), "ff1" -> cell(2, 4)),
        Map("q" -> Design.Net(0, Vector(3, 4), Map("init" -> "10")))
      )
      val resetPin = new Port()
      val ((ins, q), comp) = buildComponent {
        val ports: Map[String, Port] = Map("C" -> new Port(), "D0" -> new Port(), "D1" -> new Port())
        val out = ComponentCreator(Design("test", Map("dut" -> module)))
          .create("dut", ports, Some(resetPin))("Q")
          .asInstanceOf[Ports]
        (ports, out)
      }
      val c = ins("C")
      runPlan(
        comp,
        10 -> { _.set(c, false).set(ins("D0"), true).set(ins("D1"), false).set(resetPin, true) },
        50 -> { _.get(q(0)) must beNone },
        100 -> { _.set(resetPin, false) },
        200 -> { _.set(c, true) },
        250 -> { _.get(q(1)) must beSome(true) },
        260 -> { _.get(q(0)) must beSome(false) }
      )
    }

    "skip a constant bit in a net carrying an init value" in {
      // Q is bit 2; the net's high bit optimised to a constant, leaving the
      // init attribute behind on a net with a constant bit.
      val base = designFor("$_DFF_P_", List("D", "C"))
      val module = base
        .modules("dut")
        .copy(netnames = Map("Q" -> Design.Net(0, Vector(2, "0"), Map("init" -> "01"))))
      val resetPin = new Port()
      val ((ins, q), comp) = buildComponent {
        val ports: Map[String, Port] = Map("D" -> new Port(), "C" -> new Port())
        val out = ComponentCreator(Design("test", Map("dut" -> module)))
          .create("dut", ports, Some(resetPin))("Q")
          .asInstanceOf[Port]
        (ports, out)
      }
      val c = ins("C")
      runPlan(
        comp,
        10 -> { _.set(c, false).set(ins("D"), false).set(resetPin, true) },
        100 -> { _.set(resetPin, false) },
        200 -> { _.set(c, true) },
        250 -> { _.get(q) must beSome(true) }
      )
    }

    "be applied to a latch while the reset pin is asserted" in {
      val resetPin = new Port()
      val (ins, q, comp) = buildCell("$_DLATCH_P_", List("E", "D"), init = Some("1"), resetPin = Some(resetPin))
      val e = ins("E")
      val d = ins("D")
      runPlan(
        comp,
        10 -> { _.set(e, false).set(d, false).set(resetPin, true) },
        50 -> { _.get(q) must beNone },
        100 -> { _.set(resetPin, false) },
        150 -> { _.get(q) must beSome(true) }, // forced to the init value, no enable needed
        200 -> { _.set(resetPin, true).set(e, true) },
        250 -> { _.get(q) must beSome(false) } // released: follows D again
      )
    }

    "fail clearly when no reset pin is given" in {
      buildComponent {
        val ports: Map[String, Port] = Map("D" -> new Port(), "C" -> new Port())
        ComponentCreator(designFor("$_DFF_P_", List("D", "C"), init = Some("1"))).create("dut", ports)
      } must throwAn[IllegalArgumentException].like { case e =>
        e.getMessage must contain("reset pin")
      }
    }
  }

  "flip-flops on one clock net" should {
    "share one ClockDomain" in {
      def design(clocks: Int): Design = {
        // 8 flip-flops; clock bit 0 shared by all, or bits 0..7 when clocks == 8.
        // D bits 8..15, Q bits 16..23.
        val cells = (0 until 8).map { i =>
          s"ff$i" -> Design.Cell(
            0,
            "$_DFF_P_",
            Map.empty,
            Map.empty,
            Map("D" -> DesignDirection.Input, "C" -> DesignDirection.Input, "Q" -> DesignDirection.Output),
            Map(
              "D" -> Vector(8 + i),
              "C" -> Vector(if (clocks == 1) 0 else i),
              "Q" -> Vector(16 + i)
            )
          )
        }.toMap
        val module = Design.Module(
          Map.empty,
          (0 until clocks).map(i => s"clk$i" -> Design.Port(DesignDirection.Input, Vector(i))).toMap ++
            (0 until 8).map(i => s"d$i" -> Design.Port(DesignDirection.Input, Vector(8 + i))).toMap ++
            (0 until 8).map(i => s"q$i" -> Design.Port(DesignDirection.Output, Vector(16 + i))).toMap,
          cells,
          Map.empty
        )
        Design("test", Map("dut" -> module))
      }

      def nands(clocks: Int): Int = {
        val (_, comp) = buildComponent {
          val ports: Map[String, Port] =
            ((0 until clocks).map(i => s"clk$i") ++ (0 until 8).map(i => s"d$i"))
              .map(n => n -> new Port())
              .toMap
          ComponentCreator(design(clocks)).create("dut", ports)
        }
        Netlist(comp).stats.nands
      }

      // One phase generator for all 8 flip-flops, not one per flip-flop.
      nands(1) must beLessThan(nands(8))
    }
  }
}
