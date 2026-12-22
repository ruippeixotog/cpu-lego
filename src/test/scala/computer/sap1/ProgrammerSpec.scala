package computer.sap1

import scala.collection.mutable.ListBuffer
import scala.concurrent.duration.Duration
import scala.concurrent.{Await, ExecutionContext, Promise}

import computer.sap1.Instr.*
import core.{Port, ns}
import simulator.Sim
import testkit.*
import util.Implicits.*

class ProgrammerSpec extends BaseSpec {
  given ExecutionContext = ExecutionContext.global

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

  def withLiveSap1[A](prog: List[MemEntry])(f: (SAP1, Sim) => A): A = {
    val sap1 = SAP1(prog)
    val sim = Await.result(sap1.setup, Duration(60, "s"))
    try f(sap1, sim)
    finally sim.stop()
  }

  def withDeviceSap1[A](prog: List[MemEntry])(f: (SAP1, DeviceSAP1) => A): A = {
    val sap1 = SAP1(prog)
    val devices = Await.result(sap1.setupDevices, Duration(60, "s"))
    try f(sap1, devices)
    finally devices.sim.stop()
  }

  def runToHalt(sap1: SAP1, sim: Sim): Sim =
    Await.result(sap1.execute(sim), Duration(120, "s"))

  def runToHaltDevices(devices: DeviceSAP1): Sim =
    Await.result(devices.execute(), Duration(60, "s"))

  def outValue(sap1: SAP1, sim: Sim): Option[Int] =
    sim.get(sap1.out).sequence.map(_.toSignedInt)

  "Programmer.load" should {

    "leave prog released and the write line low after loading" in withLiveSap1(prog) { (sap1, sim) =>
      Await.result(Programmer.load(sim, sap1.ramIn, prog, sap1.phaseBoundWall), Duration(60, "s"))

      // Black-box: only the peripheral's own input ports are observed, never RAM internals.
      sim.get(sap1.ramIn.prog) must beEqualTo(Some(false))
      sim.get(sap1.ramIn.write) must beEqualTo(Some(false))
    }

    "reject a program that does not fit in RAM" in withLiveSap1(prog) { (sap1, sim) =>
      val tooLong = List.fill(17)(Data(0))
      Await.result(Programmer.load(sim, sap1.ramIn, tooLong, sap1.phaseBoundWall), Duration(60, "s")) must
        throwAn[IllegalArgumentException]
    }
  }

  "A live SAP-1" should {

    "run the demo program to completion" in {
      val sap1 = SAP1(prog)
      val sim = Await.result(sap1.run, Duration(120, "s"))
      sim.isRunning must beFalse
      outValue(sap1, sim) must beEqualTo(Some(22))
    }

    "run the demo program to completion after loading it twice" in withLiveSap1(prog) { (sap1, sim) =>
      // Regression: the tap-based protocol corrupted cells on the second load when the
      // decoder's address transients overlapped the write pulse. The phase-bound protocol
      // holds write low across every address change, so the second load is harmless.
      Await.result(Programmer.load(sim, sap1.ramIn, prog, sap1.phaseBoundWall), Duration(60, "s"))
      Await.result(Programmer.load(sim, sap1.ramIn, prog, sap1.phaseBoundWall), Duration(60, "s"))

      val stopped = runToHalt(sap1, sim)
      stopped.isRunning must beFalse
      outValue(sap1, stopped) must beEqualTo(Some(22))
    }
  }

  "ProgrammerDevice" should {

    "leave prog released and the write line low after loading" in withDeviceSap1(prog) { (sap1, devices) =>
      Await.result(devices.load(), Duration(60, "s"))

      devices.sim.get(sap1.ramIn.prog) must beEqualTo(Some(false))
      devices.sim.get(sap1.ramIn.write) must beEqualTo(Some(false))
    }

    "reject a program that does not fit in RAM" in {
      val tooLong = List.fill(17)(Data(0))
      new ProgrammerDevice(SAP1(prog).ramIn, phaseDelay = 1.ns).load(tooLong) must throwAn[IllegalArgumentException]
    }

  }

  "A live SAP-1 in device mode" should {

    "run the demo program to completion" in {
      val sap1 = SAP1(prog)
      val sim = Await.result(sap1.runDevices, Duration(60, "s"))
      sim.isRunning must beFalse
      outValue(sap1, sim) must beEqualTo(Some(22))
    }

    "run the demo program to completion after loading it twice" in withDeviceSap1(prog) { (sap1, devices) =>
      // The double-load regression, device variant: the second load's address changes
      // happen with write held low by the device protocol, as in the wall-clock case.
      Await.result(devices.load(), Duration(60, "s"))
      Await.result(devices.load(), Duration(60, "s"))

      val stopped = runToHaltDevices(devices)
      stopped.isRunning must beFalse
      outValue(sap1, stopped) must beEqualTo(Some(22))
    }

    "run a program whose instruction transition glitches hlt" in {
      // Regression: hlt is andR(instr), so going from OUT (1110) to ADD (0001) pulses it while instr changes. A
      // clock driver reacting to hlt's own transitions stopped for good here; sampling hlt at the clock's edges,
      // once it has settled, runs to the real halt.
      val glitchProg: List[MemEntry] =
        List(LDA(9), OUT, ADD(10), OUT, HLT, Data(0), Data(0), Data(0), Data(0), Data(10), Data(14))
      val sap1 = SAP1(glitchProg)
      val sim = Await.result(sap1.runDevices, Duration(60, "s"))
      sim.isRunning must beFalse
      outValue(sap1, sim) must beEqualTo(Some(24))
    }

    "produce the same callback trace on repeated runs" in {
      def deviceTrace(): (Map[String, List[Option[Boolean]]], Option[Int]) = {
        val sap1 = SAP1(prog)
        val devices = Await.result(sap1.setupDevices, Duration(60, "s"))
        val sim = devices.sim
        try {
          val trace = ListBuffer.empty[(String, Option[Boolean])]
          val halted = Promise[Unit]()
          val ports: List[(String, Port)] =
            List(
              "prog" -> sap1.ramIn.prog,
              "write" -> sap1.ramIn.write,
              "clk" -> sap1.clkSig,
              "hlt" -> sap1.hlt
            ) ++ sap1.ramIn.addr.ports.zipWithIndex.map { case (port, i) => s"addr$i" -> port } ++
              sap1.ramIn.data.ports.zipWithIndex.map { case (port, i) => s"data$i" -> port } ++
              sap1.out.ports.zipWithIndex.map { case (port, i) => s"out$i" -> port }
          val watches = ports.map { case (name, port) =>
            sim.watch(port) { update =>
              trace.synchronized { trace += name -> update.value }
              if (name == "hlt" && update.value == Some(true)) halted.trySuccess(())
              ()
            }
          }
          Await.result(devices.load(), Duration(60, "s"))
          val stopped = runToHaltDevices(devices)
          Await.result(halted.future, Duration(60, "s"))
          watches.foreach(_.close())
          (trace.synchronized(trace.toList).groupMap(_._1)(_._2), outValue(sap1, stopped))
        } finally sim.stop()
      }

      val (trace1, out1) = deviceTrace()
      val (trace2, out2) = deviceTrace()

      out1 must beEqualTo(Some(22))
      out2 must beEqualTo(Some(22))
      trace1("write").count(_ == Some(true)) must beEqualTo(prog.length)
      trace1("hlt").count(_ == Some(true)) must beEqualTo(1)
      trace1 - "clk" must beEqualTo(trace2 - "clk")
      // The clock makes one more edge after hlt rises, and that edge's notification races the watch closing above:
      // either run may miss it, but the delivered clock traces are prefixes of the same sequence.
      val (clk1, clk2) = (trace1("clk"), trace2("clk"))
      math.abs(clk1.length - clk2.length) must beLessThanOrEqualTo(1)
      clk1.take(clk2.length) must beEqualTo(clk2.take(clk1.length))
    }
  }
}
