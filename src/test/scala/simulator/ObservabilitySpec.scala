package simulator

import java.util.concurrent.ConcurrentLinkedQueue

import scala.concurrent.Await
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

import core.*
import testkit.*

/** The pins-and-probes observability contract: pins flattened from the top-level component, probes declared at
  * construction, strict mode rejecting internal host access, and devices restricted to pins in every mode.
  */
class ObservabilitySpec extends BaseSpec {

  /** A two-inverter chain: pins `in`, `data[0..1]`, `out`; internal net `c.mid` between the inverters. */
  private def fixture(): (Port, Ports, Port, Port, CompositeComponent) = {
    val in, mid, out = new Port
    val data = Vector(new Port, new Port)
    val child = CompositeComponent(
      "child",
      Map("g" -> NAND(in, High, mid)),
      Nil,
      Map("mid" -> (Some(Direction.Output), mid))
    )
    val top = CompositeComponent(
      "top",
      Map("c" -> child, "g2" -> NAND(mid, High, out)),
      Nil,
      Map(
        "in" -> (Some(Direction.Input), in),
        "data" -> (Some(Direction.Inout), data),
        "out" -> (Some(Direction.Output), out)
      )
    )
    (in, data, mid, out, top)
  }

  private def processor(
      top: CompositeComponent,
      probes: Set[Port | String] = Set.empty[Port | String],
      strict: Boolean = false
  ): GateProcessor = {
    val portNames = Index(top).ports.map { case (name, port) => port -> name }.toMap
    GateProcessor.setup(Circuit(top), Config.default, portNames, probes, strict)
  }

  private def device(body: DeviceContext => Unit): Device = new Device {
    def onAttach(ctx: DeviceContext): Unit = body(ctx)
  }

  "Pins" should {

    "flatten the top-level named ports, bus bits as name[i], with directions" in {
      val (in, data, _, out, top) = fixture()
      val pins = Circuit(top).pins
      pins.map(p => (p.name, p.direction)).toSet must beEqualTo(
        Set(
          ("in", Some(Direction.Input)),
          ("data[0]", Some(Direction.Inout)),
          ("data[1]", Some(Direction.Inout)),
          ("out", Some(Direction.Output))
        )
      )
      pins.find(_.name == "in").map(_.port) must beSome(in)
      pins.find(_.name == "data[1]").map(_.port) must beSome(data(1))
      pins.find(_.name == "out").map(_.port) must beSome(out)
    }

    "be exposed on the engine, the processor and the sim" in {
      val (_, _, _, _, top) = fixture()
      val circuit = Circuit(top)
      GateProcessor.setup(top).pins must beEqualTo(circuit.pins)
      new GateEngine(GateProcessor.setup(top)).pins must beEqualTo(circuit.pins)
      RefSim(circuit).pins must beEqualTo(circuit.pins)
    }
  }

  "Strict mode" should {

    "allow pins and reject internals for get, set and watch, naming the port" in {
      val (in, _, mid, out, top) = fixture()
      val sim = processor(top, strict = true).set(in, true).run()
      sim.get(out) must beSome(true)
      sim.get(mid) must throwAn[IllegalArgumentException]("c.mid.*declare it as a probe")
      sim.set(mid, true) must throwAn[IllegalArgumentException]
      sim.watch(mid)(identity) must throwAn[IllegalArgumentException]
    }

    "reject packed access to a bus with an internal bit, allowing a pin bus" in {
      val (in, data, mid, out, top) = fixture()
      val sim = processor(top, strict = true).set(in, true).run()
      val internal = Vector(mid, out)
      sim.readBits(internal) must throwAn[IllegalArgumentException]
      sim.undefinedMask(internal) must throwAn[IllegalArgumentException]
      sim.releaseBits(internal) must throwAn[IllegalArgumentException]
      sim.watch(internal)(_ => ()) must throwAn[IllegalArgumentException]
      sim.readBits(data) must beEqualTo(0L)
      sim.watch(data)(_ => ()).run().get(out) must beSome(true)
    }

    "allow a probe declared by port" in {
      val (in, _, mid, _, top) = fixture()
      val sim = processor(top, probes = Set(mid), strict = true).set(in, true).run()
      sim.get(mid) must beSome(false)
    }

    "allow probes declared by hierarchical name, including a bus name" in {
      val (in, data, mid, _, top) = fixture()
      val sim = processor(top, probes = Set("c.mid", "data"), strict = true).set(in, true).run()
      sim.get(mid) must beSome(false)
      sim.set(data(0), true).run().get(data(0)) must beSome(true)
    }

    "reject an unknown probe name at construction" in {
      val (_, _, _, _, top) = fixture()
      processor(top, probes = Set("c.nope"), strict = true) must
        throwAn[IllegalArgumentException]("unknown probe 'c.nope'")
    }

    "always allow the High and Low constant ports" in {
      val (_, _, _, _, top) = fixture()
      val sim = processor(top, strict = true).run()
      sim.get(High) must beSome(true)
      sim.get(Low) must beSome(false)
    }
  }

  "Non-strict mode" should {

    "allow host access to internal ports, for debugging" in {
      val (in, _, mid, _, top) = fixture()
      val sim = processor(top).set(in, true).run()
      sim.get(mid) must beSome(false)
      sim.watch(mid)(identity).set(mid, true) must not(throwAn[IllegalArgumentException])
    }
  }

  "Devices" should {

    "be rejected on a non-pin port in non-strict mode, without attaching" in {
      val (_, _, mid, _, top) = fixture()
      val sim = processor(top)
      sim.attach(device(ctx => ctx.drive(mid, Some(true)))) must
        throwAn[IllegalArgumentException]("c.mid.*devices may only attach to pins")
      sim.runTo(SimTime.Zero + 10.ns).get(mid) must beNone
    }

    "be rejected on a non-pin port in strict mode" in {
      val (_, _, mid, _, top) = fixture()
      val sim = processor(top, strict = true)
      sim.attach(device(ctx => ctx.onRise(mid)(()))) must throwAn[IllegalArgumentException]
    }

    "not be helped by a probe: probes are host-only" in {
      val (_, _, mid, _, top) = fixture()
      val sim = processor(top, probes = Set(mid), strict = true)
      sim.attach(device(ctx => ctx.read(mid))) must throwAn[IllegalArgumentException]
    }

    "attach to pins, including a port wired to a pin net" in {
      val (in, _, _, out, top) = fixture()
      val board = new Port
      val circuit = Circuit(top, List(board -> out))
      // in low drives out low through the inverters; the device driving the pin net high contends with the gate,
      // which proves the drive landed on the pin net.
      val sim = GateProcessor
        .setup(circuit, Config.default, Map.empty)
        .attach(device(ctx => ctx.drive(board, Some(true))))
        .set(in, false)
        .run()
      sim.faults must contain(beAnInstanceOf[Fault.Contention])
    }

    "record a callback drive to a non-pin as a fault and stay attached" in {
      val (in, data, mid, _, top) = fixture()
      val sim = processor(top)
        .attach(device(ctx => {
          ctx.onRise(in)(ctx.drive(mid, Some(true)))
          ctx.onFall(in)(ctx.drive(data(0), Some(true)))
        }))
        .set(in, true)
        .run()
      sim.faults must contain(beLike { case Fault.DeviceFailure(_, e) =>
        e must beAnInstanceOf[IllegalArgumentException]
      })
      // Still attached: the fall callback drives the data pin.
      sim.set(in, false).run().get(data(0)) must beSome(true)
    }
  }

  "A strict live sim" should {

    "reject internal get, set, watch and subscribe synchronously, allowing pins and probes" in {
      val (in, _, mid, out, top) = fixture()
      val sim = RefSim(Circuit(top), probes = Set("c.mid"), strict = true)
      sim.get(mid) must beNone
      sim.set(in, true)
      sim.watch(out)(_ => ()).close()
      sim.subscribe(mid).close()

      val unprobed = RefSim(Circuit(top), strict = true)
      unprobed.get(mid) must throwAn[IllegalArgumentException]("declare it as a probe")
      unprobed.set(mid, true) must throwAn[IllegalArgumentException]
      unprobed.watch(mid)(_ => ()) must throwAn[IllegalArgumentException]
      unprobed.subscribe(mid) must throwAn[IllegalArgumentException]
    }

    "reject packed access to a bus with an internal bit synchronously, allowing a pin bus" in {
      val (_, data, mid, out, top) = fixture()
      val sim = RefSim(Circuit(top), strict = true)
      val internal = Vector(mid, out)
      sim.readBits(internal) must throwAn[IllegalArgumentException]
      sim.undefinedMask(internal) must throwAn[IllegalArgumentException]
      sim.setBits(internal, 1L) must throwAn[IllegalArgumentException]
      sim.releaseBits(internal) must throwAn[IllegalArgumentException]
      sim.watch(internal)(_ => ()) must throwAn[IllegalArgumentException]
      sim.readBits(data) must beEqualTo(0L)
      sim.watch(data)(_ => ()).close()
    }

    "report a queued attach touching a non-pin as a device failure fault, not attaching it" in {
      val (in, _, mid, out, top) = fixture()
      val sim = RefSim(Circuit(top), onFault = FaultPolicy.Continue)
      val received = new ConcurrentLinkedQueue[Fault]()
      val closable = sim.faults { f =>
        received.add(f); ()
      }
      sim.start()
      try {
        val handle = sim.attach(device(ctx => ctx.drive(mid, Some(true))))
        val deadline = System.currentTimeMillis() + 5000
        while (received.isEmpty && System.currentTimeMillis() < deadline) Thread.sleep(10)
        received.asScala.toList must contain(beLike { case Fault.DeviceFailure(_, e) =>
          e must beAnInstanceOf[IllegalArgumentException]
        })
        sim.get(mid) must beNone
        sim.isRunning must beTrue

        // Detaching the rejected attachment is a no-op, and the loop keeps simulating.
        handle.detach()
        handle.detach()
        sim.set(in, true)
        val driveDeadline = System.currentTimeMillis() + 5000
        while (sim.get(out) != Some(true) && System.currentTimeMillis() < driveDeadline) Thread.sleep(10)
        sim.get(out) must beSome(true)
        sim.isRunning must beTrue
      } finally {
        sim.stop()
        closable.close()
      }
    }

    "deliver a rejected queued attach after faults recorded before it, halting on the first" in {
      val (_, _, mid, _, top) = fixture()
      val sim = RefSim(Circuit(top))
      val received = new ConcurrentLinkedQueue[Fault]()
      val closable = sim.faults { f =>
        received.add(f); ()
      }
      try {
        // A fails first, recorded by the engine; B is then rejected for touching a non-pin. Subscribers see
        // recording order, and `failure` completes with A, the first halting fault.
        sim.attach(device(_ => throw new RuntimeException("A")))
        sim.attach(device(ctx => ctx.read(mid)))
        sim.start()
        Await.result(sim.failure, 5.seconds) must beLike { case Fault.DeviceFailure(_, e) =>
          e.getMessage must beEqualTo("A")
        }
        val deadline = System.currentTimeMillis() + 5000
        while (received.size() < 2 && System.currentTimeMillis() < deadline) Thread.sleep(10)
        received.asScala.toList.map {
          case Fault.DeviceFailure(_, e) => e.getClass.getSimpleName
          case other => other.toString
        } must beEqualTo(List("RuntimeException", "PinViolation"))
      } finally {
        sim.stop()
        closable.close()
      }
    }
  }
}
