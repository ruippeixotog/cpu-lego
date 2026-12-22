package simulator

import scala.collection.mutable.ListBuffer

import core.*
import testkit.*

class DeviceSpec extends BaseSpec {

  /** A processor over an empty circuit whose board pins are `ports`: devices may only attach to pins. */
  private def emptyProcessor(ports: Port*): GateProcessor =
    GateProcessor.setup(Circuit(Nil, Nil).withPins(boardPins(ports)), Config.default, Map.empty)

  private def recordingDevice(
      onAttachBody: DeviceContext => Unit = _ => (),
      onDetachBody: () => Unit = () => ()
  ): Device = new Device {
    def onAttach(ctx: DeviceContext): Unit = onAttachBody(ctx)
    override def onDetach(): Unit = onDetachBody()
  }

  "A device" should {

    "see initial levels at power-on, before the first runTo" in {
      val seen = ListBuffer.empty[Option[Boolean]]
      val floating = new Port
      val dev = recordingDevice(ctx => {
        seen += ctx.read(High)
        seen += ctx.read(Low)
        seen += ctx.read(floating)
      })
      emptyProcessor(floating).attach(dev)
      seen.toList must beEqualTo(List(Some(true), Some(false), None))
    }

    "run callbacks after the instant, seeing post-instant values only" in {
      val seen = ListBuffer.empty[Option[Boolean]]
      val p = new Port
      val dev = recordingDevice(ctx => ctx.onChange(p)(seen += ctx.read(p)))
      // Both drives land in one tick: mid-tick the port is true, post-tick it is false.
      val sim = emptyProcessor(p).attach(dev).set(p, true).set(p, false).run()
      seen.toList must beEqualTo(List(Some(false)))
    }

    "fire each registration at most once per instant" in {
      val seen = ListBuffer.empty[String]
      val a, b = new Port
      val dev = recordingDevice(ctx => ctx.onChange(a, b)(seen += "fired"))
      val sim = emptyProcessor(a, b).attach(dev).set(a, true).set(b, true).run()
      seen.toList must beEqualTo(List("fired"))
    }

    "run callbacks once per instant, after zero-delay events of the same instant" in {
      val seen = ListBuffer.empty[Option[Boolean]]
      val in, out, en = new Port
      val circuit = Circuit(List(Switch(in, out, en)), Nil)
        .withPins(Vector(Pin("en", Some(Direction.Input), en), Pin("out", Some(Direction.Output), out)))
      val dev = recordingDevice(ctx => ctx.onChange(en, out)(seen += ctx.read(out)))
      val settled = GateProcessor.setup(circuit, Config.default, Map.empty).set(in, true).set(en, false).run()
      settled.attach(dev).set(en, true).run()
      seen.toList must beEqualTo(List(Some(true)))
    }

    "run callbacks in attach order, then registration order" in {
      val seen = ListBuffer.empty[String]
      val p = new Port
      val first = recordingDevice(ctx => {
        ctx.onChange(p)(seen += "first-change")
        ctx.onRise(p)(seen += "first-rise")
      })
      val second = recordingDevice(ctx => ctx.onChange(p)(seen += "second-change"))
      val sim = emptyProcessor(p).attach(first).attach(second).set(p, true).run()
      seen.toList must beEqualTo(List("first-change", "first-rise", "second-change"))
    }

    "fire onRise on None to true and onFall on None to false, but neither on a transition to None" in {
      val seen = ListBuffer.empty[String]
      val p = new Port
      val dev = recordingDevice(ctx => {
        ctx.onRise(p)(seen += "rise")
        ctx.onFall(p)(seen += "fall")
        ctx.onChange(p)(seen += "change")
      })
      val sim = emptyProcessor(p).attach(dev).set(p, true).run().set(p, None).run().set(p, false).run()
      seen.toList must beEqualTo(List("rise", "change", "change", "fall", "change"))
    }

    "apply a drive exactly its delay later" in {
      val in, out = new Port
      val dev = recordingDevice(ctx => ctx.onRise(in)(ctx.drive(out, Some(true), 3.ns)))
      val sim = emptyProcessor(in, out).attach(dev).set(in, false).runTo(SimTime.Zero).set(in, true).runTo(SimTime.Zero)
      sim.runTo(SimTime.Zero + 2.ns).get(out) must beNone
      sim.runTo(SimTime.Zero + 3.ns).get(out) must beSome(true)
    }

    "let a new drive supersede the same device's pending drives of the pin at or after its time" in {
      val in, out = new Port
      val dev = recordingDevice(ctx => {
        ctx.onRise(in)(ctx.drive(out, Some(true), 5.ns))
        ctx.onFall(in)(ctx.drive(out, Some(false), 2.ns))
      })
      val sim = emptyProcessor(in, out)
        .attach(dev)
        .set(in, false)
        .runTo(SimTime.Zero)
        .set(in, true)
        .runTo(SimTime.Zero)
        .set(in, false)
        .runTo(SimTime.Zero)
      sim.runTo(SimTime.Zero + 1.ns).get(out) must beNone
      sim.runTo(SimTime.Zero + 2.ns).get(out) must beSome(false)
      // The true drive scheduled for 5 ns was cancelled by the false drive scheduled for 2 ns.
      sim.runTo(SimTime.Zero + 5.ns).get(out) must beSome(false)
    }

    "leave an earlier drive alone when a later drive supersedes only later ones" in {
      val in, out = new Port
      val dev = recordingDevice(ctx => {
        ctx.onRise(in)(ctx.drive(out, Some(true), 2.ns))
        ctx.onFall(in)(ctx.drive(out, Some(false), 5.ns))
      })
      val sim = emptyProcessor(in, out)
        .attach(dev)
        .set(in, false)
        .runTo(SimTime.Zero)
        .set(in, true)
        .runTo(SimTime.Zero)
        .set(in, false)
        .runTo(SimTime.Zero)
      sim.runTo(SimTime.Zero + 2.ns).get(out) must beSome(true)
      sim.runTo(SimTime.Zero + 5.ns).get(out) must beSome(false)
    }

    "release a pin after the release delay" in {
      val in, out = new Port
      val dev = recordingDevice(ctx => {
        ctx.onRise(in)(ctx.drive(out, Some(true), 1.ns))
        ctx.onFall(in)(ctx.release(out, 2.ns))
      })
      val sim =
        emptyProcessor(in, out).attach(dev).set(in, false).runTo(SimTime.Zero).set(in, true).runTo(SimTime.Zero + 1.ns)
      sim.get(out) must beSome(true)
      val sim2 = sim.set(in, false).runTo(SimTime.Zero + 1.ns)
      sim2.runTo(SimTime.Zero + 2.ns).get(out) must beSome(true)
      // The release lands at 3 ns; the group re-resolves a wire delay later.
      sim2.runTo(SimTime.Zero + 4.ns).get(out) must beNone
    }

    "reject a non-positive drive delay, recording the failure as a fault" in {
      val p = new Port
      val dev = recordingDevice(ctx => ctx.drive(p, Some(true), 0.ns))
      val sim = emptyProcessor(p).attach(dev).runTo(SimTime.Zero + 10.ns)
      sim.get(p) must beNone
      sim.faults must contain(beLike { case Fault.DeviceFailure(_, e) =>
        e must beAnInstanceOf[IllegalArgumentException]
      })
    }

    "record a throwing callback as a fault, run the other callbacks, and stay attached" in {
      val seen = ListBuffer.empty[String]
      val p = new Port
      var calls = 0
      val dev = recordingDevice(ctx =>
        ctx.onRise(p) {
          calls += 1
          if (calls == 1) throw new RuntimeException("boom")
          seen += "second rise"
        }
      )
      val other = recordingDevice(ctx => ctx.onRise(p)(seen += "other"))
      val sim = emptyProcessor(p)
        .attach(dev)
        .attach(other)
        .set(p, true)
        .run()
        .set(p, false)
        .run()
        .set(p, true)
        .run()
      seen.toList must beEqualTo(List("other", "second rise", "other"))
      sim.faults must contain(beLike { case Fault.DeviceFailure(_, e) =>
        e.getMessage must beEqualTo("boom")
      })
    }

    "record a throwing onAttach as a fault and stay attached" in {
      val seen = ListBuffer.empty[String]
      val p = new Port
      val dev = recordingDevice(ctx => {
        ctx.onRise(p)(seen += "rise")
        throw new RuntimeException("boom")
      })
      val sim = emptyProcessor(p).attach(dev).set(p, true).run()
      seen.toList must beEqualTo(List("rise"))
      sim.faults must contain(beLike { case Fault.DeviceFailure(_, e) =>
        e.getMessage must beEqualTo("boom")
      })
    }

    "record a throwing onDetach as a fault and still detach" in {
      val in, out = new Port
      val dev = recordingDevice(
        ctx => ctx.onRise(in)(ctx.drive(out, Some(true), 1.ns)),
        () => throw new RuntimeException("boom")
      )
      val engine = new GateEngine(emptyProcessor(in, out))
      val handle = engine.attach(dev)
      engine.set(in, Some(true))
      engine.runTo(SimTime.Zero + 1.ns)
      engine.get(out) must beSome(true)
      handle.detach()
      engine.runTo(SimTime.Zero + 3.ns)
      engine.get(out) must beNone
      engine.faults must contain(beLike { case Fault.DeviceFailure(_, e) =>
        e.getMessage must beEqualTo("boom")
      })
    }

    "report contention between a device and a gate as a fault" in {
      val x, y, gateOut, devicePort, witness = new Port
      val circuit = Circuit(List(NAND(x, y, gateOut)), List((gateOut, devicePort), (gateOut, witness)))
        .withPins(Vector(Pin("device", Some(Direction.Inout), devicePort)))
      val dev = recordingDevice(ctx => ctx.drive(devicePort, Some(true), 1.ns))
      val sim = GateProcessor
        .setup(circuit, Config.default, Map.empty)
        .attach(dev)
        .set(x, true)
        .set(y, true)
        .runTo(SimTime.Zero + 60.ns)
      sim.get(witness) must beNone
      sim.faults must contain(beLike { case Fault.Contention(_, values) =>
        values.sorted must beEqualTo(List(false, true))
      })
    }

    "report contention between a device and a gate driving the same port" in {
      val x, y, o = new Port
      val dev = recordingDevice(ctx => ctx.drive(o, Some(true), 1.ns))
      val sim = GateProcessor
        .setup(
          Circuit(List(NAND(x, y, o)), Nil).withPins(Vector(Pin("o", Some(Direction.Inout), o))),
          Config.default,
          Map.empty
        )
        .attach(dev)
        .set(x, true)
        .set(y, true)
        .runTo(SimTime.Zero + 60.ns)
      sim.get(o) must beNone
      sim.faults must contain(beLike { case Fault.Contention(_, values) =>
        values.sorted must beEqualTo(List(false, true))
      })
    }

    "report contention between two devices driving the same port" in {
      val p = new Port
      val first = recordingDevice(ctx => ctx.drive(p, Some(true), 1.ns))
      val second = recordingDevice(ctx => ctx.drive(p, Some(false), 1.ns))
      val sim = emptyProcessor(p).attach(first).attach(second).runTo(SimTime.Zero + 60.ns)
      sim.get(p) must beNone
      sim.faults must contain(beLike { case Fault.Contention(_, values) =>
        values.sorted must beEqualTo(List(false, true))
      })
      sim.detach(second).get(p) must beSome(true)
    }

    "treat equal case-class devices as distinct drivers" in {
      val p = new Port
      case class Driver(pin: Port) extends Device {
        var value = true
        def onAttach(ctx: DeviceContext): Unit = ctx.drive(pin, Some(value), 1.ns)
      }
      val first = Driver(p)
      val second = Driver(p)
      second.value = false
      first must beEqualTo(second)
      val sim = emptyProcessor(p).attach(first).attach(second).runTo(SimTime.Zero + 60.ns)
      sim.get(p) must beNone
      sim.faults must contain(beLike { case Fault.Contention(_, values) =>
        values.sorted must beEqualTo(List(false, true))
      })
      sim.detach(second).get(p) must beSome(true)
    }

    "release driven pins on detach, running onDetach once" in {
      val detached = ListBuffer.empty[String]
      val in, out = new Port
      val dev = recordingDevice(
        ctx => ctx.onRise(in)(ctx.drive(out, Some(true), 1.ns)),
        () => detached += "detached"
      )
      val engine = new GateEngine(emptyProcessor(in, out))
      val handle = engine.attach(dev)
      engine.set(in, Some(false))
      engine.runTo(SimTime.Zero)
      engine.set(in, Some(true))
      engine.runTo(SimTime.Zero + 1.ns)
      engine.get(out) must beSome(true)
      handle.detach()
      engine.runTo(SimTime.Zero + 3.ns)
      engine.get(out) must beNone
      handle.detach()
      detached.toList must beEqualTo(List("detached"))
    }

    "leave other devices alone when detaching one" in {
      val in, out = new Port
      val dev = recordingDevice(ctx => ctx.onRise(in)(ctx.drive(out, Some(true), 1.ns)))
      val engine = new GateEngine(emptyProcessor(in, out))
      engine.attach(dev)
      val otherHandle = engine.attach(recordingDevice())
      engine.set(in, Some(true))
      engine.runTo(SimTime.Zero + 1.ns)
      engine.get(out) must beSome(true)
      otherHandle.detach()
      engine.get(out) must beSome(true)
    }

    "cancel a pending drive on detach" in {
      val in, out = new Port
      val dev = recordingDevice(ctx => ctx.drive(out, Some(true), 5.ns))
      val engine = new GateEngine(emptyProcessor(in, out))
      val handle = engine.attach(dev)
      engine.runTo(SimTime.Zero)
      handle.detach()
      engine.runTo(SimTime.Zero + 10.ns)
      engine.get(out) must beNone
    }

    "attach and detach through the Engine adapter" in {
      val in, out = new Port
      val dev = recordingDevice(ctx => ctx.onRise(in)(ctx.drive(out, Some(true), 1.ns)))
      val engine = new GateEngine(emptyProcessor(in, out))
      val handle = engine.attach(dev)
      engine.set(in, Some(true))
      engine.runTo(SimTime.Zero + 1.ns)
      engine.get(out) must beSome(true)
      handle.detach()
      engine.set(in, Some(false))
      engine.set(in, Some(true))
      engine.runTo(SimTime.Zero + 3.ns)
      engine.get(out) must beNone
    }
  }
}
