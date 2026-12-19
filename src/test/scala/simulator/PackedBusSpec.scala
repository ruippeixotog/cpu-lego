package simulator

import java.lang.management.ManagementFactory

import scala.collection.mutable.ListBuffer

import com.sun.management.ThreadMXBean
import core.*
import testkit.*

class PackedBusSpec extends BaseSpec {

  private def emptyProcessor: GateProcessor =
    GateProcessor.setup(Circuit(Nil, Nil), Config.default, Map.empty)

  private def busOf(width: Int): Ports = Vector.fill(width)(new Port)

  private def device(onAttachBody: DeviceContext => Unit): Device = new Device {
    def onAttach(ctx: DeviceContext): Unit = onAttachBody(ctx)
  }

  /** An Engine with only the bus-level operations, recording how the packed defaults reach it. */
  private class StubEngine extends Engine with EngineState {
    val busSets = ListBuffer.empty[(Ports, Seq[Boolean])]
    val busReleases = ListBuffer.empty[Ports]
    val portSets = ListBuffer.empty[(Port, Option[Boolean])]

    def set(port: Port, value: Option[Boolean]): Unit = portSets += ((port, value))
    def set(bus: Ports, values: Seq[Boolean]): Unit = busSets += ((bus, values))
    def release(bus: Ports): Unit = busReleases += bus
    def get(port: Port): Option[Boolean] = None
    def get(bus: Ports): Vector[Option[Boolean]] = bus.map(_ => None)
    override def readBits(bus: Ports): Long = PackedBus.readBits(bus, get)
    override def floatingMask(bus: Ports): Long = PackedBus.floatingMask(bus, get)
    def runTo(deadline: Long): Unit = ()
    def step(): Unit = ()
    def tick: Long = 0
    def faults: Seq[Fault] = Nil
    def snapshot: EngineState = this
    def watch(port: Port)(callback: Option[Boolean] => Unit): Unit = ()
    def watch(bus: Ports)(callback: BusUpdate => Unit): Unit = ()
    def attach(device: Device): DeviceHandle = () => ()
  }

  "Packed bus access" should {

    "pack bus(0) as the LSB, with floating bits reading as 0" in {
      val bus = busOf(8)
      val sim = emptyProcessor.set(bus(0), true).set(bus(2), true).set(bus(7), false).run()
      sim.readBits(bus) must beEqualTo(0x05L)
      sim.floatingMask(bus) must beEqualTo(0x7aL)
    }

    "round-trip a masked device drive, then read the bits and the floating mask" in {
      val bus = busOf(8)
      val seen = ListBuffer.empty[(Long, Long)]
      val in = new Port
      val driver = device(ctx => {
        ctx.driveBits(bus, 0xffL, 1)
        // Masked drive: low nibble driven from 0xa5, high nibble released.
        ctx.onRise(in)(ctx.driveBits(bus, 0xa5L, 0x0fL, 1))
      })
      val reader = device(ctx =>
        ctx.onChange(bus*) {
          seen += ((ctx.readBits(bus), ctx.floatingMask(bus)))
        }
      )
      val sim = emptyProcessor.attach(reader).attach(driver).runTo(1)
      sim.readBits(bus) must beEqualTo(0xffL)
      sim.floatingMask(bus) must beEqualTo(0L)
      // The masked drive lands at tick 2; the released high bits re-resolve a wire delay later.
      val sim2 = sim.set(in, true).runTo(3)
      sim2.readBits(bus) must beEqualTo(0x05L)
      sim2.floatingMask(bus) must beEqualTo(0xf0L)
      seen.last must beEqualTo((0x05L, 0xf0L))
    }

    "release a whole bus after the release delay" in {
      val bus = busOf(4)
      val in = new Port
      val dev = device(ctx => {
        ctx.driveBits(bus, 0xfL, 1)
        ctx.onRise(in)(ctx.release(bus, 2))
      })
      val sim = emptyProcessor.attach(dev).runTo(1)
      sim.readBits(bus) must beEqualTo(0xfL)
      val sim2 = sim.set(in, true).runTo(1)
      sim2.runTo(2).readBits(bus) must beEqualTo(0xfL)
      // The release lands at tick 3; the groups re-resolve a wire delay later.
      sim2.runTo(4).floatingMask(bus) must beEqualTo(0xfL)
    }

    "mix gate and device drivers on one bus, with contention in the floating mask" in {
      val bus = busOf(4)
      val x, y = new Port
      // The NAND drives bus(3) low; the device drives the low bits and contends on bus(3).
      val circuit = Circuit(List(NAND(x, y, bus(3))), Nil)
      val dev = device(ctx => ctx.driveBits(bus, 0xdL, 1))
      val sim = GateProcessor
        .setup(circuit, Config.default, Map.empty)
        .attach(dev)
        .set(x, true)
        .set(y, true)
        .runTo(2)
      sim.readBits(bus) must beEqualTo(0x5L)
      sim.floatingMask(bus) must beEqualTo(0x8L)
      sim.get(bus(3)) must beNone
    }

    "drive and read a full 64-bit bus, including bit 63" in {
      val bus = busOf(64)
      val dev = device(ctx => ctx.driveBits(bus, Long.MinValue | 0x5L, 1))
      val sim = emptyProcessor.attach(dev).runTo(1)
      sim.readBits(bus) must beEqualTo(Long.MinValue | 0x5L)
      sim.floatingMask(bus) must beEqualTo(0L)
      val engine = new GateEngine(emptyProcessor)
      engine.setBits(bus, -1L)
      engine.runTo(0)
      engine.readBits(bus) must beEqualTo(-1L)
      engine.releaseBits(bus)
      engine.runTo(1)
      engine.floatingMask(bus) must beEqualTo(-1L)
    }

    "reject buses wider than 64 bits on every surface" in {
      val bus = busOf(65)
      emptyProcessor.readBits(bus) must throwA[IllegalArgumentException]
      emptyProcessor.floatingMask(bus) must throwA[IllegalArgumentException]
      emptyProcessor.setBits(bus, 0L) must throwA[IllegalArgumentException]
      val engine = new GateEngine(emptyProcessor)
      engine.setBits(bus, 0L) must throwA[IllegalArgumentException]
      engine.watch(bus)(_ => ()) must throwA[IllegalArgumentException]
      val dev = device(ctx => ctx.driveBits(bus, 0L, 1))
      emptyProcessor.attach(dev) must throwA[IllegalArgumentException]
      val sim = RefSim(Circuit(Nil, Nil))
      sim.readBits(bus) must throwA[IllegalArgumentException]
      sim.setBits(bus, 0L) must throwA[IllegalArgumentException]
      sim.watch(bus)(_ => ()) must throwA[IllegalArgumentException]
    }

    "reject a packed drive delay below 1" in {
      val bus = busOf(4)
      val dev = device(ctx => ctx.driveBits(bus, 0xfL, 0))
      emptyProcessor.attach(dev) must throwA[IllegalArgumentException]
    }

    "let a single-pin drive supersede only its pin of a pending packed drive" in {
      val bus = busOf(4)
      val in = new Port
      val dev = device(ctx => {
        ctx.driveBits(bus, 0xfL, 5)
        ctx.onRise(in)(ctx.drive(bus(0), Some(false), 2))
      })
      val sim = emptyProcessor.attach(dev).set(in, true).runTo(2)
      sim.readBits(bus) must beEqualTo(0L)
      sim.floatingMask(bus) must beEqualTo(0xeL)
      // The remaining bits of the packed drive still land at tick 5; bit 0 is not overwritten.
      val sim2 = sim.runTo(5)
      sim2.readBits(bus) must beEqualTo(0xeL)
      sim2.floatingMask(bus) must beEqualTo(0L)
    }

    "let a packed drive supersede a pending single-pin drive" in {
      val bus = busOf(4)
      val in = new Port
      val dev = device(ctx => {
        ctx.drive(bus(0), Some(true), 5)
        ctx.onRise(in)(ctx.driveBits(bus, 0x2L, 2))
      })
      val sim = emptyProcessor.attach(dev).set(in, true).runTo(5)
      sim.readBits(bus) must beEqualTo(0x2L)
      sim.floatingMask(bus) must beEqualTo(0L)
    }

    "cancel a pending packed drive on detach" in {
      val bus = busOf(4)
      val dev = device(ctx => ctx.driveBits(bus, 0xfL, 5))
      val engine = new GateEngine(emptyProcessor)
      val handle = engine.attach(dev)
      engine.runTo(0)
      handle.detach()
      engine.runTo(10)
      engine.floatingMask(bus) must beEqualTo(0xfL)
    }

    "apply the Engine packed defaults through the bus-level operations" in {
      val bus = busOf(4)
      val engine = new StubEngine
      engine.setBits(bus, 0xaL)
      engine.releaseBits(bus)
      engine.busSets.toList must beEqualTo(List((bus, Vector(false, true, false, true))))
      engine.busReleases.toList must beEqualTo(List(bus))
      engine.portSets.toList must beEqualTo(Nil)
    }

    "set, read and release bits through the Engine and its snapshot" in {
      val bus = busOf(8)
      val engine = new GateEngine(emptyProcessor)
      engine.setBits(bus, 0xa5L)
      engine.runTo(0)
      engine.readBits(bus) must beEqualTo(0xa5L)
      engine.floatingMask(bus) must beEqualTo(0L)
      engine.snapshot.readBits(bus) must beEqualTo(0xa5L)
      engine.snapshot.floatingMask(bus) must beEqualTo(0L)
      engine.releaseBits(bus)
      engine.runTo(1)
      engine.readBits(bus) must beEqualTo(0L)
      engine.floatingMask(bus) must beEqualTo(0xffL)
    }
  }

  "A bus watch" should {

    "coalesce a multi-bit change in one instant into one notification" in {
      val bus = busOf(8)
      val engine = new GateEngine(emptyProcessor)
      val seen = ListBuffer.empty[BusUpdate]
      engine.watch(bus)(seen += _)
      engine.setBits(bus, 0xa5L)
      engine.runTo(0)
      seen.toList must beEqualTo(List(BusUpdate(bus, 0xa5L, 0L)))
      engine.setBits(bus, 0x5aL)
      engine.runTo(1)
      seen.toList must beEqualTo(List(BusUpdate(bus, 0xa5L, 0L), BusUpdate(bus, 0x5aL, 0L)))
    }

    "not fire when an instant's net change is none" in {
      val bus = busOf(4)
      val engine = new GateEngine(emptyProcessor)
      val seen = ListBuffer.empty[BusUpdate]
      engine.watch(bus)(seen += _)
      engine.setBits(bus, 0xfL)
      engine.runTo(0)
      // Both drives land in one tick: the bus returns to its previous value within the instant.
      engine.setBits(bus, 0x0L)
      engine.setBits(bus, 0xfL)
      engine.runTo(1)
      seen.toList must beEqualTo(List(BusUpdate(bus, 0xfL, 0L)))
    }

    "report the floating mask as bits float and are driven" in {
      val bus = busOf(4)
      val engine = new GateEngine(emptyProcessor)
      val seen = ListBuffer.empty[BusUpdate]
      engine.watch(bus)(seen += _)
      engine.setBits(bus, 0x5L)
      engine.runTo(0)
      engine.releaseBits(bus)
      engine.runTo(2)
      seen.toList must beEqualTo(List(BusUpdate(bus, 0x5L, 0L), BusUpdate(bus, 0L, 0xfL)))
    }

    "notify bus watchers when a detach releases the bus" in {
      val bus = busOf(4)
      val engine = new GateEngine(emptyProcessor)
      val seen = ListBuffer.empty[BusUpdate]
      engine.watch(bus)(seen += _)
      val handle = engine.attach(device(ctx => ctx.driveBits(bus, 0xfL, 1)))
      // The drive lands at tick 1; the groups have not re-resolved yet when the device detaches.
      engine.runTo(1)
      seen.toList must beEqualTo(List(BusUpdate(bus, 0xfL, 0L)))
      handle.detach()
      seen.toList must beEqualTo(List(BusUpdate(bus, 0xfL, 0L), BusUpdate(bus, 0L, 0xfL)))
      engine.runTo(5)
      seen.size must beEqualTo(2)
    }

    "notify bus watchers of a detach once the groups re-resolve" in {
      val bus = busOf(4)
      val engine = new GateEngine(emptyProcessor)
      val seen = ListBuffer.empty[BusUpdate]
      engine.watch(bus)(seen += _)
      val handle = engine.attach(device(ctx => ctx.driveBits(bus, 0xfL, 1)))
      // Run past the wire delay so the groups resolve to the driven value before the detach.
      engine.runTo(2)
      handle.detach()
      engine.runTo(5)
      seen.toList must beEqualTo(List(BusUpdate(bus, 0xfL, 0L), BusUpdate(bus, 0L, 0xfL)))
    }

    "coalesce on a live Sim, reporting the current value first" in {
      val bus = busOf(8)
      val sim = RefSim(Circuit(Nil, Nil))
      val seen = new java.util.concurrent.ConcurrentLinkedQueue[BusUpdate]()
      sim.start()
      try {
        val closable = sim.watch(bus)(u => { seen.offer(u); () })
        def waitFor(n: Int): List[BusUpdate] = {
          val deadline = System.currentTimeMillis() + 5000
          while (seen.size() < n && System.currentTimeMillis() < deadline) Thread.sleep(10)
          seen.toArray.toList.map(_.asInstanceOf[BusUpdate])
        }
        waitFor(1) must beEqualTo(List(BusUpdate(bus, 0L, 0xffL)))
        sim.setBits(bus, 0xa5L)
        waitFor(2) must beEqualTo(List(BusUpdate(bus, 0L, 0xffL), BusUpdate(bus, 0xa5L, 0L)))
        sim.readBits(bus) must beEqualTo(0xa5L)
        sim.releaseBits(bus)
        waitFor(3).last must beEqualTo(BusUpdate(bus, 0L, 0xffL))
        closable.close()
      } finally sim.stop()
    }
  }

  "Packed device access" should {

    "allocate nothing per readBits/floatingMask call in device code" in {
      val bean = ManagementFactory.getThreadMXBean.asInstanceOf[ThreadMXBean]
      bean.isThreadAllocatedMemorySupported must beTrue
      bean.setThreadAllocatedMemoryEnabled(true)
      val bus = busOf(32)
      val in = new Port
      var allocated = -1L
      var checksum = 0L
      val dev = device(ctx => {
        // Low half driven by the device itself, high half floating: both read paths stay allocation-free.
        ctx.driveBits(bus, 0xbeefL, 0xffffL, 1)
        ctx.onRise(in) {
          var i = 0
          while (i < 100000) { checksum += ctx.readBits(bus) + ctx.floatingMask(bus); i += 1 }
          // Best of three measured rounds: a one-off JIT compilation allocation must not count as per-call allocation.
          allocated = Long.MaxValue
          var round = 0
          while (round < 3) {
            val before = bean.getThreadAllocatedBytes(Thread.currentThread().getId)
            i = 0
            while (i < 100000) { checksum += ctx.readBits(bus) + ctx.floatingMask(bus); i += 1 }
            allocated = math.min(allocated, bean.getThreadAllocatedBytes(Thread.currentThread().getId) - before)
            round += 1
          }
        }
      })
      emptyProcessor.attach(dev).runTo(1).set(in, true).runTo(1)
      checksum must not(beEqualTo(0L))
      allocated must beEqualTo(0L)
    }

    "allocate per driveBits call independently of the bus width, unlike per-pin drives" in {
      val bean = ManagementFactory.getThreadMXBean.asInstanceOf[ThreadMXBean]
      bean.isThreadAllocatedMemorySupported must beTrue
      bean.setThreadAllocatedMemoryEnabled(true)
      val bus = busOf(32)
      val in = new Port
      var packedAllocated = -1L
      var perPinAllocated = -1L
      val dev = device(ctx =>
        ctx.onRise(in) {
          var i = 0
          while (i < 1000) { ctx.driveBits(bus, i.toLong, 1000); i += 1 }
          var before = bean.getThreadAllocatedBytes(Thread.currentThread().getId)
          i = 0
          while (i < 10000) { ctx.driveBits(bus, i.toLong, 1000); i += 1 }
          packedAllocated = bean.getThreadAllocatedBytes(Thread.currentThread().getId) - before
          i = 0
          while (i < 1000) {
            var j = 0
            while (j < bus.length) { ctx.drive(bus(j), Some(((i >>> j) & 1) != 0), 1000); j += 1 }
            i += 1
          }
          before = bean.getThreadAllocatedBytes(Thread.currentThread().getId)
          i = 0
          while (i < 10000) {
            var j = 0
            while (j < bus.length) { ctx.drive(bus(j), Some(((i >>> j) & 1) != 0), 1000); j += 1 }
            i += 1
          }
          perPinAllocated = bean.getThreadAllocatedBytes(Thread.currentThread().getId) - before
        }
      )
      emptyProcessor.attach(dev).set(in, true).runTo(0)
      // One packed drive is one scheduled event, however wide the bus; per-pin drives schedule one event per pin.
      packedAllocated must beLessThan(perPinAllocated / 4)
    }
  }
}
