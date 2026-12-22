package simulator

import java.lang.management.ManagementFactory
import java.util.concurrent.atomic.AtomicLong
import java.util.concurrent.{ConcurrentLinkedQueue, CountDownLatch}

import scala.collection.mutable.ListBuffer
import scala.concurrent.duration.*

import com.sun.management.ThreadMXBean
import core.*
import testkit.*

class PackedBusSpec extends BaseSpec {

  /** A processor over an empty circuit whose board pins are `ports`: devices may only attach to pins. */
  private def emptyProcessor(ports: Port*): GateProcessor =
    GateProcessor.setup(Circuit(Nil, Nil).withPins(boardPins(ports)), Config.default, Map.empty)

  private def busOf(width: Int): Ports = Vector.fill(width)(new Port)

  private def device(onAttachBody: DeviceContext => Unit): Device = new Device {
    def onAttach(ctx: DeviceContext): Unit = onAttachBody(ctx)
  }

  private def watchNew(sim: Sim, bus: Ports): (ConcurrentLinkedQueue[BusUpdate], AutoCloseable) = {
    val seen = new ConcurrentLinkedQueue[BusUpdate]()
    (seen, sim.watch(bus)(u => { seen.offer(u); () }))
  }

  private def waitFor(seen: ConcurrentLinkedQueue[BusUpdate], n: Int): List[BusUpdate] = {
    val deadline = System.currentTimeMillis() + 5000
    while (seen.size() < n && System.currentTimeMillis() < deadline) Thread.sleep(10)
    seen.toArray.toList.map(_.asInstanceOf[BusUpdate])
  }

  "Packed bus access" should {

    "pack bus(0) as the LSB, with undefined bits reading as 0" in {
      val bus = busOf(8)
      val sim = emptyProcessor().set(bus(0), true).set(bus(2), true).set(bus(7), false).run()
      sim.readBits(bus) must beEqualTo(0x05L)
      sim.undefinedMask(bus) must beEqualTo(0x7aL)
    }

    "round-trip a masked device drive, then read the bits and the undefined mask" in {
      val bus = busOf(8)
      val seen = ListBuffer.empty[(Long, Long)]
      val in = new Port
      val driver = device(ctx => {
        ctx.driveBits(bus, 0xffL, 1.ns)
        // Masked drive: low nibble driven from 0xa5, high nibble released.
        ctx.onRise(in)(ctx.driveBits(bus, 0xa5L, 0x0fL, 1.ns))
      })
      val reader = device(ctx =>
        ctx.onChange(bus*) {
          seen += ((ctx.readBits(bus), ctx.undefinedMask(bus)))
        }
      )
      val sim = emptyProcessor((bus :+ in)*).attach(reader).attach(driver).runTo(SimTime.Zero + 1.ns)
      sim.readBits(bus) must beEqualTo(0xffL)
      sim.undefinedMask(bus) must beEqualTo(0L)
      // The masked drive lands at 2 ns; the released high bits re-resolve a wire delay later.
      val sim2 = sim.set(in, true).runTo(SimTime.Zero + 3.ns)
      sim2.readBits(bus) must beEqualTo(0x05L)
      sim2.undefinedMask(bus) must beEqualTo(0xf0L)
      seen.last must beEqualTo((0x05L, 0xf0L))
    }

    "release a whole bus after the release delay" in {
      val bus = busOf(4)
      val in = new Port
      val dev = device(ctx => {
        ctx.driveBits(bus, 0xfL, 1.ns)
        ctx.onRise(in)(ctx.release(bus, 2.ns))
      })
      val sim = emptyProcessor((bus :+ in)*).attach(dev).runTo(SimTime.Zero + 1.ns)
      sim.readBits(bus) must beEqualTo(0xfL)
      val sim2 = sim.set(in, true).runTo(SimTime.Zero + 1.ns)
      sim2.runTo(SimTime.Zero + 2.ns).readBits(bus) must beEqualTo(0xfL)
      // The release lands at 3 ns; the groups re-resolve a wire delay later.
      sim2.runTo(SimTime.Zero + 4.ns).undefinedMask(bus) must beEqualTo(0xfL)
    }

    "mix gate and device drivers on one bus, with contention in the undefined mask" in {
      val bus = busOf(4)
      val x, y = new Port
      // The NAND drives bus(3) low; the device drives the low bits and contends on bus(3).
      val circuit = Circuit(List(NAND(x, y, bus(3))), Nil).withPins(boardPins(bus))
      val dev = device(ctx => ctx.driveBits(bus, 0xdL, 1.ns))
      val sim = GateProcessor
        .setup(circuit, Config.default, Map.empty)
        .attach(dev)
        .set(x, true)
        .set(y, true)
        .runTo(SimTime.Zero + 2.ns)
      sim.readBits(bus) must beEqualTo(0x5L)
      sim.undefinedMask(bus) must beEqualTo(0x8L)
      sim.get(bus(3)) must beNone
    }

    "drive and read a full 64-bit bus, including bit 63" in {
      val bus = busOf(64)
      val dev = device(ctx => ctx.driveBits(bus, Long.MinValue | 0x5L))
      val sim = emptyProcessor(bus*).attach(dev).runTo(SimTime.Zero + 1.ns)
      sim.readBits(bus) must beEqualTo(Long.MinValue | 0x5L)
      sim.undefinedMask(bus) must beEqualTo(0L)
      val engine = new GateEngine(emptyProcessor(bus*))
      engine.setBits(bus, -1L)
      engine.runTo(SimTime.Zero)
      engine.readBits(bus) must beEqualTo(-1L)
      engine.releaseBits(bus)
      engine.runTo(SimTime.Zero + 1.ns)
      engine.undefinedMask(bus) must beEqualTo(-1L)
    }

    "reject buses wider than 64 bits on every surface" in {
      val bus = busOf(65)
      emptyProcessor().readBits(bus) must throwA[IllegalArgumentException]
      emptyProcessor().undefinedMask(bus) must throwA[IllegalArgumentException]
      val engine = new GateEngine(emptyProcessor())
      engine.setBits(bus, 0L) must throwA[IllegalArgumentException]
      engine.watch(bus)(_ => ()) must throwA[IllegalArgumentException]
      val dev = device(ctx => ctx.driveBits(bus, 0L, 1.ns))
      emptyProcessor().attach(dev).faults must contain(beLike { case Fault.DeviceFailure(_, e) =>
        e must beAnInstanceOf[IllegalArgumentException]
      })
      val sim = RefSim(Circuit(Nil, Nil))
      sim.readBits(bus) must throwA[IllegalArgumentException]
      sim.setBits(bus, 0L) must throwA[IllegalArgumentException]
      sim.watch(bus)(_ => ()) must throwA[IllegalArgumentException]
    }

    "reject a non-positive packed drive delay, recording the failure as a fault" in {
      val bus = busOf(4)
      val dev = device(ctx => ctx.driveBits(bus, 0xfL, SimDuration.Zero))
      val sim = emptyProcessor(bus*).attach(dev).runTo(SimTime.Zero + 10.ns)
      sim.undefinedMask(bus) must beEqualTo(0xfL)
      sim.faults must contain(beLike { case Fault.DeviceFailure(_, e) =>
        e must beAnInstanceOf[IllegalArgumentException]
      })
    }

    "let a single-pin drive supersede only its pin of a pending packed drive" in {
      val bus = busOf(4)
      val in = new Port
      val dev = device(ctx => {
        ctx.driveBits(bus, 0xfL, 5.ns)
        ctx.onRise(in)(ctx.drive(bus(0), Some(false), 2.ns))
      })
      val sim = emptyProcessor((bus :+ in)*).attach(dev).set(in, true).runTo(SimTime.Zero + 2.ns)
      sim.readBits(bus) must beEqualTo(0L)
      sim.undefinedMask(bus) must beEqualTo(0xeL)
      // The remaining bits of the packed drive still land at 5 ns; bit 0 is not overwritten.
      val sim2 = sim.runTo(SimTime.Zero + 5.ns)
      sim2.readBits(bus) must beEqualTo(0xeL)
      sim2.undefinedMask(bus) must beEqualTo(0L)
    }

    "let a packed drive supersede a pending single-pin drive" in {
      val bus = busOf(4)
      val in = new Port
      val dev = device(ctx => {
        ctx.drive(bus(0), Some(true), 5.ns)
        ctx.onRise(in)(ctx.driveBits(bus, 0x2L, 2.ns))
      })
      val sim = emptyProcessor((bus :+ in)*).attach(dev).set(in, true).runTo(SimTime.Zero + 5.ns)
      sim.readBits(bus) must beEqualTo(0x2L)
      sim.undefinedMask(bus) must beEqualTo(0L)
    }

    "cancel a pending packed drive on detach" in {
      val bus = busOf(4)
      val dev = device(ctx => ctx.driveBits(bus, 0xfL, 5.ns))
      val engine = new GateEngine(emptyProcessor(bus*))
      val handle = engine.attach(dev)
      engine.runTo(SimTime.Zero)
      handle.detach()
      engine.runTo(SimTime.Zero + 10.ns)
      engine.undefinedMask(bus) must beEqualTo(0xfL)
    }

    "set, read and release bits through the Engine and its snapshot" in {
      val bus = busOf(8)
      val engine = new GateEngine(emptyProcessor())
      engine.setBits(bus, 0xa5L)
      engine.runTo(SimTime.Zero)
      engine.readBits(bus) must beEqualTo(0xa5L)
      engine.undefinedMask(bus) must beEqualTo(0L)
      engine.snapshot.readBits(bus) must beEqualTo(0xa5L)
      engine.snapshot.undefinedMask(bus) must beEqualTo(0L)
      engine.releaseBits(bus)
      engine.runTo(SimTime.Zero + 1.ns)
      engine.readBits(bus) must beEqualTo(0L)
      engine.undefinedMask(bus) must beEqualTo(0xffL)
    }
  }

  "A bus watch" should {

    "coalesce a multi-bit change in one instant into one notification" in {
      val bus = busOf(8)
      val engine = new GateEngine(emptyProcessor())
      val seen = ListBuffer.empty[BusUpdate]
      engine.watch(bus)(seen += _)
      engine.setBits(bus, 0xa5L)
      engine.runTo(SimTime.Zero)
      seen.toList must beEqualTo(List(BusUpdate(bus, 0xa5L, 0L)))
      engine.setBits(bus, 0x5aL)
      engine.runTo(SimTime.Zero + 1.ns)
      seen.toList must beEqualTo(List(BusUpdate(bus, 0xa5L, 0L), BusUpdate(bus, 0x5aL, 0L)))
    }

    "not fire when an instant's net change is none" in {
      val bus = busOf(4)
      val engine = new GateEngine(emptyProcessor())
      val seen = ListBuffer.empty[BusUpdate]
      engine.watch(bus)(seen += _)
      engine.setBits(bus, 0xfL)
      engine.runTo(SimTime.Zero)
      // Both drives land in one instant: the bus returns to its previous value within the instant.
      engine.setBits(bus, 0x0L)
      engine.setBits(bus, 0xfL)
      engine.runTo(SimTime.Zero + 1.ns)
      seen.toList must beEqualTo(List(BusUpdate(bus, 0xfL, 0L)))
    }

    "report the undefined mask as bits float and are driven" in {
      val bus = busOf(4)
      val engine = new GateEngine(emptyProcessor())
      val seen = ListBuffer.empty[BusUpdate]
      engine.watch(bus)(seen += _)
      engine.setBits(bus, 0x5L)
      engine.runTo(SimTime.Zero)
      engine.releaseBits(bus)
      engine.runTo(SimTime.Zero + 2.ns)
      seen.toList must beEqualTo(List(BusUpdate(bus, 0x5L, 0L), BusUpdate(bus, 0L, 0xfL)))
    }

    "notify bus watchers when a detach releases the bus" in {
      val bus = busOf(4)
      val engine = new GateEngine(emptyProcessor(bus*))
      val seen = ListBuffer.empty[BusUpdate]
      engine.watch(bus)(seen += _)
      val handle = engine.attach(device(ctx => ctx.driveBits(bus, 0xfL, 1.ns)))
      // The drive lands at 1 ns; the groups have not re-resolved yet when the device detaches.
      engine.runTo(SimTime.Zero + 1.ns)
      seen.toList must beEqualTo(List(BusUpdate(bus, 0xfL, 0L)))
      handle.detach()
      seen.toList must beEqualTo(List(BusUpdate(bus, 0xfL, 0L), BusUpdate(bus, 0L, 0xfL)))
      engine.runTo(SimTime.Zero + 5.ns)
      seen.size must beEqualTo(2)
    }

    "notify bus watchers of a detach once the groups re-resolve" in {
      val bus = busOf(4)
      val engine = new GateEngine(emptyProcessor(bus*))
      val seen = ListBuffer.empty[BusUpdate]
      engine.watch(bus)(seen += _)
      val handle = engine.attach(device(ctx => ctx.driveBits(bus, 0xfL, 1.ns)))
      // Run past the wire delay so the groups resolve to the driven value before the detach.
      engine.runTo(SimTime.Zero + 2.ns)
      handle.detach()
      engine.runTo(SimTime.Zero + 5.ns)
      seen.toList must beEqualTo(List(BusUpdate(bus, 0xfL, 0L), BusUpdate(bus, 0L, 0xfL)))
    }

    "coalesce on a live Sim, reporting the current value first" in {
      val bus = busOf(8)
      val sim = RefSim(Circuit(Nil, Nil))
      sim.start()
      try {
        val (seen, closable) = watchNew(sim, bus)
        waitFor(seen, 1) must beEqualTo(List(BusUpdate(bus, 0L, 0xffL)))
        sim.setBits(bus, 0xa5L)
        waitFor(seen, 2) must beEqualTo(List(BusUpdate(bus, 0L, 0xffL), BusUpdate(bus, 0xa5L, 0L)))
        sim.readBits(bus) must beEqualTo(0xa5L)
        sim.releaseBits(bus)
        waitFor(seen, 3).last must beEqualTo(BusUpdate(bus, 0L, 0xffL))
        closable.close()
      } finally sim.stop()
    }

    "report the current value to every new watcher on a live Sim" in {
      val bus = busOf(4)
      val sim = RefSim(Circuit(Nil, Nil))
      sim.start()
      try {
        val (first, firstClosable) = watchNew(sim, bus)
        waitFor(first, 1) must beEqualTo(List(BusUpdate(bus, 0L, 0xfL)))
        sim.setBits(bus, 0x5L)
        waitFor(first, 2).last must beEqualTo(BusUpdate(bus, 0x5L, 0L))
        // A second watcher on the idle, already-observed bus still gets the current value.
        val (second, secondClosable) = watchNew(sim, bus)
        waitFor(second, 1) must beEqualTo(List(BusUpdate(bus, 0x5L, 0L)))
        firstClosable.close()
        secondClosable.close()
        // And so does a watcher registered after the earlier ones closed.
        val (third, thirdClosable) = watchNew(sim, bus)
        waitFor(third, 1) must beEqualTo(List(BusUpdate(bus, 0x5L, 0L)))
        thirdClosable.close()
      } finally sim.stop()
    }

    "report a join queued mid-quantum in simulation order, and nothing to a watcher closed before its join" in {
      val bus = busOf(4)
      // A controllable clock at 1 ns of simulated time per fake millisecond, so the queued drives land at known instants.
      val fakeNanos = new AtomicLong(0L)
      val sim =
        new LiveSim(
          () => new GateEngine(emptyProcessor()),
          pacing = Pacing(1.us, per = 1.second),
          nanoTime = () => fakeNanos.get()
        )
      val entered = new CountDownLatch(1)
      val release = new CountDownLatch(1)
      sim.start()
      try {
        val (first, firstClosable) = watchNew(sim, bus)
        waitFor(first, 1) must beEqualTo(List(BusUpdate(bus, 0L, 0xfL)))
        // Block the simulation thread in onAttach, then queue drives of 1, 2 and 3 at increasing offer times, a
        // second watch, a third watch closed at once, and a drive of 4. The second watcher's join is queued after
        // the drive of 3 is scheduled but before it lands, so it joins at 2 and then sees 3 and 4 — never 1, and
        // never a value older than its initial report.
        sim.attach(device { _ =>
          entered.countDown()
          release.await()
        })
        entered.await(5, java.util.concurrent.TimeUnit.SECONDS) must beTrue
        fakeNanos.set(10000000L)
        sim.setBits(bus, 1L)
        fakeNanos.set(20000000L)
        sim.setBits(bus, 2L)
        fakeNanos.set(30000000L)
        sim.setBits(bus, 3L)
        val (second, secondClosable) = watchNew(sim, bus)
        val (third, thirdClosable) = watchNew(sim, bus)
        thirdClosable.close()
        fakeNanos.set(40000000L)
        sim.setBits(bus, 4L)
        fakeNanos.set(50000000L)
        release.countDown()
        waitFor(second, 3) must beEqualTo(List(2L, 3L, 4L).map(BusUpdate(bus, _, 0L)))
        waitFor(first, 5) must beEqualTo(BusUpdate(bus, 0L, 0xfL) :: List(1L, 2L, 3L, 4L).map(BusUpdate(bus, _, 0L)))
        // The closed watcher was never subscribed, so a later change does not reach it either.
        fakeNanos.set(60000000L)
        sim.setBits(bus, 5L)
        waitFor(second, 4).last must beEqualTo(BusUpdate(bus, 5L, 0L))
        third.isEmpty must beTrue
        firstClosable.close()
        secondClosable.close()
      } finally {
        release.countDown()
        sim.stop()
      }
    }
  }

  "Packed device access" should {

    "allocate nothing per readBits/undefinedMask call in device code" in {
      val bean = ManagementFactory.getThreadMXBean.asInstanceOf[ThreadMXBean]
      bean.isThreadAllocatedMemorySupported must beTrue
      bean.setThreadAllocatedMemoryEnabled(true)
      val bus = busOf(32)
      val in = new Port
      var allocated = -1L
      var checksum = 0L
      val dev = device(ctx => {
        // Low half driven by the device itself, high half floating: both read paths stay allocation-free.
        ctx.driveBits(bus, 0xbeefL, 0xffffL, SimDuration.Tick)
        ctx.onRise(in) {
          var i = 0
          while (i < 100000) { checksum += ctx.readBits(bus) + ctx.undefinedMask(bus); i += 1 }
          // Best of three measured rounds: a one-off JIT compilation allocation must not count as per-call allocation.
          allocated = Long.MaxValue
          var round = 0
          while (round < 3) {
            val before = bean.getThreadAllocatedBytes(Thread.currentThread().getId)
            i = 0
            while (i < 100000) { checksum += ctx.readBits(bus) + ctx.undefinedMask(bus); i += 1 }
            allocated = math.min(allocated, bean.getThreadAllocatedBytes(Thread.currentThread().getId) - before)
            round += 1
          }
        }
      })
      emptyProcessor((bus :+ in)*).attach(dev).runTo(SimTime.Zero + 1.ns).set(in, true).runTo(SimTime.Zero + 1.ns)
      checksum must not(beEqualTo(0L))
      allocated must beEqualTo(0L)
    }
  }
}
