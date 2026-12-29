package simulator

import java.util.concurrent.atomic.AtomicLong

import scala.concurrent.duration.*

import core.*
import testkit.*

class LiveSimSpec extends BaseSpec {

  /** A minimal Engine whose `runTo` can be made to sleep, to simulate stalls and slow engines. */
  private class StubEngine extends Engine {
    @volatile private var _now: SimTime = SimTime.Zero

    /** Wall-clock ms of work per simulated nanosecond advanced in `runTo` (simulates an engine slower than its pacing).
      */
    @volatile var msPerSimNano: Double = 0.0

    /** One-off stall (ms) applied at the start of the next `runTo` call. */
    @volatile var stallOnceMs: Long = 0L

    def now: SimTime = _now

    def pins: Vector[Pin] = Vector.empty
    def checkObservable(port: Port): Unit = ()

    def runTo(deadline: SimTime): Unit = {
      val stall = stallOnceMs
      if (stall > 0) { stallOnceMs = 0; Thread.sleep(stall) }
      val advance = deadline - _now
      if (advance > SimDuration.Zero && msPerSimNano > 0) Thread.sleep((advance.toNanos * msPerSimNano).toLong)
      if (deadline > _now) _now = deadline
    }

    def step(): Unit = ()
    def set(port: Port, value: Option[Boolean]): Unit = ()
    def set(bus: Ports, values: Seq[Boolean]): Unit = ()
    def get(port: Port): Option[Boolean] = None
    def get(bus: Ports): Vector[Option[Boolean]] = bus.map(get).toVector
    def faults: Seq[Fault] = Seq.empty
    def snapshot: EngineState = new EngineState {
      def get(port: Port): Option[Boolean] = None
      def get(bus: Ports): Vector[Option[Boolean]] = bus.map(get).toVector
    }
    def watch(port: Port)(callback: Option[Boolean] => Unit): Unit = ()
    def releaseBits(bus: Ports): Unit = ()
    def watch(bus: Ports)(callback: BusUpdate => Unit): Unit = ()
    def attach(device: Device): DeviceHandle = throw new UnsupportedOperationException("StubEngine attaches no devices")
  }

  /** Evaluate `f` until it returns a defined value, or fail after `timeoutMs`. */
  private def waitFor[T](timeoutMs: Long = 5000)(f: => Option[T]): T = {
    val deadline = System.currentTimeMillis() + timeoutMs
    var result: Option[T] = f
    while (result.isEmpty && System.currentTimeMillis() < deadline) {
      Thread.sleep(10)
      result = f
    }
    result.getOrElse(throw new AssertionError("timed out waiting for condition"))
  }

  "LiveSim pacing" should {

    "rebase exactly once after a single stall, then pace at the configured rate" in {
      // A controllable clock: the loop still iterates in real time (~5 ms quanta), but all pacing decisions read this
      // clock, so the stall — and the absence of any other stall — is deterministic even on a heavily loaded machine.
      val fakeNanos = new AtomicLong(0L)
      val engine = new StubEngine
      val sim = new LiveSim(() => engine, pacing = Pacing(1.us, per = 1.second), nanoTime = () => fakeNanos.get())
      sim.start()
      try {
        Thread.sleep(200) // let the loop spin up; the frozen clock means no rebase is possible
        sim.rebaseCount must beEqualTo(0)

        // a 500 ms stall: the engine sleeps in runTo while 500 ms of (fake) wall time passes
        engine.stallOnceMs = 500
        fakeNanos.addAndGet(500000000L)
        waitFor()(if (sim.rebaseCount == 1) Some(()) else None)

        // subsequent pacing follows the wall clock at the configured pace — the dropped 500 ms is not fast-forwarded
        for (_ <- 1 to 6) {
          val target = engine.now + 50.ns
          fakeNanos.addAndGet(50000000L)
          waitFor()(if (engine.now >= target) Some(()) else None)
        }
        engine.now must beEqualTo(SimTime.Zero + 300.ns)
        sim.rebaseCount must beEqualTo(1)
      } finally sim.stop()
    }

    "pace with maxCatchUp below the poll quantum" in {
      val fakeNanos = new AtomicLong(0L)
      val engine = new StubEngine
      // 1 ms of tolerated debt, below the 5 ms poll quantum: the quantum the pacing itself creates must not count
      // against the bound, or every iteration would rebase and the simulation would never advance.
      val sim =
        new LiveSim(
          () => engine,
          pacing = Pacing(1.us, per = 1.second),
          maxCatchUp = 1.millis,
          nanoTime = () => fakeNanos.get()
        )
      sim.start()
      try {
        Thread.sleep(200) // let the loop spin up; the frozen clock means no rebase is possible
        // pace 200 ms of fake wall time in quantum-sized steps
        for (_ <- 1 to 40) {
          val target = engine.now + 5.ns
          fakeNanos.addAndGet(5000000L)
          waitFor()(if (engine.now >= target) Some(()) else None)
        }
        engine.now must beEqualTo(SimTime.Zero + 200.ns)
        sim.rebaseCount must beEqualTo(0)
        sim.lag must be_<(1.millis)
      } finally sim.stop()
    }

    "never rebase with an unbounded maxCatchUp" in {
      val fakeNanos = new AtomicLong(0L)
      val engine = new StubEngine
      val sim = new LiveSim(
        () => engine,
        pacing = Pacing(1.us, per = 1.second),
        maxCatchUp = FiniteDuration(Long.MaxValue, NANOSECONDS),
        nanoTime = () => fakeNanos.get()
      )
      sim.start()
      try {
        Thread.sleep(200) // let the loop iterate: comparing against the bound must not overflow
        fakeNanos.addAndGet(500000000L)
        waitFor()(if (engine.now >= SimTime.Zero + 500.ns) Some(()) else None)
        sim.isRunning must beTrue
        sim.rebaseCount must beEqualTo(0)
      } finally sim.stop()
    }

    "report the achieved speed" in {
      val fakeNanos = new AtomicLong(0L)
      val engine = new StubEngine
      val sim = new LiveSim(() => engine, pacing = Pacing(1.us, per = 1.second), nanoTime = () => fakeNanos.get())
      sim.start()
      try {
        Thread.sleep(200) // let the loop spin up before the clock starts moving
        // pace 2 fake seconds in 50 ms steps; the EWMA converges to the configured rate
        for (_ <- 1 to 40) {
          val target = engine.now + 50.ns
          fakeNanos.addAndGet(50000000L)
          waitFor()(if (engine.now >= target) Some(()) else None)
        }
        // 1 us of simulated time per wall second is a speed of 1e-6 relative to real time
        sim.achievedSpeed must beBetween(0.9e-6, 1.1e-6)

        // Step change: a 500 ms stall rebases, so that sample's instant rate is 0. The ~1 s EWMA window must smooth
        // it — the reported rate drops partway (alpha = 0.5 for a 500 ms sample), neither collapsing to the instant
        // rate nor ignoring the sample.
        fakeNanos.addAndGet(500000000L)
        waitFor()(if (sim.rebaseCount == 1) Some(()) else None)
        waitFor()(if (sim.achievedSpeed < 0.7e-6) Some(()) else None)
        sim.achievedSpeed must beBetween(0.3e-6, 0.7e-6)
      } finally sim.stop()
    }

    "report a bounded lag with repeated rebases when the engine is slower than its pacing" in {
      val engine = new StubEngine
      // 2 ms of work per simulated nanosecond at 1 us per wall second: the engine cannot keep up with its pacing.
      engine.msPerSimNano = 2.0
      val sim = new LiveSim(() => engine, pacing = Pacing(1.us, per = 1.second))
      sim.start()
      try {
        val deadline = System.currentTimeMillis() + 1500
        var maxLag = Duration.Zero
        while (System.currentTimeMillis() < deadline) {
          if (sim.lag > maxLag) maxLag = sim.lag
          Thread.sleep(10)
        }

        // repeated rebases: the debt is dropped again and again
        sim.rebaseCount must be_>=(3L)
        // the lag is reported ...
        maxLag must be_>(20.millis)
        // ... and bounded by maxCatchUp (100 ms) plus quantum slop, never growing
        maxLag must be_<(250.millis)
        engine.now must be_>(SimTime.Zero + 100.ns)
      } finally sim.stop()
    }

    "stamp packed drives with the injected clock" in {
      val fakeNanos = new AtomicLong(0L)
      val engine = new StubEngine
      val sim = new LiveSim(() => engine, pacing = Pacing(1.us, per = 1.second), nanoTime = () => fakeNanos.get())
      val bus = Vector(new Port)
      sim.start()
      try {
        Thread.sleep(200) // let the loop spin up; the frozen clock means the engine stays at the zero instant
        sim.setBits(bus, 1L)
        sim.releaseBits(bus)
        Thread.sleep(200) // let the inbox drain
        engine.now must beEqualTo(SimTime.Zero)
      } finally sim.stop()
    }
  }
}
