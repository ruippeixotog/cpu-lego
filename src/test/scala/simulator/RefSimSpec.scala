package simulator

import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger}
import java.util.concurrent.{ConcurrentLinkedQueue, LinkedBlockingQueue}

import scala.collection.concurrent.TrieMap
import scala.collection.mutable.ListBuffer
import scala.concurrent.Await
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

import component.*
import component.BuilderAPI.*
import core.*
import testkit.*

class RefSimSpec extends BaseSpec {

  /** A minimal hand-written Sim, proving peripheral code only depends on the Sim interface and not on RefSim.
    */
  private class StubSim extends Sim {
    private val values = TrieMap.empty[Port, Option[Boolean]]
    private val callbacks = TrieMap.empty[Port, List[PortUpdate => Unit]]
    @volatile private var running = false

    def start(): Unit = running = true
    def stop(): Unit = running = false
    def isRunning: Boolean = running

    def set(port: Port, value: Option[Boolean]): Unit = {
      values.put(port, value)
      val u = PortUpdate(port, value)
      callbacks.getOrElse(port, Nil).foreach(_(u))
    }

    def set(bus: Ports, values: Seq[Boolean]): Unit =
      bus.zip(values).foreach { case (p, v) => set(p, Some(v)) }

    def get(port: Port): Option[Boolean] = values.getOrElse(port, None)
    def get(bus: Ports): Vector[Option[Boolean]] = bus.map(get).toVector

    def watch(port: Port)(callback: PortUpdate => Unit): AutoCloseable = {
      callbacks.update(port, callback :: callbacks.getOrElse(port, Nil))
      () => callbacks.update(port, callbacks.getOrElse(port, Nil).filterNot(_ == callback))
    }

    def subscribe(port: Port): PollSubscription = {
      val queue = new LinkedBlockingQueue[PortUpdate]()
      val closable = watch(port) { u =>
        queue.offer(u); ()
      }
      new PollSubscription(port, queue, () => closable.close())
    }

    def attach(device: Device): DeviceHandle = {
      val closables = ListBuffer.empty[AutoCloseable]
      var detached = false

      def onEdge(port: Port, level: Boolean)(f: => Unit): Unit = {
        var prev = get(port)
        closables += watch(port) { u =>
          val was = prev
          prev = u.value
          if (was != Some(level) && u.value == Some(level)) f
        }
      }

      val ctx = new DeviceContext {
        def onRise(port: Port)(f: => Unit): Unit = onEdge(port, true)(f)
        def onFall(port: Port)(f: => Unit): Unit = onEdge(port, false)(f)
        def onChange(ports: Port*)(f: => Unit): Unit =
          ports.foreach(p => closables += watch(p)(_ => f))
        def read(port: Port): Option[Boolean] = get(port)
        def drive(port: Port, value: Option[Boolean], delay: Int = 1): Unit = {
          require(delay >= 1, "delay must be >= 1")
          set(port, value)
        }
        def release(port: Port, delay: Int = 1): Unit = drive(port, None, delay)
      }
      device.onAttach(ctx)
      new DeviceHandle {
        def detach(): Unit =
          if (!detached) {
            detached = true
            closables.foreach(_.close())
            device.onDetach()
          }
      }
    }
  }

  private def nandCircuit(): (Port, Port, Port, Circuit) = {
    val in1, in2, out = newPort()
    (in1, in2, out, Circuit(List(NAND(in1, in2, out)), Nil))
  }

  private def clockCircuit(halfPeriod: Int): (Port, Circuit) = {
    val clk = newPort()
    (clk, Circuit(List(Clock(halfPeriod, clk)), Nil))
  }

  /** Evaluate `f` until it returns a defined value, or fail after `timeoutMs`.
    */
  private def waitFor[T](timeoutMs: Long = 5000)(f: => Option[T]): T = {
    val deadline = System.currentTimeMillis() + timeoutMs
    var result: Option[T] = f
    while (result.isEmpty && System.currentTimeMillis() < deadline) {
      Thread.sleep(10)
      result = f
    }
    result.getOrElse(throw new AssertionError("timed out waiting for condition"))
  }

  /** Wait until the subscription has delivered at least one update, and return everything delivered so far.
    */
  private def awaitUpdates(sub: PollSubscription): List[PortUpdate] =
    waitFor() {
      val u = sub.poll()
      if (u.nonEmpty) Some(u) else None
    }

  "RefSim" should {

    "start and stop" in {
      val (_, circuit) = clockCircuit(10)
      val sim = RefSim(circuit)

      sim.isRunning must beFalse
      sim.start()
      sim.isRunning must beTrue
      sim.stop()
      sim.isRunning must beFalse
      // stopping an idle sim is safe, and it can be restarted
      sim.stop()
      sim.start()
      sim.isRunning must beTrue
      sim.stop()
      sim.isRunning must beFalse
    }

    "reject a second start while running" in {
      val (_, circuit) = clockCircuit(10)
      val sim = RefSim(circuit)

      sim.start()
      try sim.start() must throwA[IllegalStateException]
      finally sim.stop()
    }

    "drive inputs and observe outputs while running" in {
      val (in1, in2, out, circuit) = nandCircuit()
      val sim = RefSim(circuit)
      val sub = sim.subscribe(out)

      sim.get(out) must beNone
      sim.start()
      try {
        sim.set(in1, true)
        sim.set(in2, true)

        awaitUpdates(sub) must beEqualTo(List(PortUpdate(out, Some(false))))
        sim.get(out) must beSome(false)
      } finally {
        sim.stop()
        sub.close()
      }
    }

    "deliver the current value to a watcher installed after the change" in {
      val (in1, in2, out, circuit) = nandCircuit()
      val sim = RefSim(circuit)

      sim.start()
      try {
        // Drive the change and wait until it is published, so the transition is
        // fully processed before any watcher exists. Without the install-time
        // catch-up, a watcher installed now would never be notified.
        sim.set(in1, true)
        sim.set(in2, true)
        waitFor() {
          sim.get(out).filter(_ == false)
        }

        val sub = sim.subscribe(out)
        try {
          awaitUpdates(sub) must beEqualTo(List(PortUpdate(out, Some(false))))
        } finally sub.close()
      } finally sim.stop()
    }

    "drive a whole bus at once" in {
      val (in1, in2, out, circuit) = nandCircuit()
      val sim = RefSim(circuit)
      val sub = sim.subscribe(out)

      sim.start()
      try {
        sim.set(Vector(in1, in2), Seq(true, true))

        awaitUpdates(sub) must beEqualTo(List(PortUpdate(out, Some(false))))
      } finally {
        sim.stop()
        sub.close()
      }
    }

    "never publish a half-advanced state to concurrent readers" in {
      // 8 input ports feeding 4 NANDs. Every bus drive sets all 8 ports together, so a consistent read never mixes
      // true and false — even while the simulation thread is applying the drive mid-quantum.
      val ins = Vector.fill(8)(newPort())
      val gates = (0 until 4).map { i => NAND(ins(2 * i), ins(2 * i + 1), newPort()) }.toList
      val sim = RefSim(Circuit(gates, Nil))
      val subs = ins.map(sim.subscribe)

      sim.start()
      try {
        val mixed = new AtomicInteger(0)
        val stop = new AtomicBoolean(false)
        val reader = new Thread(() => {
          while (!stop.get()) {
            val values = sim.get(ins).flatten
            if (values.contains(true) && values.contains(false)) mixed.incrementAndGet()
          }
        })
        reader.setDaemon(true)
        reader.start()
        try {
          var i = 0
          val deadline = System.currentTimeMillis() + 5000
          while (i < 2000 && System.currentTimeMillis() < deadline) {
            sim.set(ins, Seq.fill(8)(i % 2 == 0))
            Thread.sleep(1)
            i += 1
          }
        } finally {
          stop.set(true)
          reader.join(5000)
        }
        // every published snapshot applies a whole bus drive at once
        mixed.get() must beEqualTo(0)
      } finally {
        subs.foreach(_.close())
        sim.stop()
      }
    }

    "deliver every change once, in simulation order" in {
      val (in1, in2, out, circuit) = nandCircuit()
      val sim = RefSim(circuit)
      val sub = sim.subscribe(out)

      sim.start()
      try {
        sim.set(in1, true)
        sim.set(in2, true)
        awaitUpdates(sub) must beEqualTo(List(PortUpdate(out, Some(false))))

        sim.set(in2, false)
        awaitUpdates(sub) must beEqualTo(List(PortUpdate(out, Some(true))))
      } finally {
        sim.stop()
        sub.close()
      }
    }

    "invoke watch callbacks off the simulation thread" in {
      val (in1, in2, out, circuit) = nandCircuit()
      val sim = RefSim(circuit)
      val received = new ConcurrentLinkedQueue[(String, PortUpdate)]()
      val closable = sim.watch(out) { u =>
        received.add((Thread.currentThread().getName, u)); ()
      }

      sim.start()
      try {
        sim.set(in1, true)
        sim.set(in2, true)

        val updates = waitFor() {
          val u = received.asScala.toList
          if (u.nonEmpty) Some(u) else None
        }
        updates.map(_._2) must beEqualTo(List(PortUpdate(out, Some(false))))
        updates.map(_._1).distinct must beEqualTo(List("refsim-notifier"))
      } finally {
        sim.stop()
        closable.close()
      }
    }

    "isolate throwing watch callbacks" in {
      val (in1, in2, out, circuit) = nandCircuit()
      val sim = RefSim(circuit)
      val received = new ConcurrentLinkedQueue[PortUpdate]()
      sim.watch(out)(_ => throw new RuntimeException("boom"))
      sim.watch(out) { u =>
        received.add(u); ()
      }

      sim.start()
      try {
        sim.set(in1, true)
        sim.set(in2, true)

        val updates = waitFor() {
          val u = received.asScala.toList
          if (u.nonEmpty) Some(u) else None
        }
        updates must beEqualTo(List(PortUpdate(out, Some(false))))
        // the loop survived the throwing callback
        sim.isRunning must beTrue
      } finally sim.stop()
    }

    "drive inputs from watch callbacks" in {
      val (in1, in2, out, circuit) = nandCircuit()
      val sim = RefSim(circuit)
      val sub = sim.subscribe(out)
      // when in1 goes high, drive in2 high as well
      sim.watch(in1) { u => if (u.value.contains(true)) sim.set(in2, true) }

      sim.start()
      try {
        sim.set(in1, true)

        awaitUpdates(sub) must beEqualTo(List(PortUpdate(out, Some(false))))
      } finally {
        sim.stop()
        sub.close()
      }
    }

    "stop delivering after unsubscribe" in {
      val (in1, in2, out, circuit) = nandCircuit()
      val sim = RefSim(circuit)
      val sub = sim.subscribe(out)

      sim.start()
      try {
        sim.set(in1, true)
        sim.set(in2, true)
        awaitUpdates(sub)
        sub.close()

        sim.set(in2, false) // would flip the output
        Thread.sleep(200)
        sub.poll() must beEmpty
      } finally sim.stop()
    }

    "pace the simulation against the wall clock" in {
      val (clk, circuit) = clockCircuit(10) // toggles every 10 ticks
      val sim = RefSim(circuit, ticksPerSecond = 1000)
      val sub = sim.subscribe(clk)

      sim.start()
      Thread.sleep(200) // ~200 ticks -> ~20 toggles
      sim.stop()
      Thread.sleep(100) // let the notifier drain

      val toggles = sub.poll()
      // generous bounds for slow or bursty scheduling
      toggles.size must beBetween(5, 60)
      // values strictly alternate, starting high
      toggles.map(_.value) must beEqualTo(
        toggles.indices.map(i => Some(i % 2 == 0)).toList
      )
      sub.close()
    }

    "attach a device before start, seeing power-on levels" in {
      val in, out = newPort()
      val sim = RefSim(Circuit(Nil, Nil))
      val seen = new ConcurrentLinkedQueue[String]()
      val dev = new Device {
        def onAttach(ctx: DeviceContext): Unit = {
          seen.add(s"attach:${ctx.read(in)}")
          ctx.onChange(in)(seen.add(s"change:${ctx.read(in)}"))
          ctx.drive(out, Some(true))
        }
      }

      sim.set(in, true)
      sim.attach(dev)
      sim.start()
      try {
        waitFor() { if (sim.get(out).contains(true)) Some(()) else None }
        // onAttach saw the level driven before start, with no synthetic change for it
        seen.asScala.toList must beEqualTo(List("attach:Some(true)"))

        sim.set(in, false)
        waitFor() { if (seen.size() == 2) Some(()) else None }
        seen.asScala.toList must beEqualTo(List("attach:Some(true)", "change:Some(false)"))
      } finally sim.stop()
    }

    "attach a device while running, reacting only afterwards" in {
      val in, out = newPort()
      val sim = RefSim(Circuit(Nil, Nil))
      val seen = new ConcurrentLinkedQueue[String]()
      val dev = new Device {
        def onAttach(ctx: DeviceContext): Unit = {
          seen.add(s"attach:${ctx.read(in)}")
          ctx.onRise(in) {
            seen.add("rise")
            ctx.drive(out, Some(true))
          }
        }
      }

      sim.start()
      try {
        sim.set(in, true)
        waitFor() { if (sim.get(in).contains(true)) Some(()) else None }

        sim.attach(dev)
        waitFor() { if (seen.size() == 1) Some(()) else None }
        // the already-high pin produced no synthetic rise
        seen.asScala.toList must beEqualTo(List("attach:Some(true)"))
        sim.get(out) must beNone

        sim.set(in, false)
        waitFor() { if (sim.get(in).contains(false)) Some(()) else None }
        sim.set(in, true)
        waitFor() { if (sim.get(out).contains(true)) Some(()) else None }
        seen.asScala.toList must beEqualTo(List("attach:Some(true)", "rise"))
      } finally sim.stop()
    }

    "detach a device while running, releasing its driven bus" in {
      val bus = newPort()
      val sim = RefSim(Circuit(Nil, Nil))
      val detached = new AtomicInteger(0)
      val dev = new Device {
        def onAttach(ctx: DeviceContext): Unit = ctx.drive(bus, Some(true))
        override def onDetach(): Unit = detached.incrementAndGet()
      }

      sim.start()
      try {
        val handle = sim.attach(dev)
        waitFor() { if (sim.get(bus).contains(true)) Some(()) else None }

        handle.detach()
        waitFor() { if (sim.get(bus).isEmpty) Some(()) else None }
        detached.get() must beEqualTo(1)

        // detach is idempotent
        handle.detach()
        Thread.sleep(200)
        detached.get() must beEqualTo(1)
        sim.get(bus) must beNone
      } finally sim.stop()
    }

    "re-attach the same device instance after detach" in {
      val out = newPort()
      val sim = RefSim(Circuit(Nil, Nil))
      val attached = new AtomicInteger(0)
      val detached = new AtomicInteger(0)
      val dev = new Device {
        def onAttach(ctx: DeviceContext): Unit = {
          attached.incrementAndGet()
          ctx.drive(out, Some(true))
        }
        override def onDetach(): Unit = detached.incrementAndGet()
      }

      sim.start()
      try {
        val first = sim.attach(dev)
        waitFor() { if (sim.get(out).contains(true)) Some(()) else None }
        first.detach()
        waitFor() { if (sim.get(out).isEmpty) Some(()) else None }

        val second = sim.attach(dev)
        waitFor() { if (sim.get(out).contains(true)) Some(()) else None }
        attached.get() must beEqualTo(2)

        // the stale first handle cannot detach the re-attachment
        first.detach()
        Thread.sleep(200)
        sim.get(out) must beSome(true)
        detached.get() must beEqualTo(1)

        second.detach()
        waitFor() { if (sim.get(out).isEmpty) Some(()) else None }
        detached.get() must beEqualTo(2)
      } finally sim.stop()
    }

    "not mint detach authority when attaching an already-attached device" in {
      val out = newPort()
      val sim = RefSim(Circuit(Nil, Nil))
      val attached = new AtomicInteger(0)
      val detached = new AtomicInteger(0)
      val dev = new Device {
        def onAttach(ctx: DeviceContext): Unit = {
          attached.incrementAndGet()
          ctx.drive(out, Some(true))
        }
        override def onDetach(): Unit = detached.incrementAndGet()
      }

      sim.start()
      try {
        val first = sim.attach(dev)
        waitFor() { if (sim.get(out).contains(true)) Some(()) else None }

        // attaching again is a no-op: no second onAttach, and its handle detaches nothing
        val second = sim.attach(dev)
        Thread.sleep(200)
        attached.get() must beEqualTo(1)
        second.detach()
        Thread.sleep(200)
        sim.get(out) must beSome(true)
        detached.get() must beEqualTo(0)

        first.detach()
        waitFor() { if (sim.get(out).isEmpty) Some(()) else None }
        detached.get() must beEqualTo(1)

        // neither stale handle can detach a later re-attachment
        val third = sim.attach(dev)
        waitFor() { if (sim.get(out).contains(true)) Some(()) else None }
        attached.get() must beEqualTo(2)
        first.detach()
        second.detach()
        Thread.sleep(200)
        sim.get(out) must beSome(true)
        detached.get() must beEqualTo(1)

        third.detach()
        waitFor() { if (sim.get(out).isEmpty) Some(()) else None }
        detached.get() must beEqualTo(2)
      } finally sim.stop()
    }

    "detach a device after stop" in {
      val out = newPort()
      val sim = RefSim(Circuit(Nil, Nil))
      val detached = new AtomicInteger(0)
      val dev = new Device {
        def onAttach(ctx: DeviceContext): Unit = ctx.drive(out, Some(true))
        override def onDetach(): Unit = detached.incrementAndGet()
      }

      val handle = sim.attach(dev)
      sim.start()
      try {
        waitFor() { if (sim.get(out).contains(true)) Some(()) else None }
      } finally sim.stop()

      handle.detach()
      handle.detach()

      sim.start()
      try {
        waitFor() { if (sim.get(out).isEmpty) Some(()) else None }
        detached.get() must beEqualTo(1)
      } finally sim.stop()
    }

    "report a throwing device callback as a fault and keep the device attached" in {
      val in, out = newPort()
      val sim = RefSim(Circuit(Nil, Nil), onFault = FaultPolicy.Continue)
      val received = new ConcurrentLinkedQueue[Fault]()
      val closable = sim.faults { f =>
        received.add(f); ()
      }
      val calls = new AtomicInteger(0)
      val dev = new Device {
        def onAttach(ctx: DeviceContext): Unit =
          ctx.onRise(in) {
            if (calls.incrementAndGet() == 1) throw new RuntimeException("boom")
            ctx.drive(out, Some(true))
          }
      }

      sim.attach(dev)
      sim.start()
      try {
        sim.set(in, true)
        val fault = waitFor() { Option(received.poll()) }
        fault must beAnInstanceOf[Fault.DeviceFailure]
        fault.asInstanceOf[Fault.DeviceFailure].throwable.getMessage must beEqualTo("boom")
        sim.isRunning must beTrue

        // the device stayed attached: the next rise runs its callback again
        sim.set(in, false)
        waitFor() { if (sim.get(in).contains(false)) Some(()) else None }
        sim.set(in, true)
        waitFor() { if (sim.get(out).contains(true)) Some(()) else None }
      } finally {
        sim.stop()
        closable.close()
      }
    }

    "reject stop from a device callback" in {
      val in = newPort()
      val sim = RefSim(Circuit(Nil, Nil), onFault = FaultPolicy.Continue)
      val received = new ConcurrentLinkedQueue[Fault]()
      val closable = sim.faults { f =>
        received.add(f); ()
      }
      val dev = new Device {
        def onAttach(ctx: DeviceContext): Unit = ctx.onRise(in)(sim.stop())
      }

      sim.attach(dev)
      sim.start()
      try {
        sim.set(in, true)
        val fault = waitFor() { Option(received.poll()) }
        fault must beAnInstanceOf[Fault.DeviceFailure]
        fault.asInstanceOf[Fault.DeviceFailure].throwable must beAnInstanceOf[IllegalStateException]
        sim.isRunning must beTrue
      } finally {
        sim.stop()
        closable.close()
      }
    }

    "attach devices through any Sim implementation, not just RefSim" in {
      val in, out = newPort()
      val sim: Sim = new StubSim
      val dev = new Device {
        def onAttach(ctx: DeviceContext): Unit =
          ctx.onRise(in)(ctx.drive(out, Some(true)))
      }

      val handle = sim.attach(dev)
      sim.set(in, true)
      sim.get(out) must beSome(true)

      handle.detach()
      sim.set(out, false)
      sim.set(in, false)
      sim.set(in, true)
      sim.get(out) must beSome(false)
    }

    "work with any Sim implementation, not just RefSim" in {
      val in, out = newPort()
      val sim: Sim = new StubSim

      // a tiny peripheral — an inverter written only against the Sim trait
      sim.watch(in) { u => sim.set(out, u.value.map(!_)) }

      sim.isRunning must beFalse
      sim.start()
      sim.isRunning must beTrue

      sim.set(in, true)
      sim.get(out) must beSome(false)
      sim.set(in, false)
      sim.get(out) must beSome(true)

      sim.stop()
      sim.isRunning must beFalse
    }

    /** Two switches driving one net with opposite values: with the default Halt policy the sim reports a Contention
      * fault with readable hierarchical names, stops, and completes `failure` with it.
      */
    "halt on bus contention and complete failure with the Contention fault" in {
      val in1, in2, bus = newPort()
      val (_, comp) = buildComponent {
        switch(in1, High) ~> bus
        switch(in2, High) ~> bus
        summon[BuilderEnv].register("bus", bus)
      }
      val portNames = Index(comp).ports.map { case (name, port) => port -> name }.toMap
      val sim = RefSim(Circuit(comp), portNames = portNames)

      val received = new ConcurrentLinkedQueue[Fault]()
      val closable = sim.faults { f =>
        received.add(f); ()
      }

      sim.start()
      try {
        sim.set(in1, true)
        Thread.sleep(100) // let the first drive settle: a single driver is no fault
        sim.set(in2, false)

        // the loop halts on the first fault
        waitFor() { if (!sim.isRunning) Some(()) else None }

        val fault = waitFor() { Option(received.poll()) }
        fault must beAnInstanceOf[Fault.Contention]
        val contention = fault.asInstanceOf[Fault.Contention]
        contention.nets must contain("bus")
        contention.values.toSet must beEqualTo(Set(true, false))

        Await.result(sim.failure, 5.seconds) must beEqualTo(fault)
      } finally {
        sim.stop()
        closable.close()
      }
    }

    /** With Continue the sim keeps running through the contention and faults are delivered via the subscription. */
    "keep running on bus contention with Continue, delivering faults to subscribers" in {
      val in1, in2, bus = newPort()
      val (_, comp) = buildComponent {
        switch(in1, High) ~> bus
        switch(in2, High) ~> bus
      }
      val sim = RefSim(Circuit(comp), onFault = FaultPolicy.Continue)

      val received = new ConcurrentLinkedQueue[Fault]()
      val closable = sim.faults { f =>
        received.add(f); ()
      }

      sim.start()
      try {
        sim.set(in1, true)
        Thread.sleep(100) // let the first drive settle: a single driver is no fault
        sim.set(in2, false)

        val fault = waitFor() { Option(received.poll()) }
        fault must beAnInstanceOf[Fault.Contention]

        // the sim keeps running despite the fault
        Thread.sleep(200)
        sim.isRunning must beTrue
      } finally {
        sim.stop()
        closable.close()
      }
    }
  }
}
