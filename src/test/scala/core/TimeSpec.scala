package core

import scala.compiletime.testing.typeChecks
import scala.concurrent.duration.*

import testkit.*

class TimeSpec extends BaseSpec {

  "SimDuration" should {

    "be built from units and literals" in {
      490.ns must beEqualTo(SimDuration.nanos(490))
      4.us must beEqualTo(4000.ns)
      1.ms must beEqualTo(1000.us)
      2L.ms must beEqualTo(2000.us)
      SimDuration.Zero must beEqualTo(0.ns)
      SimDuration.Tick must be_>(SimDuration.Zero)
      SimDuration.Tick must be_<=(1.ns)
    }

    "add, subtract, scale and order" in {
      2.us + 500.ns must beEqualTo(2500.ns)
      2.us - 500.ns must beEqualTo(1500.ns)
      490.ns * 2 must beEqualTo(980.ns)
      490.ns must be_<(1.us)
      1.us must be_>(490.ns)
      1.us must be_>=(1000.ns)
      List(1.us, 490.ns, SimDuration.Zero).sorted must beEqualTo(List(SimDuration.Zero, 490.ns, 1.us))
    }

    "report and show in units" in {
      490.ns.toNanos must beEqualTo(490.0)
      1.us.toNanos must beEqualTo(1000.0)
      490.ns.show must beEqualTo("490 ns")
      4.us.show must beEqualTo("4 us")
      2.ms.show must beEqualTo("2 ms")
      SimDuration.Zero.show must beEqualTo("0 ns")
    }

    "fail loudly on overflow" in {
      SimDuration.fromTicks(Long.MaxValue) + SimDuration.Tick must throwA[ArithmeticException]
      SimDuration.fromTicks(Long.MinValue) - SimDuration.Tick must throwA[ArithmeticException]
      1.us * Long.MaxValue must throwA[ArithmeticException]
      SimDuration.micros(Long.MaxValue) must throwA[ArithmeticException]
    }
  }

  "SimTime" should {

    "follow instant and duration arithmetic" in {
      SimTime.Zero + 490.ns - SimTime.Zero must beEqualTo(490.ns)
      (SimTime.Zero + 1.us) - 490.ns must beEqualTo(SimTime.Zero + 510.ns)
      SimTime.Zero must be_<(SimTime.Zero + SimDuration.Tick)
      List(SimTime.Zero + 1.us, SimTime.Zero).sorted must beEqualTo(List(SimTime.Zero, SimTime.Zero + 1.us))
    }

    "fail loudly on overflow" in {
      SimTime.fromTicks(Long.MaxValue) + SimDuration.Tick must throwA[ArithmeticException]
      SimTime.fromTicks(Long.MinValue) - SimDuration.Tick must throwA[ArithmeticException]
    }
  }

  "SimFrequency" should {

    "derive half-periods, rounded to the nearest tick" in {
      1.0205.MHz.halfPeriod must beEqualTo(490.ns)
      1.MHz.halfPeriod must beEqualTo(500.ns)
      1.MHz.period must beEqualTo(1.us)
      500.kHz.halfPeriod must beEqualTo(1.us)
      1.Hz.period must beEqualTo(1000.ms)
      // 14.31818 MHz has a 69.84 ns period, so the half-period rounds to 34.9 ns at a finer base, 35 ns at 1 ns
      14.31818.MHz.halfPeriod must beBetween(34.ns, 35.ns)
      1.0205.MHz.inHz must beEqualTo(1.0205e6)
    }

    "clamp the half-period to at least one tick near the ceiling" in {
      SimFrequency.hz(1e12).halfPeriod must beEqualTo(SimDuration.Tick)
    }

    "reject a non-positive frequency" in {
      SimFrequency.hz(0) must throwA[IllegalArgumentException]
      SimFrequency.hz(-1) must throwA[IllegalArgumentException]
      SimFrequency.hz(Double.NaN) must throwA[IllegalArgumentException]
    }
  }

  "Pacing" should {

    "name real time" in {
      Pacing.RealTime.speed must beEqualTo(1.0)
      Pacing.RealTime.wallTime(490.ns) must beEqualTo(490.nanos)
      Pacing.RealTime.simTime(490.nanos) must beEqualTo(490.ns)
    }

    "convert through the gear ratio" in {
      val pacing = Pacing(1.us, per = 1.second)
      pacing.speed must beCloseTo(1e-6, 1e-12)
      pacing.wallTime(1.us) must beEqualTo(1.second)
      pacing.wallTime(500.ns) must beEqualTo(500.millis)
      pacing.simTime(1.second) must beEqualTo(1.us)
      pacing.simTime(2.millis) must beEqualTo(2.ns)
      // round-trips
      pacing.simTime(pacing.wallTime(490.ns)) must be_>=(490.ns)
      pacing.wallTime(pacing.simTime(490.millis)) must be_<=(490.millis)
    }

    "round wall time up and simulated time down" in {
      val pacing = Pacing(3.us, per = 1.second)
      pacing.wallTime(1.ns) must beEqualTo(333334.nanos)
      pacing.simTime(1.millis) must beEqualTo(3.ns)
      Pacing(1.us, per = 1.second).simTime(1999.micros) must beBetween(1.ns, 2.ns)
    }

    "saturate instead of overflowing" in {
      Pacing.RealTime.simTime(FiniteDuration(Long.MaxValue, NANOSECONDS)) must beEqualTo(
        SimDuration.fromTicks(Long.MaxValue)
      )
      Pacing(1.ns, per = 1.second).wallTime(SimDuration.fromTicks(Long.MaxValue)) must beEqualTo(
        FiniteDuration(Long.MaxValue, NANOSECONDS)
      )
    }

    "reject a ratio that is not a whole number of ticks per wall second" in {
      Pacing(SimDuration.Zero, per = 1.second) must throwA[IllegalArgumentException]
      Pacing(1.us, per = Duration.Zero) must throwA[IllegalArgumentException]
      Pacing(1.ns, per = 3.seconds) must throwA[IllegalArgumentException]
      Pacing(10.ns, per = 3.seconds) must throwA[IllegalArgumentException]
    }
  }

  "The time types" should {

    "reject mixing instants, durations, raw numbers and wall-clock durations at compile time" in {
      // positive control: the well-typed forms compile
      typeChecks("SimTime.Zero + 490.ns") must beTrue
      typeChecks("val d: SimDuration = 5.ms") must beTrue
      typeChecks("val w: FiniteDuration = 5.millis") must beTrue

      typeChecks("SimTime.Zero + SimTime.Zero") must beFalse
      typeChecks("val d: SimDuration = 5L") must beFalse
      typeChecks("val d: SimDuration = 5.millis") must beFalse
      typeChecks("val w: FiniteDuration = 5.ms") must beFalse
      typeChecks("490.ns + SimTime.Zero") must beFalse
    }
  }
}
