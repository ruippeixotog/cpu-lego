package core

import scala.annotation.targetName
import scala.concurrent.duration.{Duration, FiniteDuration, NANOSECONDS}

/** The simulation time base: the only place the physical length of a tick is defined. */
object TimeBase {

  /** Ticks per second of simulated time. 1 tick = 1 ns. */
  inline val TicksPerSecond = 1_000_000_000L

  /** Ticks per unit, for units that divide a second evenly. A base too coarse for the unit is a compile error. */
  inline def ticksPer(inline unitsPerSecond: Long): Long =
    inline if (TicksPerSecond % unitsPerSecond != 0) compiletime.error("time base too coarse for this unit")
    else TicksPerSecond / unitsPerSecond
}

/** A span of simulated time. Distinct from [[SimTime]] and from wall-clock [[FiniteDuration]]: simulated and wall-clock
  * durations convert only through a [[Pacing]].
  */
opaque type SimDuration = Long

object SimDuration {
  val Zero: SimDuration = 0L

  /** The time base's resolution: the smallest positive duration, "the next instant". */
  val Tick: SimDuration = 1L

  def nanos(n: Long): SimDuration = Math.multiplyExact(n, TimeBase.ticksPer(1_000_000_000L))
  def micros(n: Long): SimDuration = Math.multiplyExact(n, TimeBase.ticksPer(1_000_000L))
  def millis(n: Long): SimDuration = Math.multiplyExact(n, TimeBase.ticksPer(1_000L))

  /** Raw constructor, for engine internals and the netlist IR only. */
  def fromTicks(n: Long): SimDuration = n

  given Ordering[SimDuration] = Ordering.Long

  extension (d: SimDuration) {

    /** Raw ticks, for engine internals and the netlist IR only. */
    def ticks: Long = d

    def +(o: SimDuration): SimDuration = Math.addExact(d, o)
    def -(o: SimDuration): SimDuration = Math.subtractExact(d, o)
    def *(k: Long): SimDuration = Math.multiplyExact(d, k)

    def <(o: SimDuration): Boolean = d < o
    def <=(o: SimDuration): Boolean = d <= o
    def >(o: SimDuration): Boolean = d > o
    def >=(o: SimDuration): Boolean = d >= o

    /** The duration in nanoseconds, for reports. Never a wall-clock duration. */
    def toNanos: Double = d.toDouble / TimeBase.ticksPer(1_000_000_000L).toDouble

    /** The duration in the largest unit that divides it evenly, e.g. "490 ns", "4 us", "2 ms". */
    def show: String = {
      val perMilli = TimeBase.ticksPer(1_000L)
      val perMicro = TimeBase.ticksPer(1_000_000L)
      if (d != 0 && d % perMilli == 0) s"${d / perMilli} ms"
      else if (d != 0 && d % perMicro == 0) s"${d / perMicro} us"
      else {
        val ns = d.toDouble / TimeBase.ticksPer(1_000_000_000L).toDouble
        if (ns == ns.toLong.toDouble) s"${ns.toLong} ns" else s"$ns ns"
      }
    }
  }
}

// Simulated-time literals: `490.ns`, `4.us`, `1.ms`. The spellings never clash with
// `scala.concurrent.duration`'s wall-clock literals (`5.millis` is wall time, `5.ms` simulated).
extension (n: Long) {
  def ns: SimDuration = SimDuration.nanos(n)
  def us: SimDuration = SimDuration.micros(n)
  def ms: SimDuration = SimDuration.millis(n)
}

extension (n: Int) {
  @targetName("nsInt") def ns: SimDuration = SimDuration.nanos(n.toLong)
  @targetName("usInt") def us: SimDuration = SimDuration.micros(n.toLong)
  @targetName("msInt") def ms: SimDuration = SimDuration.millis(n.toLong)
}

/** An instant of simulated time, counted from power-on. Instants and durations are distinct types: an instant plus a
  * duration is an instant, and the difference of two instants is a duration.
  */
opaque type SimTime = Long

object SimTime {
  val Zero: SimTime = 0L

  /** Raw constructor, for engine internals only. */
  def fromTicks(n: Long): SimTime = n

  given Ordering[SimTime] = Ordering.Long

  extension (t: SimTime) {

    /** Raw ticks since power-on, for engine internals only. */
    def ticks: Long = t

    def +(d: SimDuration): SimTime = Math.addExact(t, d)
    def -(d: SimDuration): SimTime = Math.subtractExact(t, d)
    @targetName("since") def -(o: SimTime): SimDuration = Math.subtractExact(t, o)

    def <(o: SimTime): Boolean = t < o
    def <=(o: SimTime): Boolean = t <= o
    def >(o: SimTime): Boolean = t > o
    def >=(o: SimTime): Boolean = t >= o
  }
}

/** A clock frequency. */
opaque type Frequency = Double

object Frequency {

  /** A frequency of `x` hertz. */
  def hz(x: Double): Frequency = {
    require(x > 0 && x.isFinite, "frequency must be positive")
    x
  }

  extension (f: Frequency) {
    def inHz: Double = f

    /** Half the period, rounded to the nearest tick and at least one tick. The only rounding conversion in the time
      * API.
      */
    def halfPeriod: SimDuration =
      math.max(1L, math.round(TimeBase.TicksPerSecond.toDouble / (2 * f)))

    def period: SimDuration = Math.multiplyExact(Frequency.halfPeriod(f), 2L)
  }
}

// Frequency literals: `1.Hz`, `500.kHz`, `1.0205.MHz`.
extension (x: Double) {
  def Hz: Frequency = Frequency.hz(x)
  def kHz: Frequency = Frequency.hz(x * 1e3)
  def MHz: Frequency = Frequency.hz(x * 1e6)
}

extension (n: Int) {
  @targetName("HzInt") def Hz: Frequency = Frequency.hz(n.toDouble)
  @targetName("kHzInt") def kHz: Frequency = Frequency.hz(n.toDouble * 1e3)
  @targetName("MHzInt") def MHz: Frequency = Frequency.hz(n.toDouble * 1e6)
}

/** How fast a live simulation runs: simulated time per wall-clock time, as an exact integer ratio of ticks per
  * wall-clock second. The only conversion between simulated and wall-clock time.
  */
final class Pacing private (val ticksPerWallSecond: Long) {

  /** Speed relative to real time: 1.0 is real time. */
  def speed: Double = ticksPerWallSecond.toDouble / TimeBase.TicksPerSecond.toDouble

  /** Wall time this pacing takes to cover `d`, rounded up and saturating. */
  def wallTime(d: SimDuration): FiniteDuration = {
    val nanos = Pacing.ceilDiv(BigInt(SimDuration.ticks(d)) * Pacing.NanosPerSecond, BigInt(ticksPerWallSecond))
    FiniteDuration(Pacing.saturate(nanos), NANOSECONDS)
  }

  /** Simulated time covered in `w` of wall time, rounded down and saturating. */
  def simTime(w: FiniteDuration): SimDuration =
    SimDuration.fromTicks(
      Pacing.saturate(Pacing.floorDiv(BigInt(w.toNanos) * ticksPerWallSecond, BigInt(Pacing.NanosPerSecond)))
    )

  override def equals(other: Any): Boolean = other match {
    case that: Pacing => ticksPerWallSecond == that.ticksPerWallSecond
    case _ => false
  }

  override def hashCode: Int = ticksPerWallSecond.hashCode

  override def toString: String = s"Pacing($ticksPerWallSecond ticks per wall second)"
}

object Pacing {
  private val NanosPerSecond = 1_000_000_000L

  /** One second of simulated time per second of wall time, at any time-base resolution. */
  val RealTime: Pacing = new Pacing(TimeBase.TicksPerSecond)

  /** `sim` of simulated time per `per` of wall time, e.g. `Pacing(1.us, per = 1.second)`. The ratio must be a whole
    * number of ticks per wall-clock second, at least one.
    */
  def apply(sim: SimDuration, per: FiniteDuration): Pacing = {
    require(sim > SimDuration.Zero, "sim must be positive")
    require(per > Duration.Zero, "per must be positive")
    val numerator = BigInt(SimDuration.ticks(sim)) * NanosPerSecond
    val denominator = BigInt(per.toNanos)
    require(numerator % denominator == 0, "pacing must be a whole number of ticks per wall-clock second")
    val ratio = numerator / denominator
    require(ratio >= 1 && ratio <= Long.MaxValue, "pacing must be at least one tick per wall-clock second")
    new Pacing(ratio.toLong)
  }

  private def ceilDiv(a: BigInt, b: BigInt): BigInt = {
    val q = a / b
    if (a % b != 0 && a > 0) q + 1 else q
  }

  private def floorDiv(a: BigInt, b: BigInt): BigInt = {
    val q = a / b
    if (a % b != 0 && a < 0) q - 1 else q
  }

  private def saturate(n: BigInt): Long =
    if (n > Long.MaxValue) Long.MaxValue
    else if (n < Long.MinValue) Long.MinValue
    else n.toLong
}
