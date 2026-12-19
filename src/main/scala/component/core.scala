package component

import component.BuilderAPI.*
import core.*

/** A NAND gate (https://en.wikipedia.org/wiki/NAND_gate).
  */
def nand(in1: Port, in2: Port): Spec[Port] = newSpec {
  val _in1, _in2, out = new Port()
  summon[BuilderEnv].add("impl", NAND(_in1, _in2, out))
  in1 ~> _in1
  in2 ~> _in2
  out
}

/** A clock signal (https://en.wikipedia.org/wiki/Clock_signal).
  *
  * Toggles every `halfPeriod`, starting at `initialLevel` at power-on.
  */
def clock(halfPeriod: SimDuration, initialLevel: Boolean = true): Spec[Port] = newSpec {
  val out = new Port()
  summon[BuilderEnv].add("impl", Clock(halfPeriod, out, initialLevel))
  out
}

/** A clock signal running at `freq`, starting at `initialLevel` at power-on. The half-period is
  * [[Frequency.halfPeriod]]: rounded to the nearest tick, at least one tick.
  */
def clock(freq: Frequency, initialLevel: Boolean): Spec[Port] =
  clock(freq.halfPeriod, initialLevel)

def clock(freq: Frequency): Spec[Port] = clock(freq, initialLevel = true)

/** A switch enabling three-state logic (https://en.wikipedia.org/wiki/Three-state_logic).
  */
def switch(in: Port, enable: Port): Spec[Port] = newSpec {
  val _in, _enable, out = new Port()
  summon[BuilderEnv].add("impl", Switch(_in, out, _enable))
  in ~> _in
  enable ~> _enable
  out
}
