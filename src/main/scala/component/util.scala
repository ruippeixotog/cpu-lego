package component

import component.BuilderAPI.*
import core.*

/** A clock signal running at `freq`; see [[SimFrequency.halfPeriod]] for how the half-period is rounded. */
def clockAt(freq: SimFrequency, initialLevel: Boolean = true): Spec[Port] =
  clock(freq.halfPeriod, initialLevel)

def multi(f: (Port, Port) => Port)(ports: Port*): Port =
  ports.reduce(f)

def buffered[N <: Int](enable: Port)(xs: Bus[N]): Spec[Bus[N]] = newSpec {
  xs.map(switch(_, enable))
}
