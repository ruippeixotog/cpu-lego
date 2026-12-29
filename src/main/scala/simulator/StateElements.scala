package simulator

import scala.collection.mutable

import util.Tarjan

/** A single characterised cyclic region of a [[Netlist]]: a bistable storage core, an oscillator, or a cyclic region
  * that could not be characterised as either.
  */
sealed trait StateElement {

  /** The nets inside the region (the nets driven by the region's primitives). */
  def memberNets: Set[Int]

  /** The nets outside the region that its primitives read, in ascending order; constant nets are folded before the
    * analysis and never appear here.
    */
  def inputNets: Vector[Int]

  /** The member nets that leave the region — read by primitives outside it, or exposed as top-level pins — in ascending
    * order.
    */
  def outputNets: Vector[Int]
}

object StateElement {

  /** A bistable storage core: under some input assignments it holds either of two stable states, and under every
    * assignment its next state is a function of the inputs and the stored bit.
    *
    * @param stateNet
    *   the representative member net whose value is the stored bit
    * @param truthTable
    *   the next-state function `q' = f(inputs, q)`, indexed by a bitmask whose bit `p` is the value of `inputNets(p)`
    *   and whose bit `inputNets.size` is the current state bit
    */
  final case class Bistable(
      memberNets: Set[Int],
      inputNets: Vector[Int],
      outputNets: Vector[Int],
      stateNet: Int,
      truthTable: Vector[Boolean]
  ) extends StateElement {

    /** The next state bit under the given input values (one entry per net in `inputNets`) and current state bit. */
    def nextState(inputs: Map[Int, Boolean], state: Boolean): Boolean = {
      var idx = 0
      var p = 0
      while (p < inputNets.size) {
        if (inputs(inputNets(p))) idx |= (1 << p)
        p += 1
      }
      if (state) idx |= (1 << inputNets.size)
      truthTable(idx)
    }
  }

  /** A cyclic region with no stable state under some fully-driven input assignment: it oscillates. */
  final case class Oscillator(memberNets: Set[Int], inputNets: Vector[Int], outputNets: Vector[Int])
      extends StateElement

  /** A cyclic region that is neither a bistable nor an oscillator: too large to characterise exhaustively, more than
    * one bit of state, no assignment that stores anything, or assignments that leave a member net floating or contended
    * (undriven values are lint's concern, not this analysis's).
    */
  final case class Unsupported(memberNets: Set[Int], inputNets: Vector[Int], outputNets: Vector[Int])
      extends StateElement
}

/** The result of the state-element analysis over a [[Netlist]]: every bistable core found (at latch granularity), plus
  * the cyclic regions that remained after cutting at the bistables and were characterised as oscillators or
  * unsupported.
  *
  * @param elements
  *   the characterised regions, ordered by their lowest member net
  * @param passes
  *   per-pass counts of the cut-and-recompute iteration
  */
final case class StateElements(elements: Vector[StateElement], passes: Vector[StateElements.Pass]) {

  /** The bistable storage elements found. */
  def bistables: Vector[StateElement.Bistable] = elements.collect { case b: StateElement.Bistable => b }

  /** The residual cyclic regions characterised as oscillators. */
  def oscillators: Vector[StateElement.Oscillator] = elements.collect { case o: StateElement.Oscillator => o }

  /** The residual cyclic regions that could not be characterised. */
  def unsupported: Vector[StateElement.Unsupported] = elements.collect { case u: StateElement.Unsupported => u }

  /** A human-readable report: per-pass counts, then every element with hierarchical net names. */
  def report(netlist: Netlist): String = {
    def name(net: Int): String = netlist.nameOf(net).getOrElse(s"<net $net>")
    val sb = new StringBuilder
    sb ++= s"State elements: ${bistables.size} bistable, ${oscillators.size} oscillator, ${unsupported.size} unsupported\n"
    passes.zipWithIndex.foreach { case (pass, i) =>
      sb ++= s"Pass ${i + 1}: ${pass.bistablesFound} bistables found, ${pass.cutsMade} cuts made, ${pass.residualSccs} residual SCCs\n"
    }
    elements.foreach { el =>
      val kind = el match {
        case _: StateElement.Bistable => "Bistable"
        case _: StateElement.Oscillator => "Oscillator"
        case _: StateElement.Unsupported => "Unsupported"
      }
      sb ++= s"\n$kind: members [${el.memberNets.toVector.sorted.map(name).mkString(", ")}]"
      sb ++= s"\n  inputs: [${el.inputNets.map(name).mkString(", ")}]"
      sb ++= s"\n  outputs: [${el.outputNets.map(name).mkString(", ")}]"
      el match {
        case b: StateElement.Bistable =>
          var sets, resets, holds = 0
          var a = 0
          while (a < (1 << b.inputNets.size)) {
            val fromLow = b.truthTable(a)
            val fromHigh = b.truthTable(a | (1 << b.inputNets.size))
            if (fromLow && fromHigh) sets += 1
            else if (!fromLow && !fromHigh) resets += 1
            else holds += 1
            a += 1
          }
          sb ++= s"\n  state: ${name(b.stateNet)}; over ${1 << b.inputNets.size} input assignments: $sets set, $resets reset, $holds hold"
        case _ =>
      }
      sb ++= "\n"
    }
    sb.result()
  }
}

object StateElements {

  /** Per-pass counts of the analysis iteration. `residualSccs` is the number of cyclic SCCs left after the pass's cuts
    * (for the last pass, the regions reported as oscillators or unsupported).
    */
  final case class Pass(bistablesFound: Int, cutsMade: Int, residualSccs: Int)

  /** Maximum number of internal nets for a region to be characterised exhaustively. */
  val MaxInternalNets = 16

  /** Maximum number of external inputs for a region to be characterised exhaustively. */
  val MaxExternalInputs = 8

  /** Maximum number of nets in a single cycle considered by the core search. */
  private val MaxCycleNets = 12

  /** Maximum number of cycles of one length enumerated from a single seed net in the core search. */
  private val MaxCyclesPerSeed = 256

  /** Maximum DFS expansions when enumerating cycles of one length from a single seed net. Keeps hub nets (e.g. buses)
    * from making the search unbounded; exhausting it only means fewer cores are searched for, never a wrong
    * characterisation.
    */
  private val MaxExpansionsPerSeed = 1000000

  /** Analyse `netlist`, finding where storage lives without knowing anything about the components it was built from.
    *
    * The gate graph (an edge from each net to the nets driven by the primitives reading it) is decomposed into SCCs.
    * Inside an SCC, storage cores are searched for by cycle length first — 2-net cores across the whole SCC, then 3-net
    * ones, and so on — because almost any even cycle characterises as a bistable once its side inputs are free, so a
    * longer cycle through a register's load mux and both latches would otherwise swallow the latches it passes through;
    * the shortest cores are the latches themselves. A pass stops at the first length that yields cores. An SCC with no
    * bistable core is characterised as a whole, which covers a core that is the entire SCC. The graph is then cut at
    * every bistable found — the nets of a found bistable become pseudo-inputs, severing the loops through it — and the
    * SCCs are recomputed, repeating until nothing changes. Whatever is still cyclic at that point is a real
    * combinational loop, characterised normally: an oscillator if some fully-driven input assignment has no stable
    * state, unsupported otherwise.
    */
  def apply(netlist: Netlist): StateElements = new Analyser(netlist).run()

  /** A set of nets with the primitives driving them, evaluated as a unit-delay Boolean region. Constant nets are folded
    * into the evaluation, so they never take part in the member/input accounting.
    */
  private final class Region(netlist: Netlist, pinNets: Set[Int], val members: Vector[Int]) {
    val memberSet: Set[Int] = members.toSet

    private val memberPos: Map[Int, Int] = members.zipWithIndex.toMap

    /** Packed references of every primitive driving a member net (NANDs and Switches; clocks are flagged apart). */
    val primRefs: Vector[Int] =
      members.flatMap(net => netlist.driversOf(net).toVector).distinct.filter { ref =>
        Netlist.refKind(ref) != Netlist.ClockKind
      }

    private val primRefSet: Set[Int] = primRefs.toSet

    val hasClockDriver: Boolean =
      members.exists(net => netlist.driversOf(net).exists(ref => Netlist.refKind(ref) == Netlist.ClockKind))

    val inputNets: Vector[Int] =
      primRefs
        .flatMap { ref =>
          Netlist.refKind(ref) match {
            case Netlist.NandKind =>
              val i = Netlist.refIndex(ref)
              List(netlist.nandIn1(i), netlist.nandIn2(i))
            case Netlist.SwitchKind =>
              val i = Netlist.refIndex(ref)
              List(netlist.switchIn(i), netlist.switchEn(i))
            case _ => Nil
          }
        }
        .filter(net => net != netlist.lowNet && net != netlist.highNet && !memberSet.contains(net))
        .distinct
        .sorted

    private val inputPos: Map[Int, Int] = inputNets.zipWithIndex.toMap

    val outputNets: Vector[Int] =
      members.filter { net =>
        pinNets.contains(net) || netlist.readersOf(net).exists(ref => !primRefSet.contains(ref))
      }

    def withinLimits: Boolean =
      members.size <= MaxInternalNets && inputNets.size <= MaxExternalInputs && !hasClockDriver

    /** The value of member `net` in the candidate state bitmask `state`. */
    def stateBit(state: Int, net: Int): Boolean = ((state >> memberPos(net)) & 1) == 1

    private def valueOf(net: Int, state: Int, assignment: Int): Boolean =
      if (net == netlist.lowNet) false
      else if (net == netlist.highNet) true
      else {
        val mp = memberPos.get(net)
        if (mp.isDefined) ((state >> mp.get) & 1) == 1
        else ((assignment >> inputPos(net)) & 1) == 1
      }

    /** One unit-delay step of every member net under the given state and input assignment, as a bitmask over member
      * positions; -1 when some member net is left undriven or driven to both values (a floating or contended bus net),
      * in which case the candidate state is not a fixed point and the assignment is not fully driven.
      */
    def step(state: Int, assignment: Int): Int = {
      var next = 0
      var p = 0
      while (p < members.size) {
        val drivers = netlist.driversOf(members(p))
        var driven = -1 // -1 undriven, 0/1 driven value, 2 contended
        var d = 0
        while (d < drivers.length && driven != 2) {
          val ref = drivers(d)
          def drive(v: Boolean): Unit = {
            val vi = if (v) 1 else 0
            driven = if (driven < 0 || driven == vi) vi else 2
          }
          Netlist.refKind(ref) match {
            case Netlist.NandKind =>
              val i = Netlist.refIndex(ref)
              drive(
                !(valueOf(netlist.nandIn1(i), state, assignment) &&
                  valueOf(netlist.nandIn2(i), state, assignment))
              )
            case Netlist.SwitchKind =>
              val i = Netlist.refIndex(ref)
              if (valueOf(netlist.switchEn(i), state, assignment)) {
                drive(valueOf(netlist.switchIn(i), state, assignment))
              }
            case _ => // a clock output is not a Boolean function of the region; flagged by hasClockDriver
          }
          d += 1
        }
        if (driven < 0 || driven == 2) return -1
        if (driven == 1) next |= (1 << p)
        p += 1
      }
      next
    }
  }

  /** Exhaustively characterise a region: enumerate the stable states (fixed points of the unit-delay update) of every
    * external input assignment.
    */
  private def characterise(netlist: Netlist, pinNets: Set[Int], members: Vector[Int]): StateElement = {
    val region = new Region(netlist, pinNets, members)
    def unsupported = StateElement.Unsupported(region.memberSet, region.inputNets, region.outputNets)
    if (!region.withinLimits) return unsupported
    val nAssignments = 1 << region.inputNets.size
    val nStates = 1 << region.members.size
    val fixedPoints = new Array[List[Int]](nAssignments)
    var unsupportedAssignment = false
    var a = 0
    while (a < nAssignments) {
      var fps = List.empty[Int]
      var count = 0
      var undriven = false
      var s = 0
      while (s < nStates && count <= 2) {
        val next = region.step(s, a)
        if (next < 0) undriven = true
        else if (next == s) {
          count += 1
          fps = s :: fps
        }
        s += 1
      }
      // An assignment counts as oscillating only when the region is fully driven under it and still has no stable
      // state; an assignment that leaves a member floating or contended decides nothing either way.
      if (count == 0 && !undriven) {
        return StateElement.Oscillator(region.memberSet, region.inputNets, region.outputNets)
      }
      // A floating or contended member, or more than two stable states (more than one bit of state), rules out a
      // bistable without deciding oscillation.
      if (undriven || count > 2) unsupportedAssignment = true
      fixedPoints(a) = fps.reverse
      a += 1
    }
    if (unsupportedAssignment) return unsupported
    if (!fixedPoints.exists(_.size == 2)) return unsupported // no assignment stores anything
    // The region is a bistable when some member net carries the state bit: under every two-state assignment the
    // two stable states differ on it, so it can serve as the representative net. Output nets are preferred; a
    // region at the design boundary may have none (its outputs are read by nothing), in which case any member
    // net carrying the bit does.
    val repCandidates = region.outputNets ++ region.members.filterNot(region.outputNets.contains)
    val rep = repCandidates.find { out =>
      fixedPoints.forall { fps =>
        fps.size != 2 || region.stateBit(fps.head, out) != region.stateBit(fps(1), out)
      }
    }
    rep match {
      case None => unsupported
      case Some(stateNet) =>
        val values = new Array[Boolean](nAssignments * 2)
        val stateBitPos = 1 << region.inputNets.size
        var a = 0
        while (a < nAssignments) {
          val fps = fixedPoints(a)
          if (fps.size == 1) {
            val bit = region.stateBit(fps.head, stateNet)
            values(a) = bit
            values(a | stateBitPos) = bit
          } else {
            values(a) = false // hold: the next bit is the current bit
            values(a | stateBitPos) = true
          }
          a += 1
        }
        StateElement.Bistable(region.memberSet, region.inputNets, region.outputNets, stateNet, values.toVector)
    }
  }

  /** The cut-and-iterate algorithm: find bistables in the cyclic SCCs, cut the graph at their nets, recompute the SCCs,
    * and repeat until a pass finds nothing; whatever is still cyclic is then characterised as a residual oscillator or
    * unsupported region.
    */
  private final class Analyser(netlist: Netlist) {

    // Net graph adjacency: succ(n) = nets driven by the primitives reading n, ascending and duplicate-free.
    private val succ: Array[Array[Int]] = Array.tabulate(netlist.netCount) { net =>
      val out = mutable.ArrayBuffer[Int]()
      val rs = netlist.readersOf(net)
      var i = 0
      while (i < rs.length) {
        Netlist.refKind(rs(i)) match {
          case Netlist.NandKind => out += netlist.nandOut(Netlist.refIndex(rs(i)))
          case Netlist.SwitchKind => out += netlist.switchOut(Netlist.refIndex(rs(i)))
          case _ => // clocks read nothing and never appear as readers
        }
        i += 1
      }
      out.distinct.sorted.toArray
    }

    private val cuts = mutable.Set[Int]()

    /** Nets exposed as pins of the top-level component: a region net on a pin leaves the region even when no primitive
      * reads it.
      */
    private val pinNets: Set[Int] = netlist.pins.map(_.net).toSet

    def run(): StateElements = {
      val elements = mutable.ArrayBuffer[StateElement]()
      val passes = mutable.ArrayBuffer[Pass]()
      var residual = cyclicSccs()
      var searching = true
      while (searching) {
        val found = residual.flatMap(findBistables)
        elements ++= found
        val cutsMade = found.map(_.memberNets.size).sum
        cuts ++= found.flatMap(_.memberNets)
        residual = cyclicSccs()
        passes += Pass(found.size, cutsMade, residual.size)
        searching = found.nonEmpty
      }
      // Whatever is still cyclic is a real combinational loop: characterise it normally. It cannot characterise as
      // a bistable — the last pass searched these same SCCs and found none.
      elements ++= residual.map(scc => characterise(netlist, pinNets, scc))
      StateElements(elements.toVector.sortBy(el => (el.memberNets.min, el.memberNets.size)), passes.toVector)
    }

    /** Every bistable in one SCC: the shortest bistable cores inside it, or the SCC itself when it characterises as one
      * and contains no core.
      */
    private def findBistables(scc: Vector[Int]): Vector[StateElement.Bistable] = {
      val cores = findBistableCores(scc)
      if (cores.nonEmpty) cores
      else {
        characterise(netlist, pinNets, scc) match {
          case b: StateElement.Bistable => Vector(b)
          case _ => Vector.empty
        }
      }
    }

    /** The cyclic SCCs of the graph with the current cuts applied, in a deterministic order. An SCC is cyclic when it
      * has more than one net, or its single net feeds itself.
      */
    private def cyclicSccs(): Vector[Vector[Int]] =
      Tarjan
        .components(netlist.netCount, net => if (cuts.contains(net)) Array.emptyIntArray else succ(net))
        .filter { comp =>
          comp.size > 1 || (!cuts.contains(comp.head) && succ(comp.head).contains(comp.head))
        }
        .map(_.sorted)
        .sortBy(c => (c.head, c.size))

    /** Search one SCC for bistable cores by cycle length first: every core of the shortest length that yields any,
      * across the whole SCC, excluding the nets of cores already accepted at that length, so the cores found are
      * disjoint. Longer cores are left to later passes, after these are cut and the SCCs recomputed.
      */
    private def findBistableCores(scc: Vector[Int]): Vector[StateElement.Bistable] = {
      val sccSet = scc.toSet
      var len = 1
      while (len <= MaxCycleNets && len <= scc.size) {
        val accepted = mutable.Set[Int]()
        val cores = mutable.ArrayBuffer[StateElement.Bistable]()
        val seen = mutable.Set[Set[Int]]()
        scc.foreach { seed =>
          if (!accepted.contains(seed)) {
            cyclesThrough(seed, sccSet, accepted, len).foreach { cycle =>
              val set = cycle.toSet
              if (!seen.contains(set) && set.intersect(accepted).isEmpty) {
                seen += set
                characterise(netlist, pinNets, cycle) match {
                  case b: StateElement.Bistable =>
                    cores += b
                    accepted ++= set
                  case _ =>
                }
              }
            }
          }
        }
        if (cores.nonEmpty) return cores.toVector
        len += 1
      }
      Vector.empty
    }

    /** Elementary cycles of exactly `len` nets through `seed` within `allowed`, where `seed` is the cycle's lowest net
      * — so each cycle in the SCC is enumerated exactly once, from its lowest net. The search depth is bounded by
      * [[MaxCycleNets]], so an explicit-stack DFS never grows with the graph.
      */
    private def cyclesThrough(
        seed: Int,
        allowed: Set[Int],
        excluded: mutable.Set[Int],
        len: Int
    ): Vector[Vector[Int]] = {
      if (len == 1) {
        return if (succ(seed).contains(seed)) Vector(Vector(seed)) else Vector.empty
      }
      val found = mutable.ArrayBuffer[Vector[Int]]()
      var spent = 0
      val path = mutable.ArrayDeque[Int](seed)
      val inPath = mutable.Set[Int](seed)
      // Explicit stack of (net, next successor index) frames; depth never exceeds MaxCycleNets.
      val stack = mutable.ArrayDeque[(Int, Int)]((seed, 0))
      while (stack.nonEmpty && spent < MaxExpansionsPerSeed && found.size < MaxCyclesPerSeed) {
        val (v, ci) = stack.last
        val children = succ(v)
        if (ci < children.length) {
          stack(stack.size - 1) = (v, ci + 1)
          val w = children(ci)
          spent += 1
          if (w == seed && path.size == len) {
            found += path.toVector.sorted
          } else if (
            w > seed && path.size < len && allowed.contains(w) && !excluded.contains(w) && !inPath.contains(w)
          ) {
            path += w
            inPath += w
            stack += ((w, 0))
          }
        } else {
          stack.removeLast()
          path.removeLast()
          inPath -= v
        }
      }
      found.toVector.sortBy(_.mkString(" "))
    }
  }
}
