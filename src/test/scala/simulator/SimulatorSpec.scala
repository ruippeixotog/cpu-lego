package simulator

import component.*
import component.BuilderAPI.*
import core.*
import org.scalacheck.Prop.forAll
import org.scalacheck.{Arbitrary, Gen}
import org.specs2.ScalaCheck
import org.specs2.mutable.Specification
import testkit.*
import util.Implicits.*

class SimulatorSpec extends BaseSpec {

  case class Instance(comb: List[Port] => Port, f: List[Boolean] => Boolean)
  class Spec(val numInputs: Int, val instance: BuilderEnv ?=> Instance)

  val andSpec = Spec(2, Instance(ins => and(ins(0), ins(1)), _.reduce(_ && _)))
  val orSpec = Spec(2, Instance(ins => or(ins(0), ins(1)), _.reduce(_ || _)))
  val notSpec = Spec(1, Instance(ins => component.not(ins.head), !_.head))

  val genSimpleSpec: Gen[Spec] =
    Gen.oneOf(andSpec, orSpec, notSpec)

  def genCompositeSpec(maxDepth: Int): Gen[Spec] = for {
    spec <- genSimpleSpec
    childSpecsFuncs <- Gen.listOfN(spec.numInputs, genSpec(maxDepth - 1))
  } yield {
    Spec(
      childSpecsFuncs.map(_.numInputs).sum, {
        val Instance(comb0, f0) = spec.instance
        val children = childSpecsFuncs.map { spec => (spec.numInputs, spec.instance) }

        def combine[A](children: List[(Int, List[A] => A)]): List[A] => List[A] = children match {
          case Nil => _ => Nil
          case (n, comb1) :: rest => { ins =>
            val (args, insRest) = ins.splitAt(n)
            comb1(args) :: combine(rest)(insRest)
          }
        }
        Instance(
          comb0.compose(combine(children.map { case (n, inst) => (n, inst.comb) })),
          f0.compose(combine(children.map { case (n, inst) => (n, inst.f) }))
        )
      }
    )
  }

  def genSpec(maxDepth: Int): Gen[Spec] =
    if (maxDepth == 0) genSimpleSpec
    else Gen.oneOf(genSimpleSpec, genCompositeSpec(maxDepth))

  given Arbitrary[Spec] = Arbitrary(genSpec(10))

  "The CircuitSimulator" should {

    "process correctly simultaneous events" in {
      val (out, comp) = buildComponent { nand(nand(High, Low), nand(High, Low)) }
      val sim = GateProcessor.setupAndRun(comp)
      sim.get(out) must beSome(false)
    }

    "compute complex boolean expression trees" in forAll { (spec: Spec) =>
      forAll(Gen.listOfN(spec.numInputs, genLogicLevel)) { sigs =>
        val ((out, expected), comp) = buildComponent {
          val Instance(comp, f) = spec.instance
          (comp(sigs), f(sigs.map(_.toBool)))
        }
        val sim = GateProcessor.setupAndRun(comp)
        sim.get(out) must beSome(expected)
      }
    }

    "handle well three-state buses" in {
      val in1, load1, in2, load2, bus = newPort()
      val (_, comp) = buildComponent {
        switch(in1, load1) ~> bus
        switch(in2, load2) ~> bus
      }
      runPlan(
        comp,
        100 -> { _.get(bus) must beNone },
        200 -> { _.set(in1, Some(false)).set(in2, Some(true)) },
        300 -> { _.get(bus) must beNone },
        400 -> { _.set(load1, Some(true)) },
        500 -> { _.get(bus) must beSome(false) },
        600 -> { _.set(load1, Some(false)).set(load2, Some(true)) },
        700 -> { _.get(bus) must beSome(true) }
      )
    }

    "record a Contention fault on persistent bus contention" in {
      val in1, in2, bus = newPort()
      val (_, comp) = buildComponent {
        switch(in1, High) ~> bus
        switch(in2, High) ~> bus
        summon[BuilderEnv].register("bus", bus)
      }
      val sim = GateProcessor
        .setup(comp)
        .set(in1, Some(true))
        .run(Some(SimTime.Zero + 200.ns)) // let the first drive settle: a single driver is no fault
        .set(in2, Some(false))
        .run() // the second drive disagrees persistently: one Contention fault
      sim.faults must haveSize(1)
      sim.faults.head must beAnInstanceOf[Fault.Contention]
      val contention = sim.faults.head.asInstanceOf[Fault.Contention]
      contention.nets must contain("bus")
      contention.values.toSet must beEqualTo(Set(true, false))
    }

    "not record a fault for agreeing multiple drivers" in {
      val in1, in2, bus = newPort()
      val (_, comp) = buildComponent {
        switch(in1, High) ~> bus
        switch(in2, High) ~> bus
      }
      val sim = GateProcessor
        .setup(comp)
        .set(in1, Some(true))
        .set(in2, Some(true))
        .run()
      sim.faults must beEmpty
      sim.get(bus) must beSome(true)
    }
  }
}
