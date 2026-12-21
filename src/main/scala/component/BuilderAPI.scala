package component

import scala.annotation.StaticAnnotation

import core.*

object BuilderAPI extends BuilderAPILowPriority {

  trait BuilderEnv {
    def componentName: Option[String]

    def add(name: String, comp: Component): Unit
    def register(name: String, port: Port | Ports, dir: Option[Direction] = None): Unit
    def wire(port1: Port, port2: Port): Unit
  }

  type Spec[A] = BuilderEnv ?=> A

  // port operations

  inline def newPort(): Port = ${ BuilderAPIMacros.newPort() }
  inline def newBus(n: Int): Bus[n.type] = ${ BuilderAPIMacros.newBus[n.type]('n) }

  extension (self: Port) {
    inline def ~>(port: Port)(using env: BuilderEnv) =
      env.wire(self, port)
  }

  extension [N <: Int](self: Bus[N]) {
    inline def ~>(that: Bus[N])(using env: BuilderEnv) = {
      assert(self.length == that.length, "Connected port vectors are not the same size")
      self.zip(that).foreach(env.wire)
    }
  }

  // component operations

  inline def newSpec[A](inline spec: Spec[A])(using BuilderEnv): A =
    ${ BuilderAPIMacros.newSpec('spec) }

  def buildComponent[A](spec: Spec[A]): (A, Component) =
    buildComponent(None, spec)

  def buildComponent[A](name: Option[String], spec: Spec[A]): (A, Component) = {
    var components = Map.empty[String, Component]
    var wires = List.empty[(Port, Port)]
    var namedPorts = Map.empty[String, (Option[Direction], Port | Ports)]

    def candidateNames(name: String): Iterator[String] =
      Iterator(name) ++ Iterator.from(1).map(name + "$" + _)

    val env = new BuilderEnv {
      def componentName = name

      def add(name: String, comp: Component) = {
        candidateNames(name).find(!components.contains(_)).foreach { components += (_, comp) }
      }

      def register(name: String, port: Port | Ports, dir: Option[Direction] = None) = namedPorts += (name, (dir, port))

      def wire(port1: Port, port2: Port) = wires = (port1, port2) :: wires
    }

    return (
      spec(using env),
      CompositeComponent(name.getOrElse(super.toString), components, wires, namedPorts)
    )
  }

  // annotations

  final class hidden extends StaticAnnotation
  final class inout extends StaticAnnotation
}

trait BuilderAPILowPriority {

  /** [[BuilderAPI.newBus]] for a width already carrying its type, as in `newBus(d.length)` for a `Bus[N]`. It lives in
    * this low-priority trait so the singleton-width overload wins where it applies; the `DummyImplicit` distinguishes
    * the overloads after erasure.
    */
  inline def newBus[N <: Int](n: N)(using DummyImplicit): Bus[N] = ${ BuilderAPIMacros.newBus[N]('n) }
}
