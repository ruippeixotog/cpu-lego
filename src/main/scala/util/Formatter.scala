package util

import simulator.{Index, Sim}
import util.Implicits.*

case class Formatter(sim: Sim, index: Index)(
    renderer: PartialFunction[(String, Vector[Option[Boolean]]), Any] = (spec, _) => {}
) {

  def print(fmt: String): Unit =
    println(format(fmt))

  def format(fmt: String): String =
    format(fmt, Vector())

  private def format(fmt: String, last: Vector[Option[Boolean]]): String = fmt match {
    case Formatter.patt(head, spec, path, from, until, tail) =>
      val bus = if (path == "*") last else getBus(path)
      val bus1 = if (from == null) bus else bus.slice(from.toInt, until.toInt)
      head + render(spec, bus1) + format(tail, bus)
    case _ => fmt
  }

  def render(spec: String, v: Vector[Option[Boolean]]): String = spec match {
    case "b" => v.map(_.fold('x')(_.toInt)).mkString
    case "u" => v.sequence.fold("x")(_.toInt.toString)
    case "i" => v.sequence.fold("x")(_.toSignedInt.toString)
    case _ =>
      renderer
        .lift(spec, v)
        .getOrElse(throw new Exception(s"Invalid specifier: ${spec}"))
        .toString
  }

  private def getBus(path: String): Vector[Option[Boolean]] =
    index.buses.get(path).map(sim.get(_)).getOrElse(Vector(sim.get(index.ports(path))))
}

object Formatter {

  private val patt = raw"(?s)([^%]*)%([0-9a-z]+)\{([^}\[]+)(?:\[(\d+),(\d+)\])?\}(.*)".r

  /** The paths a template references, excluding `*`, which re-reads the previous path. */
  def paths(fmt: String): Set[String] = fmt match {
    case patt(_, _, path, _, _, tail) =>
      val rest = paths(tail)
      if (path == "*") rest else rest + path
    case _ => Set.empty
  }
}
