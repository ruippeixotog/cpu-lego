package util

import org.specs2.mutable.Specification

class TarjanSpec extends Specification {

  "Tarjan.components" should {

    "find the strongly connected components of a plain graph" in {
      // 0 -> 1 -> 2 -> 0, 2 -> 3 -> 4 -> 3, 4 -> 5
      val graph = Array(Array(1), Array(2), Array(0, 3), Array(4), Array(3, 5), Array.emptyIntArray)
      val comps = Tarjan.components(graph.length, graph(_)).map(_.toSet).toSet
      comps must beEqualTo(Set(Set(0, 1, 2), Set(3, 4), Set(5)))
    }

    "handle a chain of 100000 nodes without recursion" in {
      val n = 100000
      val comps = Tarjan.components(n, i => if (i + 1 < n) Array(i + 1) else Array.emptyIntArray)
      comps must haveSize(n)
      comps.forall(_.size == 1) must beTrue
    }

    "find one component in a ring of 100000 nodes" in {
      val n = 100000
      val comps = Tarjan.components(n, i => Array((i + 1) % n))
      comps must haveSize(1)
      comps.head must haveSize(n)
    }
  }
}
