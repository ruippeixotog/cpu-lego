package util

import scala.collection.mutable

/** Tarjan's strongly-connected-components algorithm over a directed graph whose nodes are `0 until nodeCount`. */
object Tarjan {

  /** The strongly connected components of the graph, each as the list of its nodes. Iterative, with an explicit work
    * stack, so graph depth never becomes call-stack depth.
    */
  def components(nodeCount: Int, successors: Int => Array[Int]): Vector[Vector[Int]] = {
    val index = Array.fill(nodeCount)(-1)
    val low = new Array[Int](nodeCount)
    val onStack = new Array[Boolean](nodeCount)
    val stack = mutable.ArrayDeque[Int]()
    val result = mutable.ArrayBuffer[Vector[Int]]()
    var counter = 0
    var root = 0
    while (root < nodeCount) {
      if (index(root) < 0) {
        val work = mutable.ArrayDeque[(Int, Int)]()
        index(root) = counter
        low(root) = counter
        counter += 1
        stack += root
        onStack(root) = true
        work += ((root, 0))
        while (work.nonEmpty) {
          val (v, ci) = work.last
          val children = successors(v)
          if (ci < children.length) {
            work(work.size - 1) = (v, ci + 1)
            val w = children(ci)
            if (index(w) < 0) {
              index(w) = counter
              low(w) = counter
              counter += 1
              stack += w
              onStack(w) = true
              work += ((w, 0))
            } else if (onStack(w)) {
              low(v) = math.min(low(v), index(w))
            }
          } else {
            work.removeLast()
            if (work.nonEmpty) {
              val (p, _) = work.last
              low(p) = math.min(low(p), low(v))
            }
            if (low(v) == index(v)) {
              val comp = Vector.newBuilder[Int]
              var w = -1
              while (w != v) {
                w = stack.removeLast()
                onStack(w) = false
                comp += w
              }
              result += comp.result()
            }
          }
        }
      }
      root += 1
    }
    result.toVector
  }
}
