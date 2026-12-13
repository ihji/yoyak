package com.simplytyped.yoyak.framework.algo

import com.simplytyped.yoyak.framework.domain.{MapDom, LatticeOps}
import com.simplytyped.yoyak.framework.semantics.{Narrowing, Widening}
import com.simplytyped.yoyak.il.cfg.BasicBlock

trait FlowSensitiveFixedPointComputation[D]
    extends FlowSensitiveIteration[D]
    with CfgNavigator[D]
    with DoWidening[D] {
  implicit val ops: LatticeOps[D]

  val worklist = Worklist.empty[BasicBlock]

  private def getInput(
      map: MapDom[BasicBlock, D],
      inputs: Seq[D]
  ): D = {
    val input = inputs.foldLeft(ops.bottom) { (d, i) =>
      ops.\/(d, i)
    }
    input
  }

  def computeFixedPoint(
      startNodes: List[BasicBlock],
      narrowing: Option[Narrowing[D]] = None
  )(implicit widening: Option[Widening[D]] = None): MapDom[BasicBlock, D] = {
    worklist.add(startNodes: _*)
    var map = MapDom.empty[BasicBlock, D]
    while (worklist.size() > 0) {
      val bb             = worklist.pop().get
      val prevInputs     = memoryFetcher(map, bb)
      val prev           = getInput(map, prevInputs)
      val (mapOut, next) = work(map, prev, bb)
      val orig           = map.get(bb)
      val order = ops.partialCompare(next, orig)
      if (order > 0 || order.isNaN) {
        val grown = if (order.isNaN) ops.\/(orig, next) else next
        val widened = widening.fold(grown)(w => doWidening(w)(orig, grown, bb))
        map = mapOut.update(bb -> widened)
        val nextWork = getNextBlocks(bb)
        worklist.add(nextWork: _*)
      }
    }
    // All reachable equations need an initial visit, including stable successors of loop heads.
    narrowing.foreach { narrow =>
      worklist.add(map.keySet.toSeq: _*)
      while (worklist.size() > 0) {
        val bb = worklist.pop().get
        val old = map.get(bb)
        val input = getInput(map, memoryFetcher(map, bb))
        val (_, candidate) = work(map, input, bb)
        if (ops.partialCompare(candidate, old) < 0) {
          val refined = narrow.><(old, candidate)
          if (ops.partialCompare(refined, old) < 0) {
            map = if (ops.isBottom(refined)) map.remove(bb) else map.update(bb -> refined)
            worklist.add(getNextBlocks(bb): _*)
          }
        }
      }
    }
    map
  }
}
