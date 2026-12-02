package com.simplytyped.yoyak.analysis

import com.simplytyped.yoyak.analysis.IntervalAnalysis.Memory
import com.simplytyped.yoyak.framework.ForwardAnalysis.FlowSensitiveForwardAnalysis
import com.simplytyped.yoyak.framework.domain.Galois.SetAbstraction
import com.simplytyped.yoyak.framework.domain.{ArithmeticOps, LatticeOps, MapDom}
import com.simplytyped.yoyak.framework.domain.arith.{Interval, IntervalInt, Interv, IntervBottom, IntervTop}
import com.simplytyped.yoyak.framework.domain.arith.Interval._
import com.simplytyped.yoyak.framework.domain.mem.MemElems.{AbsArith, AbsTop}
import com.simplytyped.yoyak.framework.semantics.Narrowing
import com.simplytyped.yoyak.il.CommonIL.Type.IntegerType
import com.simplytyped.yoyak.il.CommonIL.Statement.{Assume, CoreStmt}
import com.simplytyped.yoyak.il.CommonIL.Value.{BinOp, CondBinExp, IntegerConstant, Local, Param}
import com.simplytyped.yoyak.framework.domain.mem.MemDom
import com.simplytyped.yoyak.framework.semantics.{
  Widening,
  StdSemantics,
  AbstractTransferable
}
import com.simplytyped.yoyak.il.cfg.{BasicBlock, CFG}

class IntervalAnalysis(cfg: CFG) {
  def run(): MapDom[BasicBlock, Memory] = run(withNarrowing = true)

  def run(withNarrowing: Boolean): MapDom[BasicBlock, Memory] = {
    import IntervalAnalysis._
    val entry = Some(entryMemory(cfg))
    val analysis = new FlowSensitiveForwardAnalysis[State](cfg) {
      override def memoryFetcher(map: MapDom[BasicBlock, State], b: BasicBlock): Seq[State] =
        if (b.isEntry) List(entry) else super.memoryFetcher(map, b)
    }
    val states = analysis.computeFixedPoint(cfg.getEntry.toList, Option.when(withNarrowing)(stateNarrowing))
    states.foldLeft(MapDom.empty[BasicBlock, Memory]) {
      case (map, (bb, state)) => state.fold(map)(mem => map.update(bb -> mem))
    }
  }
}

object IntervalAnalysis {
  import IntervalInt.{arithOps, widening => intervalWidening}
  import SetAbstraction.boxedOps
  type Memory = MemDom[Interval, SetAbstraction[Any]]

  implicit val absTransfer: AbstractTransferable[Memory] =
    new StdSemantics[Interval, SetAbstraction[Any], Memory] {
      val arithOps: ArithmeticOps[Interval] = IntervalInt.arithOps
    }

  implicit val memDomOps: LatticeOps[Memory] =
    MemDom.ops[Interval, SetAbstraction[Any]]
  implicit val widening: Option[Widening[Memory]] = {
    implicit val NoWideningForSetAbstraction =
      Widening.NoWidening[SetAbstraction[Any]]
    Some(MemDom.widening[Interval, SetAbstraction[Any]])
  }

  // A reachable empty store can execute an assignment. An unreachable path cannot.
  private type State = Option[Memory]

  private def entryMemory(cfg: CFG): Memory = {
    val params = cfg.nodes.iterator.flatMap(BasicBlock.getMethodSig).nextOption().toList.flatMap(_.params)
    params.zipWithIndex.foldLeft(memDomOps.bottom) { case (mem, (ty, i)) =>
      mem.update(Param(i) -> (if (ty == IntegerType) AbsArith(IntervTop) else AbsTop))
    }
  }

  private implicit val stateOps: LatticeOps[State] = new LatticeOps[State] {
    val bottom: State = None
    def partialCompare(x: State, y: State): Double = (x, y) match {
      case (Some(a), Some(b)) => memDomOps.partialCompare(a, b)
      case (None, None) => 0
      case (None, _) => -1
      case _ => 1
    }
    def \/(x: State, y: State): State = (x, y) match {
      case (Some(a), Some(b)) => Some(memDomOps.\/(a, b))
      case _ => x.orElse(y)
    }
  }

  private implicit val stateWidening: Option[Widening[State]] =
    widening.map(w => (x, y) => (x, y) match {
      case (Some(a), Some(b)) => Some(w.<>(a, b))
      case _ => x.orElse(y)
    })

  private val narrowMemory = MemDom.narrowArithmetic[Interval, SetAbstraction[Any]](IntervalInt.narrowing)
  private val stateNarrowing: Narrowing[State] =
    (x, y) => for (old <- x; fresh <- y) yield narrowMemory.><(old, fresh)

  private implicit val stateTransfer: AbstractTransferable[State] = new AbstractTransferable[State] {
    override def transfer(input: State, stmt: CoreStmt): State = input.flatMap { mem =>
      stmt match {
        case Assume(CondBinExp(local: Local, op, IntegerConstant(k))) =>
          mem.get(local) match {
            case AbsArith(interval) => restrict(interval, op, k).map(i => mem.update(local -> AbsArith(i)))
            case _ => Some(mem)
          }
        case _ => Some(absTransfer.transfer(mem, stmt))
      }
    }
  }

  private def restrict(i: Interval, op: BinOp.CondOp, k: Int): Option[Interval] = {
    if (i == IntervBottom) return None
    val (lo, hi) = i match {
      case Interv(l, h) => (l, h)
      case _ => (IInfMinus, IInf)
    }
    val min = lo match { case IInt(v) => v; case _ => Int.MinValue }
    val max = hi match { case IInt(v) => v; case _ => Int.MaxValue }
    val c = k.toLong
    val (lower, upper) = op match {
      case BinOp.<  => (min.toLong, c - 1)
      case BinOp.<= => (min.toLong, c)
      case BinOp.>  => (c + 1, max.toLong)
      case BinOp.>= => (c, max.toLong)
      case BinOp.== => (c, c)
      case BinOp.!= if min == k => (c + 1, max.toLong)
      case BinOp.!= if max == k => (min.toLong, c - 1)
      case BinOp.!= => return Some(i)
    }
    if (lower.max(min.toLong) > upper.min(max.toLong)) None
    else Some(Interv.in(if (lower > min) IInt(lower.toInt) else lo,
                        if (upper < max) IInt(upper.toInt) else hi))
  }
}
