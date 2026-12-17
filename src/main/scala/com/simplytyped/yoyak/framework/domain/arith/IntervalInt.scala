package com.simplytyped.yoyak.framework.domain.arith

import com.simplytyped.yoyak.framework.domain.arith.Interval._
import com.simplytyped.yoyak.framework.domain.ArithmeticOps
import com.simplytyped.yoyak.framework.semantics.{Narrowing, Widening}
import com.simplytyped.yoyak.il.CommonIL.Value.{IntegerConstant, Constant}

import scala.util.Sorting

object IntervalInt {
  implicit val arithOps: ArithmeticOps[Interval] { type Concrete = Int } =
    new ArithmeticOps[Interval] {
      type Concrete = Int
      private type Bounds = (IntWithInfMinus, IntWithInf)

      private def bounds(i: Interval): Option[Bounds] = i match {
        case IntervBottom      => None
        case IntervTop         => Some((IInfMinus, IInf))
        case Interv(lo, hi)    => Some((lo, hi))
      }

      // Infinities represent unknown Int bounds, not values outside the JVM Int range.
      private def machineBound(bound: IntWithInfs): Long = bound match {
        case IInfMinus => Int.MinValue.toLong
        case IInf      => Int.MaxValue.toLong
        case IInt(v)   => v.toLong
      }

      private def binary(lhs: Interval, rhs: Interval)(
          op: (Bounds, Bounds) => Interval
      ): Interval =
        (bounds(lhs), bounds(rhs)) match {
          case (Some(left), Some(right)) => op(left, right)
          case _                         => IntervBottom
        }

      // Long accommodates the mathematical result of any two Int operands.
      // For division, the caller must first restrict the divisor to one nonzero sign.
      // If a non-singleton operation may wrap, keep both extremes by returning Top
      // instead of treating wrapped corner values as mathematical extrema.
      private def checked(left: Bounds, right: Bounds)(
          op: (Long, Long) => Long
      )(normal: => Interval): Interval = {
        val a = machineBound(left._1)
        val b = machineBound(left._2)
        val c = machineBound(right._1)
        val d = machineBound(right._2)
        val results = Array(op(a, c), op(a, d), op(b, c), op(b, d))
        if (a == b && c == d) Interv.of(results.head.toInt)
        else if (results.exists(v => v < Int.MinValue || v > Int.MaxValue))
          IntervTop
        else normal
      }

      private def hull(values: Array[IntWithInfs]): Interval = {
        Sorting.quickSort(values)
        Interv.in(
          values.head.asInstanceOf[IntWithInfMinus],
          values.last.asInstanceOf[IntWithInf]
        )
      }

      override def +(lhs: Interval, rhs: Interval): Interval =
        binary(lhs, rhs) { (left, right) =>
          checked(left, right)(_ + _) {
            val (lb1, ub1) = left
            val (lb2, ub2) = right
            val newlb = (lb1, lb2) match {
              case (IInfMinus, _)       => IInfMinus
              case (_, IInfMinus)       => IInfMinus
              case (IInt(v1), IInt(v2)) => IInt(v1 + v2)
            }
            val newub = (ub1, ub2) match {
              case (IInf, _)            => IInf
              case (_, IInf)            => IInf
              case (IInt(v1), IInt(v2)) => IInt(v1 + v2)
            }
            Interv.in(newlb, newub)
          }
        }

      override def /(lhs: Interval, rhs: Interval): Interval = {
        // The divisor endpoints passed here are never zero.
        def divBound(a: IntWithInfs, b: IntWithInfs): IntWithInfs =
          (a, b) match {
            case (IInf, IInf)           => IInf
            case (IInf, IInfMinus)      => IInfMinus
            case (IInf, IInt(v))        => if (v > 0) IInf else IInfMinus
            case (IInfMinus, IInf)      => IInfMinus
            case (IInfMinus, IInfMinus) => IInf
            case (IInfMinus, IInt(v))   => if (v > 0) IInfMinus else IInf
            case (IInt(_), IInf)        => IInt(0)
            case (IInt(_), IInfMinus)   => IInt(0)
            case (IInt(v1), IInt(v2))    => IInt(v1 / v2)
          }

        def divide(left: Bounds, right: Bounds): Interval =
          checked(left, right)(_ / _) {
            val (lb1, ub1) = left
            val (lb2, ub2) = right
            hull(Array(
              divBound(lb1, lb2),
              divBound(lb1, ub2),
              divBound(ub1, lb2),
              divBound(ub1, ub2)
            ))
          }

        // Division is monotone in each operand on a fixed-sign divisor interval.
        // Exclude zero (no normal result) and retain the nearest divisors -1 and 1.
        binary(lhs, rhs) { (left, right) =>
          val (lo, hi) = right
          val negative =
            if (lo <= IInt(-1)) {
              val upper = hi match {
                case IInt(v) if v < 0 => IInt(v)
                case _                => IInt(-1)
              }
              divide(left, (lo, upper))
            } else IntervBottom
          val positive =
            if (hi >= IInt(1)) {
              val lower = lo match {
                case IInt(v) if v > 0 => IInt(v)
                case _                => IInt(1)
              }
              divide(left, (lower, hi))
            } else IntervBottom
          \/(negative, positive)
        }
      }

      override def lift(const: Constant): Interval = {
        const match {
          case IntegerConstant(v) => Interv.of(v)
          case _                  => IntervBottom // hmm...
        }
      }

      override def -(lhs: Interval, rhs: Interval): Interval =
        binary(lhs, rhs) { (left, right) =>
          checked(left, right)(_ - _) {
            val (lb1, ub1) = left
            val (lb2, ub2) = right
            val newlb = (lb1, ub2) match {
              case (IInfMinus, _)       => IInfMinus
              case (_, IInf)            => IInfMinus
              case (IInt(v1), IInt(v2)) => IInt(v1 - v2)
            }
            val newub = (ub1, lb2) match {
              case (IInf, _)            => IInf
              case (_, IInfMinus)       => IInf
              case (IInt(v1), IInt(v2)) => IInt(v1 - v2)
            }
            Interv.in(newlb, newub)
          }
        }

      override def *(lhs: Interval, rhs: Interval): Interval = {
        def multBound(a: IntWithInfs, b: IntWithInfs): IntWithInfs =
          (a, b) match {
            case (IInf, IInf)      => IInf
            case (IInf, IInfMinus) => IInfMinus
            case (IInf, IInt(v)) =>
              if (v > 0) IInf else if (v == 0) IInt(0) else IInfMinus
            case (IInfMinus, IInf)      => multBound(b, a)
            case (IInfMinus, IInfMinus) => IInf
            case (IInfMinus, IInt(v)) =>
              if (v > 0) IInfMinus else if (v == 0) IInt(0) else IInf
            case (IInt(_), IInf)      => multBound(b, a)
            case (IInt(_), IInfMinus) => multBound(b, a)
            case (IInt(v1), IInt(v2)) => IInt(v1 * v2)
          }

        binary(lhs, rhs) { (left, right) =>
          checked(left, right)(_ * _) {
            val (lb1, ub1) = left
            val (lb2, ub2) = right
            hull(Array(
              multBound(lb1, lb2),
              multBound(lb1, ub2),
              multBound(ub1, lb2),
              multBound(ub1, ub2)
            ))
          }
        }
      }

      override def unlift(abs: Interval): Option[Set[Int]] = {
        abs match {
          case IntervBottom               => Some(Set.empty)
          case Interv(IInt(v1), IInt(v2)) => Some((v1 to v2).toSet)
          case _ =>
            None // impossible to concretize infinite sets. better ideas?
        }
      }

      override def isTop(v: Interval): Boolean = { v == IntervTop }

      override def bottom: Interval = IntervBottom

      override def \/(lhs: Interval, rhs: Interval): Interval =
        (lhs, rhs) match {
          case (IntervTop, _)    => IntervTop
          case (_, IntervTop)    => IntervTop
          case (IntervBottom, x) => x
          case (x, IntervBottom) => x
          case (Interv(lb1, ub1), Interv(lb2, ub2)) =>
            val newLb = (lb1, lb2) match {
              case (IInfMinus, _)       => IInfMinus
              case (_, IInfMinus)       => IInfMinus
              case (IInt(v1), IInt(v2)) => IInt(Math.min(v1, v2))
            }
            val newUb = (ub1, ub2) match {
              case (IInf, _)            => IInf
              case (_, IInf)            => IInf
              case (IInt(v1), IInt(v2)) => IInt(Math.max(v1, v2))
            }
            Interv.in(newLb, newUb)
        }

      override def partialCompare(lhs: Interval, rhs: Interval): Double =
        (lhs, rhs) match {
          case (IntervTop, IntervTop)       => 0.0
          case (_, IntervTop)               => -1.0
          case (IntervTop, _)               => 1.0
          case (IntervBottom, IntervBottom) => 0.0
          case (IntervBottom, _)            => -1.0
          case (_, IntervBottom)            => 1.0
          case (Interv(lb1, ub1), Interv(lb2, ub2)) =>
            val lbOrder = (lb1, lb2) match {
              case (IInfMinus, IInfMinus) => 0
              case (IInfMinus, _)         => -1
              case (_, IInfMinus)         => 1
              case (IInt(v1), IInt(v2))   => v1 compare v2
            }
            val ubOrder = (ub1, ub2) match {
              case (IInf, IInf)         => 0
              case (IInf, _)            => 1
              case (_, IInf)            => -1
              case (IInt(v1), IInt(v2)) => v1 compare v2
            }
            (lbOrder, ubOrder) match {
              case (x, y) if x == 0 && y == 0 => 0.0
              case (x, y) if x >= 0 && y <= 0 => -1.0
              case (x, y) if x <= 0 && y >= 0 => 1.0
              case _                          => Double.NaN
            }
        }
    }
  // The descending solver supplies candidate <= previous.
  val narrowing: Narrowing[Interval] = (previous, candidate) =>
    (previous, candidate) match {
      case (_, IntervBottom) => IntervBottom
      case (IntervTop, next) => next
      case (Interv(lo, hi), Interv(nextLo, nextHi)) =>
        Interv.in(if (lo == IInfMinus) nextLo else lo, if (hi == IInf) nextHi else hi)
      case _ => previous
    }

  implicit val widening: Widening[Interval] = new Widening[Interval] {
    override def <>(x: Interval, y: Interval): Interval = {
      (x, y) match {
        case (IntervTop, _)    => IntervTop
        case (_, IntervTop)    => IntervTop
        case (IntervBottom, x) => x
        case (_, IntervBottom) => IntervBottom
        case (Interv(lb1, ub1), Interv(lb2, ub2)) =>
          val newLb = (lb1, lb2) match {
            case (IInt(v1), IInt(v2)) if v1 <= v2 => IInt(v1)
            case _                                => IInfMinus
          }
          val newUb = (ub1, ub2) match {
            case (IInt(v1), IInt(v2)) if v2 <= v1 => IInt(v1)
            case _                                => IInf
          }
          Interv.in(newLb, newUb)
      }
    }
  }
}
