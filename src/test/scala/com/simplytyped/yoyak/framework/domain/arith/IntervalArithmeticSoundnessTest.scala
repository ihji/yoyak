package com.simplytyped.yoyak.framework.domain.arith

import com.simplytyped.yoyak.framework.domain.arith.Interval._
import com.simplytyped.yoyak.framework.domain.arith.IntervalInt.arithOps
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class IntervalArithmeticSoundnessTest extends AnyFunSuite with Matchers {
  private case class Operation(
      name: String,
      abstractOp: (Interval, Interval) => Interval,
      concreteOp: (Int, Int) => Int
  ) {
    def concrete(xs: Seq[Int], ys: Seq[Int]): Seq[Int] =
      for {
        x <- xs
        y <- ys
        if name != "/" || y != 0
      } yield concreteOp(x, y)
  }

  private val operations = Seq(
    Operation("+", arithOps.+, (x, y) => x + y),
    Operation("-", arithOps.-, (x, y) => x - y),
    Operation("*", arithOps.*, (x, y) => x * y),
    Operation("/", arithOps./, (x, y) => x / y)
  )

  private def interval(lo: Int, hi: Int): Interval =
    Interv.in(IInt(lo), IInt(hi))

  // Independent of the domain ordering and unlift (which can allocate huge sets).
  private def contains(i: Interval, v: Int): Boolean = i match {
    case IntervBottom => false
    case IntervTop    => true
    case Interv(lo, hi) =>
      val lowerOk = lo match {
        case IInfMinus => true
        case IInt(n)   => n <= v
      }
      val upperOk = hi match {
        case IInf    => true
        case IInt(n) => v <= n
      }
      lowerOk && upperOk
  }

  private def concreteHull(values: Seq[Int]): Interval =
    if (values.isEmpty) IntervBottom
    else interval(values.min, values.max)

  private def subintervals(values: Seq[Int]): Seq[(Interval, Seq[Int])] =
    for {
      lo <- values.indices
      hi <- lo until values.size
    } yield (interval(values(lo), values(hi)), values.slice(lo, hi + 1))

  private val small = subintervals(-5 to 5)

  operations.foreach { op =>
    test(s"${op.name} computes the exact hull of every pair of small finite intervals") {
      for ((left, xs) <- small; (right, ys) <- small) {
        val expected = concreteHull(op.concrete(xs, ys))
        withClue(s"$left ${op.name} $right: ") {
          op.abstractOp(left, right) shouldBe expected
        }
      }
    }
  }

  test("division includes nearest nonzero divisors across zero and at unbounded endpoints") {
    val ten = Interv.of(10)
    arithOps./(ten, interval(-2, 2)) shouldBe interval(-10, 10)
    arithOps./(ten, interval(0, 2)) shouldBe interval(5, 10)
    arithOps./(ten, interval(-2, 0)) shouldBe interval(-10, -5)
    arithOps./(ten, Interv.in(IInt(0), IInf)) shouldBe interval(0, 10)
    arithOps./(ten, Interv.in(IInfMinus, IInt(0))) shouldBe interval(-10, 0)
    arithOps./(ten, IntervTop) shouldBe interval(-10, 10)
    arithOps./(Interv.of(0), IntervTop) shouldBe Interv.of(0)
    arithOps./(IntervTop, Interv.of(0)) shouldBe IntervBottom
  }

  private val extremes = Seq(
    Int.MinValue,
    Int.MinValue + 1,
    Int.MinValue + 2,
    -46342,
    -46341,
    -46340,
    -2,
    -1,
    0,
    1,
    2,
    46340,
    46341,
    46342,
    Int.MaxValue - 2,
    Int.MaxValue - 1,
    Int.MaxValue
  )

  test("all operations include concrete JVM Int results near overflow boundaries") {
    val ranges = Seq(
      Int.MinValue to (Int.MinValue + 2),
      -46342 to -46340,
      -2 to 2,
      46340 to 46342,
      (Int.MaxValue - 2) to Int.MaxValue
    ).flatMap(subintervals)

    for (op <- operations; (left, xs) <- ranges; (right, ys) <- ranges) {
      val result = op.abstractOp(left, right)
      val values = op.concrete(xs, ys)
      withClue(s"$left ${op.name} $right -> $result: ") {
        assert(values.forall(v => contains(result, v)))
        if (values.isEmpty) result shouldBe IntervBottom
        else if (xs.size == 1 && ys.size == 1) result shouldBe concreteHull(values)
      }
    }
  }

  test("overflow crossing a wrap boundary cannot be represented by wrapped endpoints") {
    arithOps.+(interval(Int.MaxValue - 1, Int.MaxValue), Interv.of(1)) shouldBe IntervTop
    arithOps.-(interval(Int.MinValue, Int.MinValue + 1), Interv.of(1)) shouldBe IntervTop
    arithOps.*(interval(46340, 46341), Interv.of(46341)) shouldBe IntervTop
    arithOps./(interval(Int.MinValue, Int.MinValue + 1), Interv.of(-1)) shouldBe IntervTop
  }

  test("finite endpoint comparisons do not wrap when sorted across the Int range") {
    for (a <- extremes; b <- extremes) {
      math.signum(IInt(a).compare(IInt(b))) shouldBe math.signum(java.lang.Integer.compare(a, b))
    }
    // No arithmetic overflow, but the difference between these products exceeds Int.MaxValue.
    arithOps.*(interval(Int.MinValue, Int.MaxValue), Interv.of(1)) shouldBe
      interval(Int.MinValue, Int.MaxValue)
  }

  private val samples: Seq[Interval] = Seq(
    IntervBottom,
    IntervTop,
    Interv.of(Int.MinValue),
    Interv.of(Int.MaxValue),
    Interv.of(-1),
    Interv.of(0),
    Interv.of(1),
    interval(Int.MinValue, Int.MaxValue),
    interval(Int.MinValue, Int.MinValue + 1),
    interval(Int.MaxValue - 1, Int.MaxValue),
    interval(-2, 2),
    interval(-2, -1),
    interval(1, 2),
    Interv.in(IInfMinus, IInt(-1)),
    Interv.in(IInfMinus, IInt(2)),
    Interv.in(IInfMinus, IInt(Int.MinValue)),
    Interv.in(IInt(0), IInf),
    Interv.in(IInt(1), IInf),
    Interv.in(IInt(Int.MaxValue), IInf)
  )

  test("unbounded operands include sampled concrete results, including machine extrema") {
    for (op <- operations; left <- samples; right <- samples) {
      val xs = extremes.filter(contains(left, _))
      val ys = extremes.filter(contains(right, _))
      val result = op.abstractOp(left, right)
      withClue(s"$left ${op.name} $right -> $result: ") {
        assert(op.concrete(xs, ys).forall(v => contains(result, v)))
        if (left == IntervBottom || right == IntervBottom)
          result shouldBe IntervBottom
      }
    }
    arithOps.*(Interv.of(0), IntervTop) shouldBe Interv.of(0)
    arithOps.*(IntervTop, Interv.of(0)) shouldBe Interv.of(0)
  }

  test("arithmetic is monotone under interval refinement, including overflow and infinities") {
    val ordered = for {
      smaller <- samples
      larger <- samples
      if arithOps.lteqv(smaller, larger)
    } yield (smaller, larger)

    for (op <- operations; (a, aa) <- ordered; (b, bb) <- ordered) {
      val smallResult = op.abstractOp(a, b)
      val largeResult = op.abstractOp(aa, bb)
      withClue(s"${op.name}: ($a, $b) <= ($aa, $bb), got $smallResult and $largeResult: ") {
        arithOps.lteqv(smallResult, largeResult) shouldBe true
      }
    }
  }
}
