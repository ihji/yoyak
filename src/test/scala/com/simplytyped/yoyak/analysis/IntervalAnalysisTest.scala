package com.simplytyped.yoyak.analysis

import com.simplytyped.yoyak.framework.domain.arith.Interval._
import com.simplytyped.yoyak.framework.domain.arith.{Interval, Interv}
import com.simplytyped.yoyak.framework.domain.mem.MemElems.AbsArith
import com.simplytyped.yoyak.il.CommonIL.Statement.Return
import com.simplytyped.yoyak.il.CommonIL.Value.Local
import com.simplytyped.yoyak.il.cfg.CFG
import com.simplytyped.yoyak.il.CommonIL.Program
import com.simplytyped.yoyak.il.PrettyPrinter
import com.simplytyped.yoyak.il.cfg.CommonILToCFG
import com.simplytyped.yoyak.parser.cil.{CommonILParser, CommonILTransform}
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class IntervalAnalysisTest extends AnyFunSuite with Matchers {
  private def cfgFor(body: String): CFG = {
    val parser = new CommonILParser
    val source = s"example { run(flag: int) { $body } }"
    val clazz = new CommonILTransform().transform(parser.parseAll(parser.clazz, source).get)
    val method = Program(Map(clazz.name -> clazz)).findByMethodName("run").head
    new CommonILToCFG().transform(method)
  }

  test("both branch values reach the join and feed the next assignment") {
    val cfg = cfgFor("""
      if (flag > 0) { x = 1; } else { x = 3; }
      y = x + 2;
      return y;
    """)
    val returns = cfg.nodes.filter(_.data.getStmts.exists(_.isInstanceOf[Return]))
    returns should have size 1
    val atReturn = new IntervalAnalysis(cfg).run().get(returns.head)
    atReturn.get(Local("x")) shouldBe AbsArith[Interval](Interv.in(IInt(1), IInt(3)))
    atReturn.get(Local("y")) shouldBe AbsArith[Interval](Interv.in(IInt(3), IInt(5)))
  }

  test("loop-head widening expands the growing bound and preserves a stable local") {
    val cfg = cfgFor("""
      x = 1;
      stable = 7;
      while (flag > 0) { x = 3; }
      return x;
    """)
    val heads = CFG.traverse.findLoopheads(cfg)
    heads should have size 1
    val atHead = new IntervalAnalysis(cfg).run(withNarrowing = false).get(heads.head)
    atHead.get(Local("x")) shouldBe AbsArith[Interval](Interv.in(IInt(1), IInf))
    atHead.get(Local("stable")) shouldBe AbsArith[Interval](Interv.of(7))
  }

  test("a guarded counter recovers its exact exit after widening") {
    val cfg = cfgFor("x = 0; while (x < 100) { x = x + 1; } return x;")
    val head = CFG.traverse.findLoopheads(cfg).head
    val exit = cfg.nodes.find(_.data.getStmts.exists(_.isInstanceOf[Return])).get
    val analysis = new IntervalAnalysis(cfg)
    val ascent = analysis.run(withNarrowing = false)
    val descent = analysis.run()
    ascent.get(head).get(Local("x")) shouldBe AbsArith(Interv.in(IInt(0), IInf))
    ascent.get(exit).get(Local("x")) shouldBe AbsArith(Interv.in(IInt(100), IInf))
    descent.get(head).get(Local("x")) shouldBe AbsArith(Interv.in(IInt(0), IInt(100)))
    descent.get(exit).get(Local("x")) shouldBe AbsArith(Interv.of(100))
  }

  test("narrowing refines a division after a widened counter and a mixed-sign join") {
    val cfg = cfgFor("""
      x = 1;
      while (x < 4) { x = x + 1; }
      if (flag > 0) { d = -2; } else { d = 2; }
      q = x / d;
      return q;
    """)
    val exit = cfg.nodes.find(_.data.getStmts.exists(_.isInstanceOf[Return])).get
    val analysis = new IntervalAnalysis(cfg)
    val ascent = analysis.run(withNarrowing = false).get(exit)
    val descent = analysis.run().get(exit)
    ascent.get(Local("q")) shouldBe AbsArith[Interval](
      Interv.in(IInfMinus, IInf)
    )
    descent.get(Local("x")) shouldBe AbsArith[Interval](Interv.of(4))
    descent.get(Local("q")) shouldBe AbsArith[Interval](Interv.in(IInt(-4), IInt(4)))
  }

  test("assignments on an infeasible branch cannot resurrect it") {
    val cfg = cfgFor("x = 1; if (x > 1) { x = 99; } else { x = 3; } return x;")
    val exit = cfg.nodes.find(_.data.getStmts.exists(_.isInstanceOf[Return])).get
    new IntervalAnalysis(cfg).run(withNarrowing = false).get(exit).get(Local("x")) shouldBe
      AbsArith(Interv.of(3))
  }

  test("an interior disequality retains both feasible ends of an interval") {
    val cfg = cfgFor("""
      if (flag > 0) { x = 0; } else { x = 2; }
      if (x != 1) { y = x; } else { y = 1; }
      return y;
    """)
    val exit = cfg.nodes.find(_.data.getStmts.exists(_.isInstanceOf[Return])).get
    val result = new IntervalAnalysis(cfg).run().get(exit)
    result.get(Local("y")) shouldBe AbsArith(Interv.in(IInt(0), IInt(2)))
  }

  test("initial input reaches the exit when a loop executes zero times") {
    val cfg = cfgFor("x = 101; while (x < 100) { x = x + 1; } return x;")
    val exit = cfg.nodes.find(_.data.getStmts.exists(_.isInstanceOf[Return])).get
    new IntervalAnalysis(cfg).run().get(exit).get(Local("x")) shouldBe AbsArith(Interv.of(101))
  }

  test("strict comparison at Int.MaxValue cannot wrap the lower bound") {
    val cfg = cfgFor("if (flag > 2147483647) { x = 1; } else { x = 2; } return x;")
    val exit = cfg.nodes.find(_.data.getStmts.exists(_.isInstanceOf[Return])).get
    new IntervalAnalysis(cfg).run().get(exit).get(Local("x")) shouldBe AbsArith(Interv.of(2))
  }

  test("a taken-edge assume at a join does not filter the fall-through assignment") {
    import com.simplytyped.yoyak.il.CommonIL.{Method, MethodSig}
    import com.simplytyped.yoyak.il.CommonIL.Statement.{Assign, If, Target}
    import com.simplytyped.yoyak.il.CommonIL.Value.{BinOp, CondBinExp, IntegerConstant}
    val x = Local("x")
    val ret = Return(Some(x))
    val branch = If(CondBinExp(x, BinOp.==, IntegerConstant(0)), new Target().setStmt(ret))
    val method = Method(MethodSig.dummy, List(
      Assign(x, IntegerConstant(1)), branch, Assign(x, IntegerConstant(2)), ret
    ))
    val cfg = new CommonILToCFG().transform(method)
    val exit = cfg.nodes.find(_.data.getStmts.contains(ret)).get
    new IntervalAnalysis(cfg).run().get(exit).get(x) shouldBe AbsArith(Interv.of(2))
  }

  test("simple test") {
    val parser = new CommonILParser
    val result = parser.parseAll(parser.clazz, IntervalAnalysisTest.inputPgm)
    if (!result.successful) println(result)
    val clazz = new CommonILTransform().transform(result.get)
    val pgm   = Program(Map(clazz.name -> clazz))
    val mtd   = pgm.findByMethodName("bar").head
    val cfg   = new CommonILToCFG().transform(mtd)
    //println(new PrettyPrinter().toDot(cfg))
    println(new PrettyPrinter().toString(mtd))

    val result2 = new IntervalAnalysis(cfg).run()

    println(result2)

    pgm.findByMethodName("bar").nonEmpty should be(true)
  }
}

object IntervalAnalysisTest {
  val inputPgm =
    """
      | testclass {
      |   foo(x: int, y: string) {
      |     a = x;
      |     b = y;
      |     bar(b);
      |     return b;
      |   }
      |   bar(a: string) {
      |     x = 0;
      |     y = 1;
      |     while (x < 100) {
      |       x = x + 1;
      |     }
      |     if(y > 0) {
      |       y = 10;
      |       return 1;
      |     } else {
      |       y = -10;
      |       return 0;
      |     }
      |   }
      | }
    """.stripMargin
}
