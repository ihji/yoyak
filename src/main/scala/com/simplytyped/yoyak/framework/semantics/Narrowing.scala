package com.simplytyped.yoyak.framework.semantics

trait Narrowing[D] {
  /** Requires y <= x. The result lies in [y, x] and repeated descending updates stabilize. */
  def ><(x: D, y: D): D
}
