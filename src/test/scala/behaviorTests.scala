package edu.luc.cs.cs371.expressionsAlgebraic

import higherkindness.droste.*

/** Checks evaluation, expression size and height, and type-safe equality. */
class behaviorTests extends munit.ScalaCheckSuite:

  import behaviors.*
  import structures.ExprF.{Constant, UMinus}

  val ev = scheme.cata(evaluate)

  val si = scheme.cata(size)

  val he = scheme.cata(height)

  val en = scheme.cata(evaluateNat)

  val one = UMinus(Constant(1))
  val two = UMinus(Constant(2))

  test("evaluate1"):
    assertEquals(ev(fixtures.complex1), -1)

  test("evaluate2"):
    assertEquals(ev(fixtures.complex2), 0)

  test("size1"):
    assertEquals(si(fixtures.complex1), 9)

  test("size2"):
    assertEquals(si(fixtures.complex2), 10)

  test("height1"):
    assertEquals(he(fixtures.complex1), 4)

  test("height2"):
    assertEquals(he(fixtures.complex2), 5)

  test("evaluateNat1"):
    assertEquals(en(fixtures.simple1), Some(3))

  test("evaluateNat2"):
    assertEquals(en(fixtures.simple2), Some(1))

  test("evaluateNat3"):
    assertEquals(en(fixtures.complex1), None)

  test("evaluateNat4"):
    assertEquals(en(fixtures.complex2), None)

  test("safeEq1"):
    assert(one == one)

  test("safeEq2"):
    assert(one != two)

  test("unsafeEq1"):
    assert(one == one)

  test("unsafeEq2"):
    assert(one != two)

end behaviorTests
