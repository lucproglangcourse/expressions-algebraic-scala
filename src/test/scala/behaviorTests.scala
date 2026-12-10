package edu.luc.cs.cs371.expressionsAlgebraic

import higherkindness.droste.*
import org.scalacheck.{Prop, Properties}

object behaviorTests extends Properties("behaviorTests"):

  import behaviors.*
  import structures.ExprF.{ Constant, UMinus }

  val ev = scheme.cata(evaluate)
  val _ = property("evaluate1") = Prop { ev(fixtures.complex1) == -1 }
  val _ = property("evaluate2") = Prop { ev(fixtures.complex2) == 0 }

  val si = scheme.cata(size)
  val _ = property("size1") = Prop { si(fixtures.complex1) == 9 }
  val _ = property("size2") = Prop { si(fixtures.complex2) == 10 }

  val he = scheme.cata(height)
  val _ = property("height1") = Prop { he(fixtures.complex1) == 4 }
  val _ = property("height2") = Prop { he(fixtures.complex2) == 5 }

  val en = scheme.cata(evaluateNat)
  val _ = property("evaluateNat1") = Prop { en(fixtures.simple1) == Some(3) }
  val _ = property("evaluateNat2") = Prop { en(fixtures.simple2) == Some(1) }
  val _ = property("evaluateNat3") = Prop { en(fixtures.complex1) == None }
  val _ = property("evaluateNat4") = Prop { en(fixtures.complex2) == None }

  val one = UMinus(Constant(1))
  val two = UMinus(Constant(2))
  val _ = property("safeEq1") = Prop { one == one }
  val _ = property("safeEq2") = Prop { one != two }
  val _ = property("unsafeEq1") = Prop { one == one }
  val _ = property("unsafeEq2") = Prop { one != two }

end behaviorTests
