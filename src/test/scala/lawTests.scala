package edu.luc.cs.cs371.expressionsAlgebraic

import cats.implicits.*
import org.scalacheck.cats.implicits.*
import org.scalacheck.{Arbitrary, Gen}

/** Checks expression equality, rendering, and Cats functor and traverse laws. */
class lawTests extends munit.ScalaCheckSuite:

  import structures.*, ExprF.*, Expr.*

  // TODO check if Traverse can help with this
  // η = point, ∘ = map, ⊛ = apply2

  def genConstant(g: Gen[Int]) = g.map(Constant(_))
  def genUMinus[A](g: Gen[A]) = g.map(UMinus(_))
  def genPlus[A](g: Gen[A]) = (g, g).mapN(Plus(_, _))
  def genMinus[A](g: Gen[A]) = (g, g).mapN(Minus(_, _))
  def genTimes[A](g: Gen[A]) = (g, g).mapN(Times(_, _))
  def genDiv[A](g: Gen[A]) = (g, g).mapN(Div(_, _))
  def genMod[A](g: Gen[A]) = (g, g).mapN(Mod(_, _))

  given [A](using Arbitrary[A]): Arbitrary[ExprF[A]] = Arbitrary:
    val i = Arbitrary.arbInt.arbitrary
    val g = Arbitrary.arbitrary[A]
    Gen.oneOf(
      genConstant(i),
      genUMinus(g),
      genPlus(g),
      genMinus(g),
      genTimes(g),
      genDiv(g),
      genMod(g)
    )

  //  include(equal.laws[ExprF[Int]], "equalExprFInt.")
  //  include(equal.laws[ExprF[ExprF[Int]]], "equalExprF2Int.")
  //  include(equal.laws[ExprF[ExprF[ExprF[Int]]]], "equalExprF3Int.")

  // FIXME https://github.com/LoyolaChicagoCode/expressions-algebraic-scala/issues/15
  // include(equal.laws[Expr], "equalExpr.")

  private val functorLaws = cats.laws.discipline.FunctorTests[ExprF].functor[Int, Int, Int].all
  private val traverseLaws =
    cats.laws.discipline.TraverseTests[ExprF].traverse[Int, Int, Int, Int, Option, Option].all

  test("equals1"):
    assert((Constant(3): ExprF[Nothing]) == Constant(3))

  test("equals2"):
    assert(constant(3) == constant(3))

  test("equals3"):
    assert(uminus(constant(3)) == uminus(constant(3)))

  test("toString1"):
    assertEquals(UMinus(Constant(3)).toString, "UMinus(Constant(3))")

  test("toString2"):
    assertEquals(uminus(constant(3)).toString, "UMinus(Constant(3))")

  for (name, law) <- functorLaws.properties do property(name)(law)

  for (name, law) <- traverseLaws.properties do property(name)(law)

end lawTests
