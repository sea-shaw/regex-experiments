package experiments.cps.diff

import experiments.cps.diff.tuple.{HConcat, HCons, HDiff, HNil, HOne, Tidy}

object ast {
  sealed trait Reg[F <: HDiff]
  case class Lit(c: Char) extends Reg[HNil]
  case class Cat[F <: HDiff, G <: HDiff](left: Reg[F], right: Reg[G]) extends Reg[HConcat[F, G]]
  case class Cap[F <: HDiff](reg: Reg[F]) extends Reg[HCons[String, F]]
  case class Alt[F <: HDiff, G <: HDiff](left: Reg[F], right: Reg[G]) extends Reg[HOne[Either[Tidy[F[EmptyTuple]], Tidy[G[EmptyTuple]]]]]
}
