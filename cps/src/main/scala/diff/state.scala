package experiments.cps.diff

import experiments.cps.diff.tape.{^:, Op, TList, TNil}
import experiments.cps.diff.tuple.{HDiff, HOne}

object state {
  sealed trait State[T <: TList, R <: HDiff]
  case class Accept[R <: HDiff]() extends State[R ^: TNil, R]
  case class Item[T <: TList, R <: HDiff](c: Char, next: State[T, R]) extends State[T, R]
  case class Begin[T <: TList, R <: HDiff](n: Int, next: State[HOne[String] ^: T, R]) extends State[T, R]
  case class End[T <: TList, R <: HDiff](n: Int, next: State[T, R]) extends State[T, R]
  case class Split[T <: TList, R <: HDiff](left: State[T, R], right: State[T, R]) extends State[T, R]
  case class Output[Ins <: TList, Outs <: TList, R <: HDiff](op: Op[Ins, Outs], next: State[Outs, R]) extends State[Ins, R]
  case class Eof[T <: TList, R <: HDiff](next: State[T, R]) extends State[T, R]
}
