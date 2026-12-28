package experiments.cps.diff

import experiments.cps.diff.tuple.HDiff
import experiments.cps.diff.qcollections.QChain
import scala.quoted.Quotes

object tape {
  sealed trait TList
  sealed trait TNil extends TList
  sealed trait TCons[F <: HDiff, T <: TList] extends TList
  infix type ^: = TCons

  sealed trait Tape[T <: TList] {
    def toStack(using Quotes): Stack[T]
  }

  case object Empty extends Tape[TNil] {
    override def toStack(using Quotes): Stack[TNil] = SNil
  }

  case class Cell[Ins <: TList, Outs <: TList](op: Op[Ins, Outs], tape: Tape[Ins]) extends Tape[Outs] {
    override def toStack(using Quotes): Stack[Outs] = op.toStack(tape)
  }

  sealed trait Op[Ins <: TList, Outs <: TList] {
    def toStack(tape: Tape[Ins])(using Quotes): Stack[Outs]
  }

  case class Push[F <: HDiff, T <: TList](item: QChain[F]) extends Op[T, F ^: T] {
    override def toStack(tape: Tape[T])(using Quotes): Stack[TCons[F, T]] = {
      SCons(item, tape.toStack)
    }
  }

  case class Apply[F <: HDiff, G <: HDiff, T <: TList](apply: QChain[F] => Quotes ?=> QChain[G]) extends Op[F ^: T, G ^: T] {
    override def toStack(tape: Tape[TCons[F, T]])(using Quotes): Stack[TCons[G, T]] = {
      tape.toStack match {
        case SCons(head, tail) => SCons(apply(head), tail)
      }
    }
  }

  case class Reduce[F <: HDiff, G <: HDiff, H <: HDiff, T <: TList](reduce: (QChain[F], QChain[G]) => Quotes ?=> QChain[H]) extends Op[F ^: G ^: T, H ^: T] {
    override def toStack(tape: Tape[TCons[F, TCons[G, T]]])(using Quotes): Stack[TCons[H, T]] = {
      tape.toStack match {
        case SCons(x, SCons(y, tail)) => SCons(reduce(x, y), tail)
      }
    }
  }

  sealed trait Stack[T <: TList]
  case object SNil extends Stack[TNil]
  case class SCons[F <: HDiff, T <: TList](head: QChain[F], tail: Stack[T]) extends Stack[F ^: T]
}
