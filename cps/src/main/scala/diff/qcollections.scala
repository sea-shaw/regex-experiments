package experiments.cps.diff

import experiments.cps.diff.tuple.{HConcat, HDiff, HNil, HNonEmpty, HOne}
import scala.quoted.{Expr}

object qcollections {
  sealed trait QChain[F <: HDiff] {
    final def toQList: QList[F[EmptyTuple]] = onto(QNil)
    def onto[T <: Tuple](qlist: QList[T]): QList[F[T]]
  }

  case object QEmpty extends QChain[HNil] {
    override def onto[T <: Tuple](qlist: QList[T]): QList[T] = qlist
  }

  sealed trait QNonEmpty[F <: HNonEmpty] extends QChain[F]

  case class QOne[A](expr: Expr[A]) extends QNonEmpty[HOne[A]] {
    override def onto[T <: Tuple](qlist: QList[T]): QList[A *: T] = QCons(expr, qlist)
  }

  case class QAppend[F <: HNonEmpty, G <: HNonEmpty](left: QNonEmpty[F], right: QNonEmpty[G]) extends QNonEmpty[HConcat[F, G]] {
    override def onto[T <: Tuple](qlist: QList[T]): QList[F[G[T]]] = {
      left.onto(right.onto(qlist))
    }
  }

  extension [F <: HDiff](left: QChain[F]) {
    def ++[G <: HDiff](right: QChain[G]): QChain[HConcat[F, G]] = left match {
      case QEmpty => right
      case left @ QOne(_) => right match {
        case QEmpty                => left
        case right @ QOne(_)       => QAppend(left, right)
        case right @ QAppend(_, _) => QAppend(left, right)
      }
      case left @ QAppend(_, _) => right match {
        case QEmpty                => left
        case right @ QOne(_)       => QAppend(left, right)
        case right @ QAppend(_, _) => QAppend(left, right)
      }
    }
  }

  sealed trait QList[T <: Tuple]
  case object QNil extends QList[EmptyTuple]
  case class QCons[A, T <: Tuple](head: Expr[A], tail: QList[T]) extends QList[A *: T]
}
