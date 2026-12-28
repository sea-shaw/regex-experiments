package experiments.cps.diff

object tuple {
  type Tidy[T <: Tuple] = T match {
    case EmptyTuple    => Unit
    case NonEmptyTuple => TidyNonEmpty[T]
  }

  type TidyNonEmpty[T <: NonEmptyTuple] = T match {
    case Tuple1[a] => a
    case _         => T
  }

  type HDiff[_ <: Tuple] = Tuple
  type HNil[T <: Tuple] = T
  type HNonEmpty[_ <: Tuple] = NonEmptyTuple
  type HCons[A, F[_ <: Tuple] <: Tuple] = [T <: Tuple] =>> A *: F[T]
  type HConcat[F[_ <: Tuple] <: Tuple, G[_ <: Tuple] <: Tuple] = [T <: Tuple] =>> F[G[T]]
  type HOne[A] = [T <: Tuple] =>> A *: T
}
