package h8io.reflect

import h8io.reflect.internal.Repr

/** A type known at runtime. Summoned by an implicit macro: `Type[List[Int]]`.
  *
  * `<:<` and `=:=` answer exactly what the compiler proves on the Scala version in use, that is, whether
  * `implicitly[A <:< B]` (or `=:=`) would compile. `equals` is `=:=`, with a `hashCode` to match.
  */
final class Type[T] private[reflect] (private[reflect] val repr: Repr) {
  def <:<(that: Type[?]): Boolean = repr <:< that.repr
  def =:=(that: Type[?]): Boolean = repr =:= that.repr

  /** `=:=`, whatever call site or `Kind` built either side, so that a `Type` can be a key. */
  override def equals(that: Any): Boolean =
    that match {
      case that: Type[?] => repr == that.repr
      case _ => false
    }

  override def hashCode: Int = repr.hashCode

  override def toString: String = repr.toString
}

object Type extends TypeMacros {
  def apply[T](implicit t: Type[T]): Type[T] = t
}
