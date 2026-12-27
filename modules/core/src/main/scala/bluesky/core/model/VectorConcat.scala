package bluesky.core.model

import scala.collection.immutable.VectorBuilder

/** Allocation-lean multi-vector concatenation utilities.
  *
  * Provides specialized fixed-arity `concat` overloads for 2 through 8 vectors (avoiding varargs `Seq` allocation).
  * Each input vector is tested for emptiness at most once: 0 or 1 non-empty vectors return immediately with zero
  * allocation, 2 non-empty vectors delegate directly to `concat(a, b)` (`Vector.appendedAll`), and 3 or more build
  * the result in a single `VectorBuilder` pass.
  */
object VectorConcat:
  def concat[A](v1: Vector[A], v2: Vector[A]): Vector[A] =
    v1.appendedAll(v2)
  end concat

  def concat[A](v1: Vector[A], v2: Vector[A], v3: Vector[A]): Vector[A] =
    if v1.isEmpty then concat(v2, v3)
    else concat1(v1, v2, v3)
  end concat

  def concat[A](v1: Vector[A], v2: Vector[A], v3: Vector[A], v4: Vector[A]): Vector[A] =
    if v1.isEmpty then concat(v2, v3, v4)
    else concat1(v1, v2, v3, v4)
  end concat

  def concat[A](v1: Vector[A], v2: Vector[A], v3: Vector[A], v4: Vector[A], v5: Vector[A]): Vector[A] =
    if v1.isEmpty then concat(v2, v3, v4, v5)
    else concat1(v1, v2, v3, v4, v5)
  end concat

  def concat[A](
    v1: Vector[A],
    v2: Vector[A],
    v3: Vector[A],
    v4: Vector[A],
    v5: Vector[A],
    v6: Vector[A],
  ): Vector[A] =
    if v1.isEmpty then concat(v2, v3, v4, v5, v6)
    else concat1(v1, v2, v3, v4, v5, v6)
  end concat

  def concat[A](
    v1: Vector[A],
    v2: Vector[A],
    v3: Vector[A],
    v4: Vector[A],
    v5: Vector[A],
    v6: Vector[A],
    v7: Vector[A],
  ): Vector[A] =
    if v1.isEmpty then concat(v2, v3, v4, v5, v6, v7)
    else concat1(v1, v2, v3, v4, v5, v6, v7)
  end concat

  def concat[A](
    v1: Vector[A],
    v2: Vector[A],
    v3: Vector[A],
    v4: Vector[A],
    v5: Vector[A],
    v6: Vector[A],
    v7: Vector[A],
    v8: Vector[A],
  ): Vector[A] =
    if v1.isEmpty then concat(v2, v3, v4, v5, v6, v7, v8)
    else concat1(v1, v2, v3, v4, v5, v6, v7, v8)
  end concat

  private def concat1[A](a: Vector[A], v2: Vector[A], v3: Vector[A]): Vector[A] =
    if v2.isEmpty then concat(a, v3)
    else concat2(a, v2, v3)
  end concat1

  private def concat1[A](a: Vector[A], v2: Vector[A], v3: Vector[A], v4: Vector[A]): Vector[A] =
    if v2.isEmpty then concat1(a, v3, v4)
    else concat2(a, v2, v3, v4)
  end concat1

  private def concat1[A](a: Vector[A], v2: Vector[A], v3: Vector[A], v4: Vector[A], v5: Vector[A]): Vector[A] =
    if v2.isEmpty then concat1(a, v3, v4, v5)
    else concat2(a, v2, v3, v4, v5)
  end concat1

  private def concat1[A](
    a: Vector[A],
    v2: Vector[A],
    v3: Vector[A],
    v4: Vector[A],
    v5: Vector[A],
    v6: Vector[A],
  ): Vector[A] =
    if v2.isEmpty then concat1(a, v3, v4, v5, v6)
    else concat2(a, v2, v3, v4, v5, v6)
  end concat1

  private def concat1[A](
    a: Vector[A],
    v2: Vector[A],
    v3: Vector[A],
    v4: Vector[A],
    v5: Vector[A],
    v6: Vector[A],
    v7: Vector[A],
  ): Vector[A] =
    if v2.isEmpty then concat1(a, v3, v4, v5, v6, v7)
    else concat2(a, v2, v3, v4, v5, v6, v7)
  end concat1

  private def concat1[A](
    a: Vector[A],
    v2: Vector[A],
    v3: Vector[A],
    v4: Vector[A],
    v5: Vector[A],
    v6: Vector[A],
    v7: Vector[A],
    v8: Vector[A],
  ): Vector[A] =
    if v2.isEmpty then concat1(a, v3, v4, v5, v6, v7, v8)
    else concat2(a, v2, v3, v4, v5, v6, v7, v8)
  end concat1

  private def concat2[A](a: Vector[A], b: Vector[A], v3: Vector[A]): Vector[A] =
    if v3.isEmpty then concat(a, b)
    else
      val builder: VectorBuilder[A] = VectorBuilder[A]()
      builder.addAll(a)
      builder.addAll(b)
      builder.addAll(v3)
      builder.result()
  end concat2

  private def concat2[A](a: Vector[A], b: Vector[A], v3: Vector[A], v4: Vector[A]): Vector[A] =
    if v3.isEmpty then concat2(a, b, v4)
    else
      val builder: VectorBuilder[A] = VectorBuilder[A]()
      builder.addAll(a)
      builder.addAll(b)
      builder.addAll(v3)
      if v4.nonEmpty then builder.addAll(v4)
      builder.result()
  end concat2

  private def concat2[A](a: Vector[A], b: Vector[A], v3: Vector[A], v4: Vector[A], v5: Vector[A]): Vector[A] =
    if v3.isEmpty then concat2(a, b, v4, v5)
    else
      val builder: VectorBuilder[A] = VectorBuilder[A]()
      builder.addAll(a)
      builder.addAll(b)
      builder.addAll(v3)
      if v4.nonEmpty then builder.addAll(v4)
      if v5.nonEmpty then builder.addAll(v5)
      builder.result()
  end concat2

  private def concat2[A](
    a: Vector[A],
    b: Vector[A],
    v3: Vector[A],
    v4: Vector[A],
    v5: Vector[A],
    v6: Vector[A],
  ): Vector[A] =
    if v3.isEmpty then concat2(a, b, v4, v5, v6)
    else
      val builder: VectorBuilder[A] = VectorBuilder[A]()
      builder.addAll(a)
      builder.addAll(b)
      builder.addAll(v3)
      if v4.nonEmpty then builder.addAll(v4)
      if v5.nonEmpty then builder.addAll(v5)
      if v6.nonEmpty then builder.addAll(v6)
      builder.result()
  end concat2

  private def concat2[A](
    a: Vector[A],
    b: Vector[A],
    v3: Vector[A],
    v4: Vector[A],
    v5: Vector[A],
    v6: Vector[A],
    v7: Vector[A],
  ): Vector[A] =
    if v3.isEmpty then concat2(a, b, v4, v5, v6, v7)
    else
      val builder: VectorBuilder[A] = VectorBuilder[A]()
      builder.addAll(a)
      builder.addAll(b)
      builder.addAll(v3)
      if v4.nonEmpty then builder.addAll(v4)
      if v5.nonEmpty then builder.addAll(v5)
      if v6.nonEmpty then builder.addAll(v6)
      if v7.nonEmpty then builder.addAll(v7)
      builder.result()
  end concat2

  private def concat2[A](
    a: Vector[A],
    b: Vector[A],
    v3: Vector[A],
    v4: Vector[A],
    v5: Vector[A],
    v6: Vector[A],
    v7: Vector[A],
    v8: Vector[A],
  ): Vector[A] =
    if v3.isEmpty then concat2(a, b, v4, v5, v6, v7, v8)
    else
      val builder: VectorBuilder[A] = VectorBuilder[A]()
      builder.addAll(a)
      builder.addAll(b)
      builder.addAll(v3)
      if v4.nonEmpty then builder.addAll(v4)
      if v5.nonEmpty then builder.addAll(v5)
      if v6.nonEmpty then builder.addAll(v6)
      if v7.nonEmpty then builder.addAll(v7)
      if v8.nonEmpty then builder.addAll(v8)
      builder.result()
  end concat2

end VectorConcat
