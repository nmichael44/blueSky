package bluesky.core.util

import scala.collection.immutable.VectorBuilder

/** Allocation-lean multi-vector concatenation utilities.
  *
  * Provides specialized fixed-arity `concat` overloads for 2 through 8 vectors (avoiding varargs `Seq` allocation).
  * Each input vector is tested for emptiness at most once via a three-stage state machine:
  *   - `concat`: 0 inputs known non-empty yet; strips leading empties until the first non-empty vector is found.
  *   - `concat1`: 1 input (`a`) known non-empty; finds the second non-empty vector without re-checking `a`.
  *   - `concat2`: 2 inputs (`a`, `b`) known non-empty; delegates to `concat(a, b)` if all remaining inputs are empty,
  *     or builds the result in a single `VectorBuilder` pass once a third non-empty input is found.
  *
  * When 0 or 1 input vectors are non-empty, `concat` returns immediately with zero allocation (preserving the exact
  * reference of the single non-empty vector).
  */
object VectorConcat:

  /** Concatenates 2 vectors directly via `Vector.appendedAll`, short-circuiting with zero allocation if either input
    * is empty.
    */
  def concat[A](v1: Vector[A], v2: Vector[A]): Vector[A] =
    v1.appendedAll(v2)
  end concat

  /** Concatenates 3 vectors in order, testing each input for emptiness at most once. */
  def concat[A](v1: Vector[A], v2: Vector[A], v3: Vector[A]): Vector[A] =
    if v1.isEmpty then concat(v2, v3)
    else concat1(v1, v2, v3)
  end concat

  /** Concatenates 4 vectors in order, testing each input for emptiness at most once. */
  def concat[A](v1: Vector[A], v2: Vector[A], v3: Vector[A], v4: Vector[A]): Vector[A] =
    if v1.isEmpty then concat(v2, v3, v4)
    else concat1(v1, v2, v3, v4)
  end concat

  /** Concatenates 5 vectors in order, testing each input for emptiness at most once. */
  def concat[A](v1: Vector[A], v2: Vector[A], v3: Vector[A], v4: Vector[A], v5: Vector[A]): Vector[A] =
    if v1.isEmpty then concat(v2, v3, v4, v5)
    else concat1(v1, v2, v3, v4, v5)
  end concat

  /** Concatenates 6 vectors in order, testing each input for emptiness at most once. */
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

  /** Concatenates 7 vectors in order, testing each input for emptiness at most once. */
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

  /** Concatenates 8 vectors in order, testing each input for emptiness at most once. */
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

  /** Stage 2 (3 inputs): `a` is already known non-empty; inspects `v2`, delegating to `concat(a, v3)` if `v2` is empty
    * or advancing to `concat2` otherwise.
    */
  private def concat1[A](a: Vector[A], v2: Vector[A], v3: Vector[A]): Vector[A] =
    if v2.isEmpty then concat(a, v3)
    else concat2(a, v2, v3)
  end concat1

  /** Stage 2 (4 inputs): `a` is already known non-empty; strips empty `v2` or advances to `concat2`. */
  private def concat1[A](a: Vector[A], v2: Vector[A], v3: Vector[A], v4: Vector[A]): Vector[A] =
    if v2.isEmpty then concat1(a, v3, v4)
    else concat2(a, v2, v3, v4)
  end concat1

  /** Stage 2 (5 inputs): `a` is already known non-empty; strips empty `v2` or advances to `concat2`. */
  private def concat1[A](a: Vector[A], v2: Vector[A], v3: Vector[A], v4: Vector[A], v5: Vector[A]): Vector[A] =
    if v2.isEmpty then concat1(a, v3, v4, v5)
    else concat2(a, v2, v3, v4, v5)
  end concat1

  /** Stage 2 (6 inputs): `a` is already known non-empty; strips empty `v2` or advances to `concat2`. */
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

  /** Stage 2 (7 inputs): `a` is already known non-empty; strips empty `v2` or advances to `concat2`. */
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

  /** Stage 2 (8 inputs): `a` is already known non-empty; strips empty `v2` or advances to `concat2`. */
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

  /** Stage 3 (3 inputs): `a` and `b` are already known non-empty; delegates to `concat(a, b)` if `v3` is empty, or
    * builds all 3 in a single `VectorBuilder` pass.
    */
  private def concat2[A](a: Vector[A], b: Vector[A], v3: Vector[A]): Vector[A] =
    if v3.isEmpty then concat(a, b)
    else
      val builder: VectorBuilder[A] = VectorBuilder[A]()
      builder.addAll(a)
      builder.addAll(b)
      builder.addAll(v3)
      builder.result()
  end concat2

  /** Stage 3 (4 inputs): `a` and `b` are already known non-empty; strips empty `v3` or builds via one `VectorBuilder`
    * pass, appending non-empty trailing inputs.
    */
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

  /** Stage 3 (5 inputs): `a` and `b` are already known non-empty; strips empty `v3` or builds via one `VectorBuilder`
    * pass, appending non-empty trailing inputs.
    */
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

  /** Stage 3 (6 inputs): `a` and `b` are already known non-empty; strips empty `v3` or builds via one `VectorBuilder`
    * pass, appending non-empty trailing inputs.
    */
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

  /** Stage 3 (7 inputs): `a` and `b` are already known non-empty; strips empty `v3` or builds via one `VectorBuilder`
    * pass, appending non-empty trailing inputs.
    */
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

  /** Stage 3 (8 inputs): `a` and `b` are already known non-empty; strips empty `v3` or builds via one `VectorBuilder`
    * pass, appending non-empty trailing inputs.
    */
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
