package bluesky.core.sim

/** Ephemeral, zero-boxing per-tick handoff of `AttackMove` target acquisition results from `MovementPhase`
  * to `CombatPhase`.
  *
  * Stores strictly ascending `attackerIds` paired with the acquired enemy `rawId` (`>= 0`) or `NoTarget` (`-1`)
  * when `acquisitionRange` was already scanned this tick and contained no living enemy. Lookup via binary search
  * is O(log N), lock-free, and safe to read concurrently across parallel combat shards.
  */
final class AcquiredTargets private (
  private val attackerIds: IArray[Int],
  private val targetIds: IArray[Int],
):
  def isEmpty: Boolean = attackerIds.isEmpty
  def size: Int = attackerIds.length

  /** Returns the pre-acquired enemy `rawId` (`>= 0`), `NoTarget` (`-1`), or `NotScanned` (`-2`). */
  def lookup(attackerRawId: Int): Int =
    var lo: Int = 0
    var hi: Int = attackerIds.length - 1
    var found: Int = AcquiredTargets.NotScanned
    while lo <= hi && found == AcquiredTargets.NotScanned do
      val mid: Int = (lo + hi) >>> 1
      val key: Int = attackerIds(mid)
      if key < attackerRawId then lo = mid + 1
      else if key > attackerRawId then hi = mid - 1
      else found = targetIds(mid)
    found
  end lookup

  private[sim] def copyInto(destAttackers: Array[Int], destTargets: Array[Int], offset: Int): Unit =
    var i: Int = 0
    val len: Int = attackerIds.length
    while i < len do
      destAttackers(offset + i) = attackerIds(i)
      destTargets(offset + i) = targetIds(i)
      i += 1
  end copyInto
end AcquiredTargets

object AcquiredTargets:
  inline val NoTarget = -1
  inline val NotScanned = -2

  private inline val SingleTable = 1
  private inline val ZeroInt = 0

  val Empty: AcquiredTargets = new AcquiredTargets(IArray.emptyIntIArray, IArray.emptyIntIArray)

  /** Freezes freshly built strictly-ascending parallel arrays into an immutable `AcquiredTargets` table. */
  def fromSortedArrays(attackerIds: Array[Int], targetIds: Array[Int]): AcquiredTargets =
    require(
      attackerIds.length == targetIds.length,
      s"Mismatched AcquiredTargets array lengths: ${attackerIds.length} != ${targetIds.length}",
    )
    if attackerIds.isEmpty then Empty
    else new AcquiredTargets(IArray.unsafeFromArray(attackerIds), IArray.unsafeFromArray(targetIds))
  end fromSortedArrays

  /** Concatenates shard tables whose attacker IDs are strictly ascending across shards. */
  def merge(tables: Vector[AcquiredTargets]): AcquiredTargets =
    if tables.isEmpty then Empty
    else if tables.size == SingleTable then tables.head
    else
      var total: Int = ZeroInt
      tables.foreach(t => total += t.size)
      if total == ZeroInt then Empty
      else
        val mergedAttackers: Array[Int] = new Array[Int](total)
        val mergedTargets: Array[Int] = new Array[Int](total)
        var offset: Int = ZeroInt
        tables.foreach: table =>
          if !table.isEmpty then
            table.copyInto(mergedAttackers, mergedTargets, offset)
            offset += table.size
        new AcquiredTargets(IArray.unsafeFromArray(mergedAttackers), IArray.unsafeFromArray(mergedTargets))
  end merge
end AcquiredTargets
