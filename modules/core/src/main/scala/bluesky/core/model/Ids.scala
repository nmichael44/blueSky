package bluesky.core.model

import bluesky.core.math.Fixed

opaque type EntityId = Int

object EntityId:
  private inline val InitialId = 1
  private inline val Step = 1

  val First: EntityId = InitialId

  def apply(value: Int): EntityId = value

  given CanEqual[EntityId, EntityId] = CanEqual.derived
  given Ordering[EntityId] = Ordering.Int

  extension (id: EntityId)
    def value: Int = id
    def next: EntityId = id + Step
  end extension

end EntityId

opaque type PlayerId = Int

object PlayerId:
  private inline val NeutralValue = 0

  val Neutral: PlayerId = NeutralValue

  def apply(value: Int): PlayerId = value

  given CanEqual[PlayerId, PlayerId] = CanEqual.derived
  given Ordering[PlayerId] = Ordering.Int

  extension (id: PlayerId)
    def value: Int = id
    def isNeutral: Boolean = id == NeutralValue
  end extension

end PlayerId

opaque type UnitKindId = Int

object UnitKindId:
  def apply(value: Int): UnitKindId = value

  given CanEqual[UnitKindId, UnitKindId] = CanEqual.derived
  given Ordering[UnitKindId] = Ordering.Int

  extension (id: UnitKindId)
    def value: Int = id
  end extension

end UnitKindId

opaque type AbilityId = Int

object AbilityId:
  def apply(value: Int): AbilityId = value

  given Ordering[AbilityId] = Ordering.Int

  extension (id: AbilityId)
    def value: Int = id
  end extension

end AbilityId

opaque type Tick = Long

object Tick:
  inline val TicksPerSecond = 20
  private inline val ZeroValue = 0L
  private inline val Step = 1L

  val Zero: Tick = ZeroValue
  val TicksPerSecondFixed: Fixed = Fixed.fromInt(TicksPerSecond)

  def apply(value: Long): Tick = value

  given CanEqual[Tick, Tick] = CanEqual.derived
  given Ordering[Tick] = Ordering.Long

  extension (t: Tick)
    def value: Long = t
    def next: Tick = t + Step
    def +(delta: Long): Tick = t + delta
    def -(other: Tick): Long = t - other
    def <(other: Tick): Boolean = t < other
    def <=(other: Tick): Boolean = t <= other
    def >(other: Tick): Boolean = t > other
    def >=(other: Tick): Boolean = t >= other
  end extension

end Tick

final case class TileCoord(x: Int, y: Int) derives CanEqual
