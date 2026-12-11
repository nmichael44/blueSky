package bluesky.core.model

import bluesky.core.math.{ Fixed, Vec2 }

enum MovementLayer derives CanEqual:
  case Ground
  case Air
end MovementLayer

final case class Transform(
  position: Vec2,
  facing: Fixed,
  radius: Fixed,
) derives CanEqual

final case class EntityBase(
  kind: UnitKindId,
  owner: PlayerId,
  transform: Transform,
) derives CanEqual

final case class Vitals(
  hp: Fixed,
  maxHp: Fixed,
) derives CanEqual:
  def isAlive: Boolean = hp > Fixed.Zero

  def applyDamage(amount: Fixed): Vitals =
    val clampedDamage: Fixed = Fixed.max(Fixed.Zero, amount)
    val remaining: Fixed = Fixed.max(Fixed.Zero, hp - clampedDamage)
    copy(hp = remaining)
  end applyDamage
end Vitals

enum UnitOrder derives CanEqual:
  case Stop
  case MoveTo(target: Vec2)
end UnitOrder

final case class OrderQueue(orders: Vector[UnitOrder]) derives CanEqual:
  def current: Option[UnitOrder] = orders.headOption
  def isEmpty: Boolean = orders.isEmpty
  def enqueue(order: UnitOrder): OrderQueue = OrderQueue(orders :+ order)
  def replace(order: UnitOrder): OrderQueue = OrderQueue(Vector(order))
  def pop: OrderQueue =
    if orders.isEmpty then this else OrderQueue(orders.tail)
  end pop
end OrderQueue

object OrderQueue:
  val Empty: OrderQueue = OrderQueue(Vector.empty)
end OrderQueue

final case class PlayerState(
  id: PlayerId,
  minerals: Int,
  gas: Int,
  supplyUsed: Int,
  supplyCap: Int,
) derives CanEqual:
  private inline val MinSupply = 0

  def addSupplyUsed(delta: Int): PlayerState =
    copy(supplyUsed = math.max(MinSupply, supplyUsed + delta))
  end addSupplyUsed
end PlayerState
