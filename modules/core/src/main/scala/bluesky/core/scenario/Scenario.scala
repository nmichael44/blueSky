package bluesky.core.scenario

import bluesky.core.math.Vec2
import bluesky.core.model.{ GameRules, GameState, PlayerId }
import scala.collection.immutable.IntMap

/** Pure, deterministic match blueprint defining terrain, unit specs, starting state, and base anchors. */
trait Scenario:
  def id: String
  def name: String
  def maxPlayers: Int
  def rules: GameRules
  def rulesHash: Long
  def basePositions: IntMap[Vec2]
  def buildInitialState(seed: Long): GameState

  /** Returns the starting base position for `playerId`, falling back to the map center. */
  final def homeBaseFor(playerId: PlayerId): Vec2 =
    basePositions.getOrElse(
      playerId.value,
      Vec2.fromInts(rules.map.width / Scenario.HalfDivisor, rules.map.height / Scenario.HalfDivisor),
    )
  end homeBaseFor
end Scenario

object Scenario:
  inline val DefaultSeed = 2026L
  private inline val HalfDivisor = 2
end Scenario

/** Pure registry mapping wire `scenarioId` strings to deterministic `Scenario` blueprints. */
object ScenarioRegistry:
  val Default: Scenario = Skirmish160x160
  val All: Vector[Scenario] = Vector(Skirmish160x160, Skirmish80x56)

  private val byId: Map[String, Scenario] = All.iterator.map(s => s.id -> s).toMap

  def find(id: String): Option[Scenario] = byId.get(id)

  val availableIds: Vector[String] = All.map(_.id)
end ScenarioRegistry
