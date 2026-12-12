package bluesky.renderer

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.sim.{ CommandPayload, PlayerCommand, Simulation }
import bluesky.core.world.StaticMap
import javafx.scene.input.KeyCode
import munit.FunSuite

final class ControlGroupsSuite extends FunSuite:
  private inline val Tolerance = 1e-6
  private val player1: PlayerId = PlayerId(1)
  private val marineKind: UnitKindId = UnitKindId(1)

  private val rules: GameRules = GameRules.fromSpecs(
    Seq(UnitSpec(marineKind, "Marine", Fixed.fromInt(45), Fixed.fromInt(4), Fixed.Half, 1, MovementLayer.Ground)),
    StaticMap.open(32, 32),
  )

  test("assign, add, recall, and prune dead entities across slots 1..9"):
    val empty: GameState = GameState.initial(1L, Vector(PlayerState(player1, 100, 0, 0, 20)))
    val (state, _) = Simulation.step(
      empty,
      Vector(
        PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(4, 6))),
        PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(8, 10))),
        PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(12, 14))),
      ),
      rules,
    )

    val g1: ControlGroups = ControlGroups.Empty.assign(1, Set(EntityId(1), EntityId(2)))
    val g2: ControlGroups = g1.add(1, Set(EntityId(3))).assign(2, Set(EntityId(2)))
    assertEquals(g2.recall(1), Some(Set(EntityId(1), EntityId(2), EntityId(3))))
    assertEquals(g2.recall(2), Some(Set(EntityId(2))))
    assertEquals(g2.recall(9), None)

    val centroid: Option[(Double, Double)] = g2.centroidOf(1, state)
    assert(centroid.isDefined)
    assertEqualsDouble(centroid.get._1, 8.0, Tolerance)
    assertEqualsDouble(centroid.get._2, 10.0, Tolerance)

    // Remove entity 2 from alive table -> group 1 keeps {1, 3}, group 2 disappears
    val pruned: ControlGroups = g2.prune(state.entities - 2)
    assertEquals(pruned.recall(1), Some(Set(EntityId(1), EntityId(3))))
    assertEquals(pruned.recall(2), None)

  test("slotForKey maps digit keys and hitTestBar identifies clicked control group pills"):
    assertEquals(ControlGroups.slotForKey(KeyCode.DIGIT1), Some(1))
    assertEquals(ControlGroups.slotForKey(KeyCode.NUMPAD9), Some(9))
    assertEquals(ControlGroups.slotForKey(KeyCode.Q), None)

    val groups: ControlGroups = ControlGroups.Empty.assign(1, Set(EntityId(1))).assign(4, Set(EntityId(2)))
    val h: Double = 820.0
    val minimapRight: Double = 240.0
    val pillY: Double = h - ControlGroups.BarMarginBottom - ControlGroups.PillHeight + 10.0
    val pill0X: Double = minimapRight + ControlGroups.BarMarginLeft + 10.0
    val pill1X: Double = pill0X + ControlGroups.PillWidth + ControlGroups.PillGap

    assertEquals(ControlGroups.hitTestBar(pill0X, pillY, h, minimapRight, groups), Some(1))
    assertEquals(ControlGroups.hitTestBar(pill1X, pillY, h, minimapRight, groups), Some(4))
    assertEquals(ControlGroups.hitTestBar(50.0, 50.0, h, minimapRight, groups), None)

end ControlGroupsSuite
