package bluesky.renderergl

import bluesky.core.scenario.LandmarkKind
import scala.annotation.switch

/** Index of every map decoration model and its `.glb` resource, all made by `tools/assets/doodads.py`. */
object DoodadLibrary:
  inline val BroadleafA = 0
  inline val BroadleafB = 1
  inline val PalmA = 2
  inline val PalmB = 3
  inline val PineA = 4
  inline val PineB = 5
  inline val DeadTree = 6
  inline val Bush = 7
  inline val Fern = 8
  inline val GrassGreen = 9
  inline val GrassDry = 10
  inline val FlowersGold = 11
  inline val FlowersPale = 12
  inline val RockA = 13
  inline val RockB = 14
  inline val Pebbles = 15
  inline val CliffA = 16
  inline val CliffB = 17
  inline val BasaltColumns = 18
  inline val RockSpire = 19
  inline val IceShards = 20
  inline val EmberShards = 21
  inline val Buttress = 22
  inline val Lamp = 23
  inline val RuinPillar = 24
  inline val LandmarkDome = 25
  inline val LandmarkMonolith = 26
  inline val LandmarkBeacon = 27
  inline val Count = 28

  private val FileNames: IArray[String] = IArray(
    "tree_broadleaf_a",
    "tree_broadleaf_b",
    "tree_palm_a",
    "tree_palm_b",
    "tree_pine_a",
    "tree_pine_b",
    "tree_dead",
    "bush",
    "fern",
    "grass_green",
    "grass_dry",
    "flowers_gold",
    "flowers_pale",
    "rock_a",
    "rock_b",
    "pebbles",
    "cliff_a",
    "cliff_b",
    "basalt_columns",
    "rock_spire",
    "ice_shards",
    "ember_shards",
    "buttress",
    "lamp",
    "ruin_pillar",
    "landmark_dome",
    "landmark_monolith",
    "landmark_beacon",
  )

  /** Low plants and gravel that may stand where units walk, because nobody can mistake them for an obstacle. */
  def isGroundClutter(model: Int): Boolean =
    (model: @switch) match
      case Fern | GrassGreen | GrassDry | FlowersGold | FlowersPale | Pebbles => true
      case _                                                                  => false
  end isGroundClutter

  def modelFor(kind: LandmarkKind): Int =
    (kind.tag: @switch) match
      case LandmarkKind.OutpostDomeTag => LandmarkDome
      case LandmarkKind.MonolithTag    => LandmarkMonolith
      case LandmarkKind.WatchBeaconTag => LandmarkBeacon
      case other                       => throw IllegalStateException(s"Unhandled LandmarkKind tag: $other")
  end modelFor

  def loadAll(): Vector[ModelMesh] = FileNames.toVector.map(ModelLibrary.load)

end DoodadLibrary
