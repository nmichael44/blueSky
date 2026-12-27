package bluesky.renderergl

import bluesky.core.model.ResourceKind
import bluesky.ui.SpriteKind
import java.io.InputStream
import scala.annotation.switch

/** Index of every 3D model and its `.glb` resource. A missing file fails at startup, never mid-game. */
object ModelLibrary:
  inline val Worker = 0
  inline val Marine = 1
  inline val Scout = 2
  inline val ArtilleryTank = 3
  inline val CommandBase = 4
  inline val Barracks = 5
  inline val SupplyDepot = 6
  inline val Factory = 7
  inline val FirstMinerals = 8
  inline val MineralVariants = 3
  inline val GasGeyser = 11
  inline val Refinery = 12
  inline val Count = 13

  private val FileNames: IArray[String] = IArray(
    "worker",
    "marine",
    "scout",
    "artillery_tank",
    "command_base",
    "barracks",
    "supply_depot",
    "factory",
    "minerals_a",
    "minerals_b",
    "minerals_c",
    "gas_geyser",
    "refinery",
  )

  def modelFor(kind: SpriteKind): Int =
    (kind.tag: @switch) match
      case SpriteKind.WorkerTag        => Worker
      case SpriteKind.MarineTag        => Marine
      case SpriteKind.ScoutTag         => Scout
      case SpriteKind.ArtilleryTankTag => ArtilleryTank
      case SpriteKind.CommandBaseTag   => CommandBase
      case SpriteKind.BarracksTag      => Barracks
      case SpriteKind.SupplyDepotTag   => SupplyDepot
      case SpriteKind.FactoryTag       => Factory
      case SpriteKind.RefineryTag      => Refinery
      case other                       => throw IllegalStateException(s"Unhandled SpriteKind tag: $other")
  end modelFor

  /** Neighboring mineral patches have consecutive ids, so they get different variants. */
  def modelForResource(kind: ResourceKind, rawId: Int): Int =
    (kind.tag: @switch) match
      case ResourceKind.MineralsTag => FirstMinerals + Math.floorMod(rawId, MineralVariants)
      case ResourceKind.GasTag      => GasGeyser
      case other                    => throw IllegalStateException(s"Unhandled ResourceKind tag: $other")
  end modelForResource

  def loadAll(): Vector[ModelMesh] = FileNames.toVector.map(load)

  /** Loads one model by the name of its `.glb` file. */
  private[renderergl] def load(name: String): ModelMesh =
    val path: String = s"/models/$name.glb"
    val stream: InputStream | Null = getClass.getResourceAsStream(path)
    if stream eq null then throw IllegalStateException(s"Missing model resource: $path")
    try ModelMesh.parseGlb(stream.readAllBytes().nn, path)
    finally stream.close()
  end load

end ModelLibrary
