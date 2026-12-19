package bluesky.renderer

import bluesky.core.model.{ MovementLayer, ResourceKind, UnitSpec }
import bluesky.core.world.TerrainKind
import javafx.scene.canvas.GraphicsContext
import javafx.scene.paint.Color
import scala.annotation.switch

/** Visual sprite archetype mapped from `UnitSpec` without polluting `core` with rendering concerns. */
enum SpriteKind(val tag: Int):
  case Worker extends SpriteKind(SpriteKind.TagWorker)
  case Marine extends SpriteKind(SpriteKind.TagMarine)
  case Scout extends SpriteKind(SpriteKind.TagScout)
  case ArtilleryTank extends SpriteKind(SpriteKind.TagArtilleryTank)
  case CommandBase extends SpriteKind(SpriteKind.TagCommandBase)
  case Barracks extends SpriteKind(SpriteKind.TagBarracks)
  case SupplyDepot extends SpriteKind(SpriteKind.TagSupplyDepot)
  case Factory extends SpriteKind(SpriteKind.TagFactory)
  case GenericUnit extends SpriteKind(SpriteKind.TagGenericUnit)
  case GenericBuilding extends SpriteKind(SpriteKind.TagGenericBuilding)
end SpriteKind

object SpriteKind:
  inline val TagWorker = 0
  inline val TagMarine = 1
  inline val TagScout = 2
  inline val TagArtilleryTank = 3
  inline val TagCommandBase = 4
  inline val TagBarracks = 5
  inline val TagSupplyDepot = 6
  inline val TagFactory = 7
  inline val TagGenericUnit = 8
  inline val TagGenericBuilding = 9

  private inline val TankKeyword = "tank"
  private inline val ArtilleryKeyword = "artillery"
  private inline val MarineKeyword = "marine"
  private inline val ScoutKeyword = "scout"
  private inline val BarracksKeyword = "barracks"
  private inline val DepotKeyword = "depot"
  private inline val SupplyKeyword = "supply"
  private inline val FactoryKeyword = "factory"

  /** Resolves a `UnitSpec` to its visual sprite archetype. */
  def fromSpec(spec: UnitSpec): SpriteKind =
    val lower: String = spec.name.toLowerCase.nn
    if spec.isBuilding then
      if spec.isDropoff then SpriteKind.CommandBase
      else if lower.contains(FactoryKeyword) then SpriteKind.Factory
      else if lower.contains(BarracksKeyword) then SpriteKind.Barracks
      else if lower.contains(DepotKeyword) || lower.contains(SupplyKeyword) then SpriteKind.SupplyDepot
      else SpriteKind.GenericBuilding
    else if spec.isWorker then SpriteKind.Worker
    else if spec.layer == MovementLayer.Air || lower.contains(ScoutKeyword) then SpriteKind.Scout
    else if lower.contains(TankKeyword) || lower.contains(ArtilleryKeyword) || spec.weapon.exists(_.hasSplash) then
      SpriteKind.ArtilleryTank
    else if lower.contains(MarineKeyword) then SpriteKind.Marine
    else SpriteKind.GenericUnit
  end fromSpec
end SpriteKind

/** Crisp, zoom-independent procedural sci-fi RTS vector renderer for terrain, resources, buildings, units, and VFX. */
object SpriteRenderer:
  private inline val FullCircle = 360.0
  private inline val RadToDeg = 180.0 / math.Pi
  private inline val Zero = 0.0
  private inline val Half = 0.5
  private inline val One = 1.0
  private inline val Two = 2.0
  private inline val Three = 3.0
  private inline val Four = 4.0
  private inline val Five = 5.0
  private inline val Six = 6.0
  private inline val Eight = 8.0
  private inline val ParityMask = 1
  private inline val MinResourceScale = 0.65
  private inline val MaxResourceAmount = 1500.0
  private inline val PulseFreq = 3.2
  private inline val PulseAmp = 0.14
  private inline val AirShadowOffsetScale = 0.55
  private inline val GroundShadowOffsetScale = 0.16
  private inline val ConstructionAlpha = 0.58

  // Terrain palette
  private val GroundEvenColor: Color = Color.rgb(33, 40, 51)
  private val GroundOddColor: Color = Color.rgb(37, 45, 57)
  private val HighGroundEvenColor: Color = Color.rgb(49, 60, 76)
  private val HighGroundOddColor: Color = Color.rgb(54, 66, 83)
  private val GridStrokeColor: Color = Color.rgb(52, 62, 76, 0.28)
  private val WallBaseColor: Color = Color.rgb(22, 27, 36)
  private val WallTopHighlight: Color = Color.rgb(68, 80, 98)
  private val WallBottomShadow: Color = Color.rgb(10, 13, 18)
  private val WallPlateColor: Color = Color.rgb(32, 39, 51)
  private val RampBaseColor: Color = Color.rgb(64, 59, 49)
  private val RampStripeColor: Color = Color.rgb(98, 90, 72, 0.65)

  // Shared armor / shadow / highlight palette
  private val DropShadowColor: Color = Color.rgb(4, 6, 10, 0.45)
  private val AirShadowColor: Color = Color.rgb(4, 6, 10, 0.34)
  private val SteelDark: Color = Color.rgb(36, 42, 52)
  private val SteelMid: Color = Color.rgb(66, 76, 92)
  private val SteelLight: Color = Color.rgb(122, 136, 156)
  private val TreadColor: Color = Color.rgb(24, 28, 34)
  private val TreadNotchColor: Color = Color.rgb(56, 62, 72)
  private val GunMetal: Color = Color.rgb(28, 32, 38)
  private val VisorGlow: Color = Color.rgb(160, 245, 255)
  private val CockpitGlass: Color = Color.rgb(18, 30, 44)
  private val ThrusterOuter: Color = Color.rgb(255, 165, 55, 0.85)
  private val ThrusterInner: Color = Color.rgb(255, 245, 200, 0.95)
  private val HazardAmber: Color = Color.rgb(245, 196, 56)
  private val OutlineDark: Color = Color.rgb(12, 15, 20, 0.85)

  // Resource palette
  private val MineralDark: Color = Color.rgb(26, 145, 195)
  private val MineralMid: Color = Color.rgb(72, 215, 250)
  private val MineralBright: Color = Color.rgb(195, 248, 255)
  private val CraterOuter: Color = Color.rgb(48, 52, 58)
  private val CraterInner: Color = Color.rgb(18, 26, 22)
  private val GasGlowOuter: Color = Color.rgb(60, 230, 120, 0.38)
  private val GasGlowInner: Color = Color.rgb(130, 255, 165, 0.78)

  // VFX palette
  private val TracerOuterColor: Color = Color.rgb(255, 195, 60, 0.45)
  private val TracerCoreColor: Color = Color.rgb(255, 252, 220, 0.95)
  private val RocketTrailColor: Color = Color.rgb(255, 120, 30, 0.55)
  private val RocketBodyColor: Color = Color.rgb(255, 220, 120)
  private val SplashFillColor: Color = Color.rgb(255, 110, 35, 0.28)
  private val SplashRingOuter: Color = Color.rgb(255, 150, 50, 0.85)
  private val SplashRingInner: Color = Color.rgb(255, 240, 175, 0.9)
  private val ValidTileFill: Color = Color.rgb(60, 235, 120, 0.36)
  private val ValidTileStroke: Color = Color.rgb(90, 255, 150, 0.85)
  private val InvalidTileFill: Color = Color.rgb(245, 70, 70, 0.42)
  private val InvalidTileStroke: Color = Color.rgb(255, 100, 100, 0.9)
  private val ForgeGlowColor: Color = Color.rgb(255, 145, 45)

  /** Draws one terrain tile with sci-fi surface panels, 3D-beveled walls, or striped ramp decking. */
  def drawTile(
    gc: GraphicsContext,
    tx: Int,
    ty: Int,
    sx: Double,
    sy: Double,
    tilePx: Double,
    terrain: TerrainKind,
    elevation: Int = 0,
  ): Unit =
    (terrain.tag: @switch) match
      case TerrainKind.TagWalkable =>
        val even: Boolean = ((tx + ty) & ParityMask) == 0
        val fillColor: Color =
          if elevation > 0 then if even then HighGroundEvenColor else HighGroundOddColor
          else if even then GroundEvenColor
          else GroundOddColor
        gc.setFill(fillColor)
        gc.fillRect(sx, sy, tilePx, tilePx)
        gc.setStroke(GridStrokeColor)
        gc.setLineWidth(Half)
        gc.strokeRect(sx, sy, tilePx, tilePx)

      case TerrainKind.TagUnbuildable =>
        gc.setFill(RampBaseColor)
        gc.fillRect(sx, sy, tilePx, tilePx)
        val inset: Double = tilePx * 0.14
        val barH: Double = tilePx * 0.12
        gc.setFill(RampStripeColor)
        gc.fillRect(sx + inset, sy + tilePx * 0.22, tilePx - inset * Two, barH)
        gc.fillRect(sx + inset, sy + tilePx * 0.58, tilePx - inset * Two, barH)
        gc.setStroke(GridStrokeColor)
        gc.setLineWidth(Half)
        gc.strokeRect(sx, sy, tilePx, tilePx)

      case TerrainKind.TagBlocked =>
        val bevel: Double = math.max(Two, tilePx * 0.14)
        gc.setFill(WallBaseColor)
        gc.fillRect(sx, sy, tilePx, tilePx)
        // Top & left bright bevel
        gc.setFill(WallTopHighlight)
        gc.fillRect(sx, sy, tilePx, bevel)
        gc.fillRect(sx, sy, bevel, tilePx)
        // Bottom & right dark bevel
        gc.setFill(WallBottomShadow)
        gc.fillRect(sx, sy + tilePx - bevel, tilePx, bevel)
        gc.fillRect(sx + tilePx - bevel, sy, bevel, tilePx)
        // Inner armored plate
        gc.setFill(WallPlateColor)
        gc.fillRect(sx + bevel, sy + bevel, tilePx - bevel * Two, tilePx - bevel * Two)
        gc.setStroke(OutlineDark)
        gc.setLineWidth(Half)
        gc.strokeRect(sx + bevel, sy + bevel, tilePx - bevel * Two, tilePx - bevel * Two)

      case other =>
        throw IllegalStateException(s"Unhandled TerrainKind tag: $other")
  end drawTile

  /** Draws a faceted Mineral crystal cluster or pulsing Vespene Gas geyser. */
  def drawResource(
    gc: GraphicsContext,
    kind: ResourceKind,
    remaining: Int,
    sx: Double,
    sy: Double,
    radiusPx: Double,
    timeSeconds: Double,
  ): Unit =
    val depletionRatio: Double = Math.clamp(remaining.toDouble / MaxResourceAmount, Zero, One)
    val r: Double = radiusPx * (MinResourceScale + (One - MinResourceScale) * depletionRatio)
    (kind.tag: @switch) match
      case ResourceKind.TagMinerals =>
        // Shadow base
        gc.setFill(DropShadowColor)
        gc.fillOval(sx - r * 1.05, sy - r * 0.72 + r * 0.25, r * 2.1, r * 1.45)
        // Left dark shard
        drawShard(gc, sx - r * 0.45, sy + r * 0.05, r * 0.62, r * 0.92, -0.35, MineralDark)
        // Right dark shard
        drawShard(gc, sx + r * 0.48, sy + r * 0.1, r * 0.58, r * 0.88, 0.42, MineralDark)
        // Center main crystal
        drawShard(gc, sx, sy - r * 0.08, r * 0.72, r * 1.12, 0.04, MineralMid)
        // Bright specular core shard
        drawShard(gc, sx - r * 0.12, sy - r * 0.18, r * 0.34, r * 0.68, -0.1, MineralBright)

      case ResourceKind.TagGas =>
        val pulse: Double = One + math.sin(timeSeconds * PulseFreq + sx * 0.05) * PulseAmp
        // Rocky crater rim
        gc.setFill(DropShadowColor)
        gc.fillOval(sx - r * 1.05, sy - r * 0.95 + r * 0.18, r * 2.1, r * 1.95)
        gc.setFill(CraterOuter)
        gc.fillOval(sx - r, sy - r * 0.9, r * Two, r * 1.8)
        gc.setStroke(OutlineDark)
        gc.setLineWidth(One)
        gc.strokeOval(sx - r, sy - r * 0.9, r * Two, r * 1.8)
        // Dark volcanic fissure
        gc.setFill(CraterInner)
        gc.fillOval(sx - r * 0.62, sy - r * 0.54, r * 1.24, r * 1.08)
        // Pulsing emerald gas plumes
        val outerR: Double = r * 0.72 * pulse
        val innerR: Double = r * 0.38 * pulse
        gc.setFill(GasGlowOuter)
        gc.fillOval(sx - outerR, sy - outerR * 0.85, outerR * Two, outerR * 1.7)
        gc.setFill(GasGlowInner)
        gc.fillOval(sx - innerR * 0.8, sy - innerR * 1.05, innerR * 1.6, innerR * 1.45)

      case other =>
        throw IllegalStateException(s"Unhandled ResourceKind tag: $other")
  end drawResource

  /** Draws a building sprite (Command Base or Barracks) with armor plating, team accents, and construction state. */
  def drawBuilding(
    gc: GraphicsContext,
    kind: SpriteKind,
    sx: Double,
    sy: Double,
    sidePx: Double,
    teamColor: Color,
    underConstruction: Boolean,
    timeSeconds: Double,
  ): Unit =
    val half: Double = sidePx * Half
    val darkTeam: Color = teamColor.deriveColor(Zero, 0.9, 0.55, One)
    val brightTeam: Color = teamColor.deriveColor(Zero, 0.85, 1.2, One)

    gc.save()
    if underConstruction then gc.setGlobalAlpha(ConstructionAlpha)

    // Soft drop shadow
    val shadowOff: Double = sidePx * 0.05
    gc.setFill(DropShadowColor)
    gc.fillRoundRect(sx - half + shadowOff, sy - half + shadowOff, sidePx, sidePx, sidePx * 0.12, sidePx * 0.12)

    (kind.tag: @switch) match
      case SpriteKind.TagCommandBase =>
        drawCommandBase(gc, sx, sy, sidePx, half, teamColor, darkTeam, brightTeam, timeSeconds)
      case SpriteKind.TagBarracks =>
        drawBarracks(gc, sx, sy, sidePx, half, teamColor, darkTeam, brightTeam)
      case SpriteKind.TagSupplyDepot =>
        drawSupplyDepot(gc, sx, sy, sidePx, half, teamColor, darkTeam, brightTeam)
      case SpriteKind.TagFactory =>
        drawFactory(gc, sx, sy, sidePx, half, teamColor, darkTeam, brightTeam, timeSeconds)
      case _ =>
        drawGenericBuilding(gc, sx, sy, sidePx, half, teamColor, darkTeam)

    if underConstruction then
      gc.setGlobalAlpha(One)
      val cornerLen: Double = sidePx * 0.22
      gc.setStroke(HazardAmber)
      gc.setLineWidth(Two)
      // Four scaffolding corner brackets
      gc.strokeLine(sx - half, sy - half, sx - half + cornerLen, sy - half)
      gc.strokeLine(sx - half, sy - half, sx - half, sy - half + cornerLen)
      gc.strokeLine(sx + half, sy - half, sx + half - cornerLen, sy - half)
      gc.strokeLine(sx + half, sy - half, sx + half, sy - half + cornerLen)
      gc.strokeLine(sx - half, sy + half, sx - half + cornerLen, sy + half)
      gc.strokeLine(sx - half, sy + half, sx - half, sy + half - cornerLen)
      gc.strokeLine(sx + half, sy + half, sx + half - cornerLen, sy + half)
      gc.strokeLine(sx + half, sy + half, sx + half, sy + half - cornerLen)

    gc.restore()
  end drawBuilding

  /** Draws a directional unit sprite rotated to `headingRadians` (0 = east / right). */
  def drawUnit(
    gc: GraphicsContext,
    kind: SpriteKind,
    sx: Double,
    sy: Double,
    radiusPx: Double,
    headingRadians: Double,
    teamColor: Color,
    cargoKind: Option[ResourceKind],
    timeSeconds: Double,
  ): Unit =
    val darkTeam: Color = teamColor.deriveColor(Zero, 0.95, 0.58, One)
    val brightTeam: Color = teamColor.deriveColor(Zero, 0.75, 1.22, One)
    val isAir: Boolean = kind.tag == SpriteKind.TagScout

    // Drop shadow (drawn in unrotated screen space below/right of entity)
    if isAir then
      val off: Double = radiusPx * AirShadowOffsetScale
      gc.setFill(AirShadowColor)
      gc.fillOval(sx - radiusPx * 0.75 + off, sy - radiusPx * 0.55 + off * 1.15, radiusPx * 1.5, radiusPx * 1.1)
    else
      val off: Double = radiusPx * GroundShadowOffsetScale
      gc.setFill(DropShadowColor)
      gc.fillOval(sx - radiusPx * 0.95 + off, sy - radiusPx * 0.85 + off * 1.2, radiusPx * 1.9, radiusPx * 1.7)

    gc.save()
    gc.translate(sx, sy)
    gc.rotate((headingRadians * RadToDeg) % FullCircle)

    (kind.tag: @switch) match
      case SpriteKind.TagWorker =>
        drawWorker(gc, radiusPx, teamColor, darkTeam, cargoKind)
      case SpriteKind.TagMarine =>
        drawMarine(gc, radiusPx, teamColor, darkTeam, brightTeam)
      case SpriteKind.TagScout =>
        drawScout(gc, radiusPx, teamColor, darkTeam, brightTeam, timeSeconds)
      case SpriteKind.TagArtilleryTank =>
        drawArtilleryTank(gc, radiusPx, teamColor, darkTeam, brightTeam)
      case _ =>
        drawGenericUnit(gc, radiusPx, teamColor, darkTeam)

    gc.restore()
  end drawUnit

  /** Draws a glowing multi-layer weapon tracer beam. */
  def drawTracer(gc: GraphicsContext, x0: Double, y0: Double, x1: Double, y1: Double): Unit =
    gc.setStroke(TracerOuterColor)
    gc.setLineWidth(Four)
    gc.strokeLine(x0, y0, x1, y1)
    gc.setStroke(TracerCoreColor)
    gc.setLineWidth(1.4)
    gc.strokeLine(x0, y0, x1, y1)
  end drawTracer

  /** Draws a streaking artillery shell / missile along its flight vector. */
  def drawProjectile(
    gc: GraphicsContext,
    sx: Double,
    sy: Double,
    targetSx: Double,
    targetSy: Double,
    pixelsPerTile: Double,
  ): Unit =
    val angle: Double = math.atan2(targetSy - sy, targetSx - sx)
    val len: Double = math.max(Six, pixelsPerTile * 0.34)
    gc.save()
    gc.translate(sx, sy)
    gc.rotate(angle * RadToDeg)
    // Trailing ember tail
    gc.setFill(RocketTrailColor)
    gc.fillOval(-len * 1.4, -len * 0.32, len * 1.4, len * 0.64)
    // Bright shell head
    gc.setFill(RocketBodyColor)
    gc.fillOval(-len * 0.35, -len * 0.24, len * 0.9, len * 0.48)
    gc.restore()
  end drawProjectile

  /** Draws an expanding fiery AoE shockwave ring fading smoothly over `progress in [0, 1]`. */
  def drawSplash(gc: GraphicsContext, sx: Double, sy: Double, radiusPx: Double, progress: Double): Unit =
    val clamped: Double = Math.clamp(progress, Zero, One)
    val alpha: Double = One - clamped
    val currentR: Double = radiusPx * (0.35 + 0.65 * clamped)
    gc.save()
    gc.setGlobalAlpha(alpha)
    gc.setFill(SplashFillColor)
    gc.fillOval(sx - currentR, sy - currentR, currentR * Two, currentR * Two)
    gc.setStroke(SplashRingOuter)
    gc.setLineWidth(Three)
    gc.strokeOval(sx - currentR, sy - currentR, currentR * Two, currentR * Two)
    val innerR: Double = currentR * 0.62
    gc.setStroke(SplashRingInner)
    gc.setLineWidth(1.5)
    gc.strokeOval(sx - innerR, sy - innerR, innerR * Two, innerR * Two)
    gc.restore()
  end drawSplash

  /** Draws a green/red per-tile placement grid and translucent building silhouette under the cursor. */
  def drawPlacementPreview(
    gc: GraphicsContext,
    kind: SpriteKind,
    anchorTileX: Int,
    anchorTileY: Int,
    footprintTiles: Int,
    camera: Camera,
    teamColor: Color,
    timeSeconds: Double,
    tileBuildable: (Int, Int) => Boolean,
  ): Unit =
    val tilePx: Double = camera.pixelsPerTile
    val centerWx: Double = anchorTileX.toDouble + footprintTiles.toDouble * Half
    val centerWy: Double = anchorTileY.toDouble + footprintTiles.toDouble * Half
    val (centerSx, centerSy) = camera.worldToScreen(centerWx, centerWy)

    gc.save()
    gc.setGlobalAlpha(0.55)
    drawBuilding(
      gc,
      kind,
      centerSx,
      centerSy,
      footprintTiles.toDouble * tilePx,
      teamColor,
      underConstruction = false,
      timeSeconds,
    )
    gc.restore()

    var dy: Int = 0
    while dy < footprintTiles do
      var dx: Int = 0
      while dx < footprintTiles do
        val tx: Int = anchorTileX + dx
        val ty: Int = anchorTileY + dy
        val valid: Boolean = tileBuildable(tx, ty)
        val (sx, sy) = camera.worldToScreen(tx.toDouble, ty.toDouble)
        gc.setFill(if valid then ValidTileFill else InvalidTileFill)
        gc.fillRect(sx, sy, tilePx, tilePx)
        gc.setStroke(if valid then ValidTileStroke else InvalidTileStroke)
        gc.setLineWidth(1.5)
        gc.strokeRect(sx + Half, sy + Half, tilePx - One, tilePx - One)
        dx += 1
      dy += 1
  end drawPlacementPreview

  private def drawShard(
    gc: GraphicsContext,
    cx: Double,
    cy: Double,
    w: Double,
    h: Double,
    angleRad: Double,
    color: Color,
  ): Unit =
    gc.save()
    gc.translate(cx, cy)
    gc.rotate(angleRad * RadToDeg)
    val xs: Array[Double] = Array(Zero, w * Half, w * 0.32, -w * 0.32, -w * Half)
    val ys: Array[Double] = Array(-h * Half, -h * 0.12, h * Half, h * Half, -h * 0.12)
    gc.setFill(color)
    gc.fillPolygon(xs, ys, Five.toInt)
    gc.setStroke(OutlineDark)
    gc.setLineWidth(0.75)
    gc.strokePolygon(xs, ys, Five.toInt)
    gc.restore()
  end drawShard

  private def drawCommandBase(
    gc: GraphicsContext,
    sx: Double,
    sy: Double,
    sidePx: Double,
    half: Double,
    teamColor: Color,
    darkTeam: Color,
    brightTeam: Color,
    timeSeconds: Double,
  ): Unit =
    val cut: Double = sidePx * 0.18
    val octX: Array[Double] = Array(
      sx - half + cut, sx + half - cut, sx + half, sx + half,
      sx + half - cut, sx - half + cut, sx - half, sx - half,
    )
    val octY: Array[Double] = Array(
      sy - half, sy - half, sy - half + cut, sy + half - cut,
      sy + half, sy + half, sy + half - cut, sy - half + cut,
    )
    // Heavy octagonal steel deck
    gc.setFill(SteelDark)
    gc.fillPolygon(octX, octY, Eight.toInt)
    gc.setStroke(OutlineDark)
    gc.setLineWidth(Two)
    gc.strokePolygon(octX, octY, Eight.toInt)

    // Inner armored deck plate
    val inner: Double = sidePx * 0.72
    val innerHalf: Double = inner * Half
    gc.setFill(SteelMid)
    gc.fillRoundRect(sx - innerHalf, sy - innerHalf, inner, inner, sidePx * 0.1, sidePx * 0.1)

    // Team-colored cross energy conduits
    val bandW: Double = sidePx * 0.12
    gc.setFill(darkTeam)
    gc.fillRect(sx - half * 0.85, sy - bandW * Half, sidePx * 0.85, bandW)
    gc.fillRect(sx - bandW * Half, sy - half * 0.85, bandW, sidePx * 0.85)

    // Four corner armor pylons with team lights
    val pylonSize: Double = sidePx * 0.2
    val pylonOff: Double = half * 0.62
    val lightSize: Double = pylonSize * 0.45
    val corners: Array[(Double, Double)] = Array((-One, -One), (One, -One), (-One, One), (One, One))
    var i: Int = 0
    while i < corners.length do
      val (dx, dy) = corners(i)
      val px: Double = sx + dx * pylonOff - pylonSize * Half
      val py: Double = sy + dy * pylonOff - pylonSize * Half
      gc.setFill(SteelLight)
      gc.fillRect(px, py, pylonSize, pylonSize)
      gc.setStroke(OutlineDark)
      gc.setLineWidth(One)
      gc.strokeRect(px, py, pylonSize, pylonSize)
      gc.setFill(teamColor)
      gc.fillRect(px + (pylonSize - lightSize) * Half, py + (pylonSize - lightSize) * Half, lightSize, lightSize)
      i += 1

    // Central command dome & pulsing reactor core
    val domeR: Double = sidePx * 0.24
    gc.setFill(SteelDark)
    gc.fillOval(sx - domeR, sy - domeR, domeR * Two, domeR * Two)
    gc.setStroke(SteelLight)
    gc.setLineWidth(1.5)
    gc.strokeOval(sx - domeR, sy - domeR, domeR * Two, domeR * Two)

    val pulse: Double = One + math.sin(timeSeconds * PulseFreq) * 0.1
    val coreR: Double = domeR * 0.56 * pulse
    gc.setFill(brightTeam)
    gc.fillOval(sx - coreR, sy - coreR, coreR * Two, coreR * Two)
  end drawCommandBase

  private def drawBarracks(
    gc: GraphicsContext,
    sx: Double,
    sy: Double,
    sidePx: Double,
    half: Double,
    teamColor: Color,
    darkTeam: Color,
    brightTeam: Color,
  ): Unit =
    // Main armored hangar shell
    gc.setFill(SteelDark)
    gc.fillRoundRect(sx - half, sy - half, sidePx, sidePx, sidePx * 0.08, sidePx * 0.08)
    gc.setStroke(OutlineDark)
    gc.setLineWidth(Two)
    gc.strokeRoundRect(sx - half, sy - half, sidePx, sidePx, sidePx * 0.08, sidePx * 0.08)

    // Upper armored roof block with structural ribs
    val roofH: Double = sidePx * 0.56
    val inset: Double = sidePx * 0.09
    gc.setFill(SteelMid)
    gc.fillRect(sx - half + inset, sy - half + inset, sidePx - inset * Two, roofH)

    // Horizontal steel roof ribs
    val ribW: Double = sidePx - inset * 2.8
    val ribH: Double = sidePx * 0.06
    gc.setFill(SteelLight)
    gc.fillRect(sx - ribW * Half, sy - half + inset * 1.6, ribW, ribH)
    gc.fillRect(sx - ribW * Half, sy - half + inset * 3.1, ribW, ribH)

    // Bold team-colored stripe across roof
    gc.setFill(teamColor)
    gc.fillRect(sx - half + inset, sy - half + inset + roofH * 0.72, sidePx - inset * Two, sidePx * 0.1)

    // Lower dark deployment bay door with ramp chevrons
    val bayW: Double = sidePx * 0.54
    val bayH: Double = sidePx * 0.24
    gc.setFill(GunMetal)
    gc.fillRect(sx - bayW * Half, sy + half - bayH - inset * 0.6, bayW, bayH)
    gc.setStroke(darkTeam)
    gc.setLineWidth(1.5)
    gc.strokeRect(sx - bayW * Half, sy + half - bayH - inset * 0.6, bayW, bayH)

    // Corner comms dish / beacon on top-right
    val dishR: Double = sidePx * 0.1
    val dishX: Double = sx + half - inset * 2.1
    val dishY: Double = sy - half + inset * 2.1
    gc.setFill(SteelLight)
    gc.fillOval(dishX - dishR, dishY - dishR, dishR * Two, dishR * Two)
    gc.setFill(brightTeam)
    gc.fillOval(dishX - dishR * 0.4, dishY - dishR * 0.4, dishR * 0.8, dishR * 0.8)
  end drawBarracks

  private def drawSupplyDepot(
    gc: GraphicsContext,
    sx: Double,
    sy: Double,
    sidePx: Double,
    half: Double,
    teamColor: Color,
    darkTeam: Color,
    brightTeam: Color,
  ): Unit =
    val cut: Double = sidePx * 0.16
    val octX: Array[Double] = Array(
      sx - half + cut, sx + half - cut, sx + half, sx + half,
      sx + half - cut, sx - half + cut, sx - half, sx - half,
    )
    val octY: Array[Double] = Array(
      sy - half, sy - half, sy - half + cut, sy + half - cut,
      sy + half, sy + half, sy + half - cut, sy - half + cut,
    )
    gc.setFill(SteelDark)
    gc.fillPolygon(octX, octY, Eight.toInt)
    gc.setStroke(OutlineDark)
    gc.setLineWidth(1.6)
    gc.strokePolygon(octX, octY, Eight.toInt)

    // Twin cylindrical storage tanks / power cells
    val cellW: Double = sidePx * 0.34
    val cellH: Double = sidePx * 0.64
    gc.setFill(SteelMid)
    gc.fillRoundRect(sx - half * 0.78, sy - cellH * Half, cellW, cellH, cellW * 0.3, cellW * 0.3)
    gc.fillRoundRect(sx + half * 0.78 - cellW, sy - cellH * Half, cellW, cellH, cellW * 0.3, cellW * 0.3)
    gc.setStroke(OutlineDark)
    gc.setLineWidth(One)
    gc.strokeRoundRect(sx - half * 0.78, sy - cellH * Half, cellW, cellH, cellW * 0.3, cellW * 0.3)
    gc.strokeRoundRect(sx + half * 0.78 - cellW, sy - cellH * Half, cellW, cellH, cellW * 0.3, cellW * 0.3)

    // Glowing team energy bars inside cells + hazard trim
    val barW: Double = cellW * 0.46
    val barH: Double = cellH * 0.56
    gc.setFill(teamColor)
    gc.fillRect(sx - half * 0.78 + (cellW - barW) * Half, sy - barH * Half, barW, barH)
    gc.fillRect(sx + half * 0.78 - cellW + (cellW - barW) * Half, sy - barH * Half, barW, barH)

    // Center lock strut
    gc.setFill(darkTeam)
    gc.fillRect(sx - sidePx * 0.12, sy - sidePx * 0.14, sidePx * 0.24, sidePx * 0.28)
    gc.setFill(brightTeam)
    gc.fillOval(sx - sidePx * 0.06, sy - sidePx * 0.06, sidePx * 0.12, sidePx * 0.12)
  end drawSupplyDepot

  private def drawFactory(
    gc: GraphicsContext,
    sx: Double,
    sy: Double,
    sidePx: Double,
    half: Double,
    teamColor: Color,
    darkTeam: Color,
    brightTeam: Color,
    timeSeconds: Double,
  ): Unit =
    // Heavy industrial chassis
    gc.setFill(SteelDark)
    gc.fillRoundRect(sx - half, sy - half, sidePx, sidePx, sidePx * 0.07, sidePx * 0.07)
    gc.setStroke(OutlineDark)
    gc.setLineWidth(Two)
    gc.strokeRoundRect(sx - half, sy - half, sidePx, sidePx, sidePx * 0.07, sidePx * 0.07)

    val inset: Double = sidePx * 0.08
    // Left assembly hall roof
    gc.setFill(SteelMid)
    gc.fillRect(sx - half + inset, sy - half + inset, sidePx * 0.54, sidePx * 0.56)

    // Overhead yellow/black gantry rail beam
    gc.setFill(HazardAmber)
    gc.fillRect(sx - half + inset, sy - half + inset + sidePx * 0.12, sidePx * 0.54, sidePx * 0.08)

    // Twin circular smokestacks on top-right
    val stackR: Double = sidePx * 0.11
    val stackX: Double = sx + half - inset - stackR * 1.3
    val stackY1: Double = sy - half + inset + stackR * 1.25
    val stackY2: Double = stackY1 + stackR * 2.35
    gc.setFill(SteelLight)
    gc.fillOval(stackX - stackR, stackY1 - stackR, stackR * Two, stackR * Two)
    gc.fillOval(stackX - stackR, stackY2 - stackR, stackR * Two, stackR * Two)
    gc.setFill(GunMetal)
    gc.fillOval(stackX - stackR * 0.62, stackY1 - stackR * 0.62, stackR * 1.24, stackR * 1.24)
    gc.fillOval(stackX - stackR * 0.62, stackY2 - stackR * 0.62, stackR * 1.24, stackR * 1.24)

    // Glowing molten forge vent in center-left
    val pulse: Double = 0.85 + 0.15 * math.sin(timeSeconds * PulseFreq * 1.4)
    gc.setFill(ForgeGlowColor.deriveColor(Zero, One, pulse, One))
    gc.fillRect(sx - half + inset * 1.8, sy - half + inset + sidePx * 0.32, sidePx * 0.34, sidePx * 0.12)

    // Team-colored armored trim band
    gc.setFill(teamColor)
    gc.fillRect(sx - half + inset, sy + sidePx * 0.08, sidePx - inset * Two, sidePx * 0.09)

    // Wide mechanized vehicle bay exit at bottom
    val bayW: Double = sidePx * 0.66
    val bayH: Double = sidePx * 0.24
    gc.setFill(GunMetal)
    gc.fillRect(sx - bayW * Half, sy + half - bayH - inset * 0.5, bayW, bayH)
    gc.setStroke(darkTeam)
    gc.setLineWidth(1.5)
    gc.strokeRect(sx - bayW * Half, sy + half - bayH - inset * 0.5, bayW, bayH)
    gc.setFill(brightTeam)
    gc.fillRect(sx - bayW * 0.35, sy + half - inset * 1.2, bayW * 0.7, sidePx * 0.04)
  end drawFactory

  private def drawGenericBuilding(
    gc: GraphicsContext,
    sx: Double,
    sy: Double,
    sidePx: Double,
    half: Double,
    teamColor: Color,
    darkTeam: Color,
  ): Unit =
    gc.setFill(SteelDark)
    gc.fillRect(sx - half, sy - half, sidePx, sidePx)
    gc.setFill(darkTeam)
    gc.fillRect(sx - half * 0.72, sy - half * 0.72, sidePx * 0.72, sidePx * 0.72)
    gc.setStroke(teamColor)
    gc.setLineWidth(Two)
    gc.strokeRect(sx - half, sy - half, sidePx, sidePx)
  end drawGenericBuilding

  private def drawWorker(
    gc: GraphicsContext,
    r: Double,
    teamColor: Color,
    darkTeam: Color,
    cargoKind: Option[ResourceKind],
  ): Unit =
    // Forward dual mining prongs
    gc.setStroke(SteelLight)
    gc.setLineWidth(math.max(1.5, r * 0.22))
    gc.strokeLine(r * 0.35, -r * 0.48, r * 1.05, -r * 0.32)
    gc.strokeLine(r * 0.35, r * 0.48, r * 1.05, r * 0.32)

    // Industrial rounded chassis
    gc.setFill(SteelDark)
    gc.fillRoundRect(-r * 0.85, -r * 0.72, r * 1.45, r * 1.44, r * 0.45, r * 0.45)
    gc.setStroke(OutlineDark)
    gc.setLineWidth(One)
    gc.strokeRoundRect(-r * 0.85, -r * 0.72, r * 1.45, r * 1.44, r * 0.45, r * 0.45)

    // Team-colored top armor shell
    gc.setFill(teamColor)
    gc.fillRoundRect(-r * 0.52, -r * 0.48, r * 0.92, r * 0.96, r * 0.3, r * 0.3)

    // Rear engine / hazard light
    gc.setFill(HazardAmber)
    gc.fillRect(-r * 0.82, -r * 0.24, r * 0.22, r * 0.48)

    // Cockpit visor slit
    gc.setFill(darkTeam)
    gc.fillRect(r * 0.12, -r * 0.28, r * 0.22, r * 0.56)

    // Glowing harvested crystal carried between front prongs
    cargoKind.foreach: kind =>
      val cargoColor: Color =
        if kind.tag == ResourceKind.TagMinerals then MineralBright else GasGlowInner
      val cr: Double = r * 0.36
      gc.setFill(cargoColor)
      gc.fillOval(r * 0.65 - cr, -cr, cr * Two, cr * Two)
  end drawWorker

  private def drawMarine(
    gc: GraphicsContext,
    r: Double,
    teamColor: Color,
    darkTeam: Color,
    brightTeam: Color,
  ): Unit =
    // Gauss rifle extending forward on right side
    gc.setFill(GunMetal)
    gc.fillRect(r * 0.1, r * 0.22, r * 1.12, r * 0.28)
    gc.setFill(SteelLight)
    gc.fillRect(r * 0.95, r * 0.27, r * 0.3, r * 0.16)

    // Armored power-suit backpack
    gc.setFill(SteelDark)
    gc.fillRoundRect(-r * 0.85, -r * 0.54, r * 0.55, r * 1.08, r * 0.25, r * 0.25)

    // Broad armored shoulder pauldrons
    gc.setFill(darkTeam)
    gc.fillOval(-r * 0.45, -r * 0.92, r * 0.95, r * 0.72)
    gc.fillOval(-r * 0.45, r * 0.2, r * 0.95, r * 0.72)
    gc.setFill(teamColor)
    gc.fillOval(-r * 0.35, -r * 0.84, r * 0.78, r * 0.56)
    gc.fillOval(-r * 0.35, r * 0.28, r * 0.78, r * 0.56)

    // Armored helmet + bright visor
    val headR: Double = r * 0.52
    gc.setFill(brightTeam)
    gc.fillOval(-headR * 0.75, -headR, headR * 1.85, headR * Two)
    gc.setStroke(OutlineDark)
    gc.setLineWidth(0.9)
    gc.strokeOval(-headR * 0.75, -headR, headR * 1.85, headR * Two)

    gc.setFill(VisorGlow)
    gc.fillArc(-headR * 0.45, -headR * 0.68, headR * 1.4, headR * 1.36, -42.0, 84.0, javafx.scene.shape.ArcType.ROUND)
  end drawMarine

  private def drawScout(
    gc: GraphicsContext,
    r: Double,
    teamColor: Color,
    darkTeam: Color,
    brightTeam: Color,
    timeSeconds: Double,
  ): Unit =
    val flicker: Double = 0.82 + 0.18 * math.sin(timeSeconds * 24.0)
    // Twin glowing thruster plumes at tail
    val plumeLen: Double = r * 0.78 * flicker
    gc.setFill(ThrusterOuter)
    gc.fillOval(-r * 0.95 - plumeLen, -r * 0.44, plumeLen * 1.15, r * 0.28)
    gc.fillOval(-r * 0.95 - plumeLen, r * 0.16, plumeLen * 1.15, r * 0.28)
    gc.setFill(ThrusterInner)
    gc.fillOval(-r * 0.92 - plumeLen * 0.6, -r * 0.37, plumeLen * 0.65, r * 0.14)
    gc.fillOval(-r * 0.92 - plumeLen * 0.6, r * 0.23, plumeLen * 0.65, r * 0.14)

    // Swept delta wings (6-point interceptor silhouette)
    val wingX: Array[Double] = Array(r * 1.25, r * 0.15, -r * 0.85, -r * 0.55, -r * 0.85, r * 0.15)
    val wingY: Array[Double] = Array(Zero, -r * 0.38, -r * 1.15, Zero, r * 1.15, r * 0.38)
    gc.setFill(SteelMid)
    gc.fillPolygon(wingX, wingY, Six.toInt)
    gc.setStroke(OutlineDark)
    gc.setLineWidth(One)
    gc.strokePolygon(wingX, wingY, Six.toInt)

    // Team-colored wing stripes
    val leftStripeX: Array[Double] = Array(r * 0.05, -r * 0.65, -r * 0.48, r * 0.18)
    val leftStripeY: Array[Double] = Array(-r * 0.36, -r * 0.95, -r * 0.56, -r * 0.22)
    gc.setFill(teamColor)
    gc.fillPolygon(leftStripeX, leftStripeY, Four.toInt)

    val rightStripeY: Array[Double] = Array(r * 0.36, r * 0.95, r * 0.56, r * 0.22)
    gc.fillPolygon(leftStripeX, rightStripeY, Four.toInt)

    // Central fuselage spine
    val spineX: Array[Double] = Array(r * 1.25, -r * 0.65, -r * 0.78, -r * 0.65)
    val spineY: Array[Double] = Array(Zero, -r * 0.24, Zero, r * 0.24)
    gc.setFill(brightTeam)
    gc.fillPolygon(spineX, spineY, Four.toInt)

    // Smoked glass cockpit canopy
    gc.setFill(CockpitGlass)
    gc.fillOval(r * 0.08, -r * 0.16, r * 0.58, r * 0.32)
    gc.setStroke(darkTeam)
    gc.setLineWidth(0.75)
    gc.strokeOval(r * 0.08, -r * 0.16, r * 0.58, r * 0.32)
  end drawScout

  private def drawArtilleryTank(
    gc: GraphicsContext,
    r: Double,
    teamColor: Color,
    darkTeam: Color,
    brightTeam: Color,
  ): Unit =
    val hullLen: Double = r * 1.85
    val hullHalfL: Double = hullLen * Half
    val treadH: Double = r * 0.38

    // Dual armored treads (top & bottom in local facing space)
    gc.setFill(TreadColor)
    gc.fillRoundRect(-hullHalfL, -r * 0.96, hullLen, treadH, r * 0.14, r * 0.14)
    gc.fillRoundRect(-hullHalfL, r * 0.96 - treadH, hullLen, treadH, r * 0.14, r * 0.14)

    // Tread link notches
    gc.setStroke(TreadNotchColor)
    gc.setLineWidth(One)
    var x: Double = -hullHalfL + r * 0.24
    while x < hullHalfL - r * 0.15 do
      gc.strokeLine(x, -r * 0.94, x, -r * 0.94 + treadH - 1.0)
      gc.strokeLine(x, r * 0.94 - treadH + 1.0, x, r * 0.94)
      x += r * 0.3
    // Main armored hull chassis
    val bodyW: Double = hullLen * 0.86
    val bodyH: Double = r * 1.24
    gc.setFill(SteelMid)
    gc.fillRoundRect(-bodyW * Half, -bodyH * Half, bodyW, bodyH, r * 0.2, r * 0.2)
    gc.setStroke(OutlineDark)
    gc.setLineWidth(1.2)
    gc.strokeRoundRect(-bodyW * Half, -bodyH * Half, bodyW, bodyH, r * 0.2, r * 0.2)

    // Team-colored side armor panels
    gc.setFill(darkTeam)
    gc.fillRect(-bodyW * 0.36, -bodyH * 0.44, bodyW * 0.72, bodyH * 0.88)

    // Rear exhaust vents
    gc.setFill(SteelDark)
    gc.fillRect(-bodyW * 0.45, -bodyH * 0.3, bodyW * 0.16, bodyH * 0.22)
    gc.fillRect(-bodyW * 0.45, bodyH * 0.08, bodyW * 0.16, bodyH * 0.22)

    // Long heavy artillery cannon barrel + muzzle brake
    val barrelH: Double = r * 0.24
    gc.setFill(GunMetal)
    gc.fillRect(r * 0.1, -barrelH * Half, r * 1.28, barrelH)
    gc.setFill(SteelLight)
    gc.fillRect(r * 1.22, -barrelH * 0.78, r * 0.24, barrelH * 1.56)
    gc.setStroke(OutlineDark)
    gc.setLineWidth(0.8)
    gc.strokeRect(r * 0.1, -barrelH * Half, r * 1.28, barrelH)

    // Elevated rotating turret
    val turretR: Double = r * 0.54
    gc.setFill(teamColor)
    gc.fillOval(-turretR, -turretR, turretR * Two, turretR * Two)
    gc.setStroke(OutlineDark)
    gc.setLineWidth(1.2)
    gc.strokeOval(-turretR, -turretR, turretR * Two, turretR * Two)

    // Turret hatch & bright highlight
    val hatchR: Double = turretR * 0.46
    gc.setFill(brightTeam)
    gc.fillOval(-hatchR * 1.15, -hatchR, hatchR * Two, hatchR * Two)
  end drawArtilleryTank

  private def drawGenericUnit(
    gc: GraphicsContext,
    r: Double,
    teamColor: Color,
    darkTeam: Color,
  ): Unit =
    gc.setFill(darkTeam)
    gc.fillOval(-r, -r, r * Two, r * Two)
    gc.setFill(teamColor)
    gc.fillOval(-r * 0.75, -r * 0.75, r * 1.5, r * 1.5)
    gc.setFill(SteelLight)
    gc.fillRect(r * 0.2, -r * 0.15, r * 0.75, r * 0.3)
  end drawGenericUnit

end SpriteRenderer
