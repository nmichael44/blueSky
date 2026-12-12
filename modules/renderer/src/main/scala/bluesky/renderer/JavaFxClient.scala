package bluesky.renderer

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.sim.{ CommandPayload, GameEvent, PlayerCommand }
import bluesky.core.world.{ StaticMap, TerrainKind, VisionGrid }
import bluesky.engine.{ NetworkStatus, RenderFrame, SimulationEngine }
import cats.effect.{ Async, Deferred }
import cats.effect.std.Dispatcher
import cats.syntax.flatMap.*
import cats.syntax.functor.*
import fs2.concurrent.SignallingRef
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.AtomicReference
import javafx.animation.AnimationTimer
import javafx.application.Platform
import javafx.scene.Scene
import javafx.scene.canvas.{ Canvas, GraphicsContext }
import javafx.scene.input.{ KeyCode, MouseButton, MouseEvent, ScrollEvent }
import javafx.scene.layout.StackPane
import javafx.scene.paint.Color
import javafx.scene.text.Font
import javafx.stage.Stage
import scala.annotation.switch

/** Hardware-accelerated JavaFX 2D RTS client reading lock-free `RenderFrame` snapshots from CE3. */
object JavaFxClient:
  private inline val DefaultWindowTitle = "BlueSky RTS"
  inline val InitialWidth = 1200.0
  inline val InitialHeight = 820.0
  private inline val DragThresholdPx = 5.0
  private inline val ClickSelectPaddingTiles = 0.25
  private inline val ZoomInFactor = 1.12
  private inline val ZoomOutFactor = 0.89
  private inline val KeyboardPanSpeedTiles = 0.35
  inline val HudBarHeight = 32.0
  private inline val HudFontSize = 13.0
  private inline val HudTextX = 12.0
  private inline val HudTextY = 21.0
  private inline val NanosPerSecond = 1_000_000_000.0
  private inline val FpsSmoothing = 0.1
  private inline val InitialFps = 60.0
  private inline val SelectionRingExpandPx = 3.5
  private inline val HpBarHeightPx = 3.5
  private inline val HpBarOffsetPx = 6.0
  private inline val WaypointRadiusPx = 3.0
  private inline val SelectionStrokeWidth = 2.0
  private inline val OrderLineWidth = 1.5
  private inline val GridLineWidth = 0.5
  private inline val FixedScaleDouble = 65536.0
  private inline val DiamondVertices = 4
  private inline val EventTopicBuffer = 256
  private inline val TracerLifetimeNanos = 140_000_000L
  private inline val SplashLifetimeNanos = 320_000_000L
  private inline val ProjectileRadiusPx = 4.5
  private inline val BannerFontSize = 32.0
  private inline val OverlayFontSize = 22.0
  private inline val OverlayBannerHalfH = 34.0
  private inline val OverlayBannerH = 68.0
  private inline val OverlayTextOffsetX = 240.0
  private inline val OverlayTextOffsetY = 8.0

  private final case class VisualTracer(fromX: Double, fromY: Double, toX: Double, toY: Double, expiresAt: Long)
  private final case class VisualSplash(x: Double, y: Double, radiusTiles: Double, expiresAt: Long)

  private val WalkableColor: Color = Color.rgb(34, 41, 52)
  private val UnbuildableColor: Color = Color.rgb(66, 62, 52)
  private val BlockedColor: Color = Color.rgb(18, 22, 28)
  private val GridLineColor: Color = Color.rgb(48, 56, 68, 0.35)
  private val UnexploredFogColor: Color = Color.rgb(8, 10, 14, 0.92)
  private val ShroudFogColor: Color = Color.rgb(8, 10, 14, 0.52)
  private val Player1Color: Color = Color.rgb(64, 196, 255)
  private val Player2Color: Color = Color.rgb(255, 92, 92)
  private val NeutralColor: Color = Color.rgb(210, 210, 120)
  private val MineralColor: Color = Color.rgb(80, 235, 255)
  private val GasColor: Color = Color.rgb(90, 240, 140)
  private val CargoColor: Color = Color.rgb(255, 220, 80)
  private val TracerColor: Color = Color.rgb(255, 240, 120, 0.9)
  private val ProjectileColor: Color = Color.rgb(255, 140, 40)
  private val SplashColor: Color = Color.rgb(255, 110, 40, 0.55)
  private val AttackOrderLineColor: Color = Color.rgb(255, 90, 90, 0.75)
  private val ConstructionBarColor: Color = Color.rgb(255, 196, 64)
  private val ProductionBarColor: Color = Color.rgb(80, 210, 255)
  private val BuildingStrokeColor: Color = Color.rgb(220, 230, 245, 0.7)
  private val SelectionColor: Color = Color.rgb(80, 255, 120)
  private val SelectionBoxFill: Color = Color.rgb(80, 255, 120, 0.16)
  private val OrderLineColor: Color = Color.rgb(110, 255, 140, 0.65)
  private val HudBgColor: Color = Color.rgb(12, 16, 22, 0.82)
  private val HudTextColor: Color = Color.rgb(230, 238, 248)
  private val HpBgColor: Color = Color.rgb(30, 30, 30)
  private val HpFgColor: Color = Color.rgb(80, 220, 100)
  private val HudFont: Font = Font.font("Monospaced", HudFontSize)
  private val BannerFont: Font = Font.font("Monospaced", BannerFontSize)
  private val OverlayFont: Font = Font.font("Monospaced", OverlayFontSize)
  private val WarningColor: Color = Color.rgb(255, 200, 70)

  private given CanEqual[MouseButton | Null, MouseButton] = CanEqual.derived
  private given CanEqual[KeyCode | Null, KeyCode] = CanEqual.derived

  /** Launches the JavaFX window and completes when the user closes it. */
  def run[F[_]: { Async as async }](
    engine: SimulationEngine[F],
    submitCommand: PlayerCommand => F[Unit],
    rules: GameRules,
    controlledPlayer: PlayerId,
    tickDurationNanos: Long = SimulationEngine.DefaultTickDuration.toNanos,
    networkStatus: Option[SignallingRef[F, NetworkStatus]] = None,
    initialCamera: Camera = Camera.Initial,
    windowTitle: String = DefaultWindowTitle,
  ): F[Unit] =
    Dispatcher.parallel[F].use: dispatcher =>
      for
        initialFrame <- engine.snapshots.get
        initialNet <- networkStatus.fold(async.pure(Option.empty[NetworkStatus]))(_.get.map(Some(_)))
        latestFrameRef = AtomicReference[RenderFrame](initialFrame)
        latestNetRef = AtomicReference[Option[NetworkStatus]](initialNet)
        vfxEvents = new ConcurrentLinkedQueue[GameEvent]()
        closed <- Deferred[F, Unit]
        mirrorFiber <- async.start(
          engine.snapshots.discrete
            .evalMap(frame => async.delay(latestFrameRef.set(frame)))
            .compile
            .drain,
        )
        netMirrorFiber <- networkStatus match
          case None =>
            async.start(async.unit)
          case Some(netSignal) =>
            async.start(
              netSignal.discrete
                .evalMap(st => async.delay(latestNetRef.set(Some(st))))
                .compile
                .drain,
            )
        vfxFiber <- async.start(
          engine.events
            .subscribe(EventTopicBuffer)
            .evalMap: evt =>
              if evt.tag == GameEvent.TagWeaponFired || evt.tag == GameEvent.TagProjectileImpacted then
                async.delay(vfxEvents.add(evt)).void
              else async.unit
            .compile
            .drain,
        )
        _ <- async.delay(
          startJavaFxWindow(
            latestFrameRef = latestFrameRef,
            latestNetRef = latestNetRef,
            vfxEvents = vfxEvents,
            rules = rules,
            controlledPlayer = controlledPlayer,
            tickDurationNanos = tickDurationNanos,
            initialCamera = initialCamera,
            windowTitle = windowTitle,
            submitCommand = cmd => dispatcher.unsafeRunAndForget(submitCommand(cmd)),
            onWindowClosed = () => dispatcher.unsafeRunAndForget(closed.complete(()).void),
          ),
        )
        _ <- closed.get
        _ <- vfxFiber.cancel
        _ <- netMirrorFiber.cancel
        _ <- mirrorFiber.cancel
      yield ()
  end run

  private def startJavaFxWindow(
    latestFrameRef: AtomicReference[RenderFrame],
    latestNetRef: AtomicReference[Option[NetworkStatus]],
    vfxEvents: ConcurrentLinkedQueue[GameEvent],
    rules: GameRules,
    controlledPlayer: PlayerId,
    tickDurationNanos: Long,
    initialCamera: Camera,
    windowTitle: String,
    submitCommand: PlayerCommand => Unit,
    onWindowClosed: () => Unit,
  ): Unit =
    Platform.startup: () =>
      val stage: Stage = new Stage()
      stage.setTitle(windowTitle)

      val canvas: Canvas = new Canvas(InitialWidth, InitialHeight)
      val root: StackPane = new StackPane(canvas)
      val scene: Scene = new Scene(root, InitialWidth, InitialHeight)

      canvas.widthProperty().nn.bind(root.widthProperty())
      canvas.heightProperty().nn.bind(root.heightProperty())

      var camera: Camera = initialCamera
      var selected: Set[EntityId] = Set.empty
      var attackMoveArmed: Boolean = false
      var fogEnabled: Boolean = true
      var tracers: Vector[VisualTracer] = Vector.empty
      var splashes: Vector[VisualSplash] = Vector.empty
      var dragStartScreen: Option[(Double, Double)] = None
      var dragCurrentScreen: Option[(Double, Double)] = None
      var panLastScreen: Option[(Double, Double)] = None
      val pressedKeys = scala.collection.mutable.HashSet.empty[KeyCode]
      var lastFrameNanos: Long = System.nanoTime()
      var smoothedFps: Double = InitialFps

      scene.setOnKeyPressed: event =>
        Option(event.getCode).foreach: key =>
          pressedKeys += key
          if key == KeyCode.S && selected.nonEmpty then
            attackMoveArmed = false
            val tick: Tick = latestFrameRef.get().nn.current.tick
            submitCommand(PlayerCommand(tick, controlledPlayer, CommandPayload.StopUnits(selected.toVector)))
          else if key == KeyCode.A && selected.nonEmpty then
            attackMoveArmed = true
          else if key == KeyCode.F then
            fogEnabled = !fogEnabled
          else if key == KeyCode.ESCAPE then
            attackMoveArmed = false
          else if key == KeyCode.T && selected.nonEmpty then
            val state: GameState = latestFrameRef.get().nn.current
            selected.foreach: id =>
              for
                base <- state.entityOf(id)
                spec <- rules.specOf(base.kind)
                unitKind <- spec.trainableKinds.headOption
                if base.owner == controlledPlayer
              do
                submitCommand(PlayerCommand(state.tick, controlledPlayer, CommandPayload.TrainUnit(id, unitKind)))

      scene.setOnKeyReleased: event =>
        Option(event.getCode).foreach(pressedKeys -= _)

      canvas.setOnScroll: (event: ScrollEvent) =>
        val factor: Double = if event.getDeltaY > 0.0 then ZoomInFactor else ZoomOutFactor
        camera = camera.zoomAt(factor, event.getX, event.getY)

      canvas.setOnMousePressed: (event: MouseEvent) =>
        event.getButton match
          case MouseButton.PRIMARY =>
            if attackMoveArmed && selected.nonEmpty then
              val frame: RenderFrame = latestFrameRef.get().nn
              val (wx, wy) = camera.screenToWorld(event.getX, event.getY)
              val target: Vec2 = Vec2(doubleToFixed(wx), doubleToFixed(wy))
              submitCommand(
                PlayerCommand(
                  tick = frame.current.tick,
                  playerId = controlledPlayer,
                  payload = CommandPayload.IssueOrder(selected.toVector, UnitOrder.AttackMove(target), queued = event.isShiftDown),
                ),
              )
              attackMoveArmed = false
            else
              dragStartScreen = Some((event.getX, event.getY))
              dragCurrentScreen = Some((event.getX, event.getY))
          case MouseButton.MIDDLE =>
            panLastScreen = Some((event.getX, event.getY))
          case MouseButton.SECONDARY =>
            attackMoveArmed = false
            if selected.nonEmpty then
              val frame: RenderFrame = latestFrameRef.get().nn
              val (wx, wy) = camera.screenToWorld(event.getX, event.getY)
              val tick: Tick = frame.current.tick
              val clickedEnemy: Option[EntityId] = findEnemyAt(wx, wy, frame.current, controlledPlayer)
              val clickedResource: Option[EntityId] = findResourceAt(wx, wy, frame.current)
              val order: UnitOrder =
                clickedEnemy.map(UnitOrder.Attack(_))
                  .orElse(clickedResource.map(UnitOrder.Gather(_)))
                  .getOrElse(UnitOrder.MoveTo(Vec2(doubleToFixed(wx), doubleToFixed(wy))))
              submitCommand(
                PlayerCommand(
                  tick = tick,
                  playerId = controlledPlayer,
                  payload = CommandPayload.IssueOrder(selected.toVector, order, queued = event.isShiftDown),
                ),
              )
          case _ => ()

      canvas.setOnMouseDragged: (event: MouseEvent) =>
        event.getButton match
          case MouseButton.PRIMARY =>
            dragCurrentScreen = Some((event.getX, event.getY))
          case MouseButton.MIDDLE =>
            panLastScreen.foreach: (lastX, lastY) =>
              camera = camera.panByPixels(event.getX - lastX, event.getY - lastY)
            panLastScreen = Some((event.getX, event.getY))
          case _ => ()

      canvas.setOnMouseReleased: (event: MouseEvent) =>
        event.getButton match
          case MouseButton.PRIMARY =>
            (dragStartScreen, dragCurrentScreen) match
              case (Some((x0, y0)), Some((x1, y1))) =>
                val frame: RenderFrame = latestFrameRef.get().nn
                val dx: Double = math.abs(x1 - x0)
                val dy: Double = math.abs(y1 - y0)
                val newSelection: Set[EntityId] =
                  if dx < DragThresholdPx && dy < DragThresholdPx then
                    selectSingleAt(x1, y1, camera, frame, controlledPlayer)
                  else
                    selectInBox(x0, y0, x1, y1, camera, frame, controlledPlayer)
                selected = if event.isShiftDown then selected ++ newSelection else newSelection
              case _ => ()
            dragStartScreen = None
            dragCurrentScreen = None
          case MouseButton.MIDDLE =>
            panLastScreen = None
          case _ => ()

      val timer: AnimationTimer = new AnimationTimer:
        override def handle(now: Long): Unit =
          val dtNanos: Long = now - lastFrameNanos
          lastFrameNanos = now
          if dtNanos > 0L then
            val instantFps: Double = NanosPerSecond / dtNanos.toDouble
            smoothedFps = smoothedFps + (instantFps - smoothedFps) * FpsSmoothing

          if pressedKeys.contains(KeyCode.W) || pressedKeys.contains(KeyCode.UP) then
            camera = camera.panByTiles(0.0, -KeyboardPanSpeedTiles)
          if (pressedKeys.contains(KeyCode.S) && selected.isEmpty) || pressedKeys.contains(KeyCode.DOWN) then
            camera = camera.panByTiles(0.0, KeyboardPanSpeedTiles)
          if (pressedKeys.contains(KeyCode.A) && selected.isEmpty) || pressedKeys.contains(KeyCode.LEFT) then
            camera = camera.panByTiles(-KeyboardPanSpeedTiles, 0.0)
          if pressedKeys.contains(KeyCode.D) || pressedKeys.contains(KeyCode.RIGHT) then
            camera = camera.panByTiles(KeyboardPanSpeedTiles, 0.0)

          val frame: RenderFrame = latestFrameRef.get().nn
          selected = selected.filter(id => frame.current.entities.contains(id.value))
          val nowSys: Long = System.nanoTime()
          val alpha: Double = Interpolation.computeAlpha(nowSys, frame.tickTimeNanos, tickDurationNanos)

          Iterator.continually(Option(vfxEvents.poll())).takeWhile(_.isDefined).flatten.foreach:
            case GameEvent.WeaponFired(_, _, from, to) =>
              tracers = tracers :+ VisualTracer(from.x.toDouble, from.y.toDouble, to.x.toDouble, to.y.toDouble, nowSys + TracerLifetimeNanos)
            case GameEvent.ProjectileImpacted(pos, splashRadius) if splashRadius.isPositive =>
              splashes = splashes :+ VisualSplash(pos.x.toDouble, pos.y.toDouble, splashRadius.toDouble, nowSys + SplashLifetimeNanos)
            case _ => ()

          tracers = tracers.filter(_.expiresAt > nowSys)
          splashes = splashes.filter(_.expiresAt > nowSys)

          val netStatusOpt: Option[NetworkStatus] = latestNetRef.get().nn
          val gc: GraphicsContext = canvas.getGraphicsContext2D.nn
          renderScene(
            gc = gc,
            width = canvas.getWidth,
            height = canvas.getHeight,
            camera = camera,
            frame = frame,
            rules = rules,
            controlledPlayer = controlledPlayer,
            alpha = alpha,
            selected = selected,
            dragBox = dragStartScreen.zip(dragCurrentScreen),
            tracers = tracers,
            splashes = splashes,
            fogEnabled = fogEnabled,
            attackMoveArmed = attackMoveArmed,
            fps = smoothedFps,
            networkStatus = netStatusOpt,
          )
        end handle

      stage.setOnHidden: _ =>
        timer.stop()
        onWindowClosed()

      stage.setScene(scene)
      stage.show()
      timer.start()
  end startJavaFxWindow

  private def renderScene(
    gc: GraphicsContext,
    width: Double,
    height: Double,
    camera: Camera,
    frame: RenderFrame,
    rules: GameRules,
    controlledPlayer: PlayerId,
    alpha: Double,
    selected: Set[EntityId],
    dragBox: Option[((Double, Double), (Double, Double))],
    tracers: Vector[VisualTracer],
    splashes: Vector[VisualSplash],
    fogEnabled: Boolean,
    attackMoveArmed: Boolean,
    fps: Double,
    networkStatus: Option[NetworkStatus],
  ): Unit =
    gc.setFill(BlockedColor)
    gc.fillRect(0.0, 0.0, width, height)

    val visionOpt: Option[VisionGrid] =
      if fogEnabled then frame.current.fogOfWar.get(controlledPlayer.value) else None

    drawMap(gc, width, height, camera, rules.map)
    drawOrderLines(gc, camera, frame, alpha, selected)
    drawEntities(gc, camera, frame, rules, controlledPlayer, visionOpt, alpha, selected)
    drawCombatVfx(gc, camera, frame.current, tracers, splashes)
    visionOpt.foreach(drawFogOfWar(gc, width, height, camera, _))

    dragBox.foreach:
      case ((x0, y0), (x1, y1)) =>
        val minX: Double = math.min(x0, x1)
        val minY: Double = math.min(y0, y1)
        val boxW: Double = math.abs(x1 - x0)
        val boxH: Double = math.abs(y1 - y0)
        gc.setFill(SelectionBoxFill)
        gc.fillRect(minX, minY, boxW, boxH)
        gc.setStroke(SelectionColor)
        gc.setLineWidth(OrderLineWidth)
        gc.strokeRect(minX, minY, boxW, boxH)

    drawHud(gc, width, frame.current, controlledPlayer, selected.size, fogEnabled, attackMoveArmed, fps, networkStatus)
    networkStatus.foreach(drawNetworkOverlay(gc, width, height, _))

    frame.current.winner.foreach: winner =>
      gc.setFill(HudBgColor)
      gc.fillRect(0.0, height / 2.0 - 40.0, width, 80.0)
      gc.setFill(if winner == controlledPlayer then SelectionColor else Player2Color)
      gc.setFont(BannerFont)
      val msg: String = if winner == controlledPlayer then "VICTORY!" else s"DEFEAT (Player ${winner.value} Wins)"
      gc.fillText(msg, width / 2.0 - 120.0, height / 2.0 + 10.0)
  end renderScene

  private def drawMap(
    gc: GraphicsContext,
    width: Double,
    height: Double,
    camera: Camera,
    map: StaticMap,
  ): Unit =
    val (minWx, minWy) = camera.screenToWorld(0.0, 0.0)
    val (maxWx, maxWy) = camera.screenToWorld(width, height)
    val startX: Int = math.max(0, math.floor(minWx).toInt)
    val endX: Int = math.min(map.width - 1, math.ceil(maxWx).toInt)
    val startY: Int = math.max(0, math.floor(minWy).toInt)
    val endY: Int = math.min(map.height - 1, math.ceil(maxWy).toInt)
    val tilePx: Double = camera.pixelsPerTile

    var ty: Int = startY
    while ty <= endY do
      var tx: Int = startX
      while tx <= endX do
        val tile = map.tiles(map.indexOf(tx, ty))
        val (sx, sy) = camera.worldToScreen(tx.toDouble, ty.toDouble)
        val fill: Color = (tile.terrain.tag: @switch) match
          case TerrainKind.TagWalkable    => WalkableColor
          case TerrainKind.TagUnbuildable => UnbuildableColor
          case TerrainKind.TagBlocked     => BlockedColor
          case other                      => throw IllegalStateException(s"Unhandled TerrainKind tag: $other")
        gc.setFill(fill)
        gc.fillRect(sx, sy, tilePx, tilePx)
        gc.setStroke(GridLineColor)
        gc.setLineWidth(GridLineWidth)
        gc.strokeRect(sx, sy, tilePx, tilePx)
        tx += 1
      ty += 1
  end drawMap

  private def drawOrderLines(
    gc: GraphicsContext,
    camera: Camera,
    frame: RenderFrame,
    alpha: Double,
    selected: Set[EntityId],
  ): Unit =
    gc.setStroke(OrderLineColor)
    gc.setFill(OrderLineColor)
    gc.setLineWidth(OrderLineWidth)

    selected.foreach: id =>
      for
        base <- frame.current.entities.get(id.value)
        queue <- frame.current.orders.get(id.value)
        if !queue.isEmpty
      do
        val (startWx, startWy) = Interpolation.interpolatedPosition(id.value, base, frame, alpha)
        var (prevSx, prevSy) = camera.worldToScreen(startWx, startWy)
        queue.orders.foreach:
          case UnitOrder.MoveTo(target) =>
            gc.setStroke(OrderLineColor)
            gc.setFill(OrderLineColor)
            val (nextSx, nextSy) = camera.worldToScreen(target.x.toDouble, target.y.toDouble)
            gc.strokeLine(prevSx, prevSy, nextSx, nextSy)
            gc.fillOval(nextSx - WaypointRadiusPx, nextSy - WaypointRadiusPx, WaypointRadiusPx * 2.0, WaypointRadiusPx * 2.0)
            prevSx = nextSx
            prevSy = nextSy
          case UnitOrder.AttackMove(target) =>
            gc.setStroke(AttackOrderLineColor)
            gc.setFill(AttackOrderLineColor)
            val (nextSx, nextSy) = camera.worldToScreen(target.x.toDouble, target.y.toDouble)
            gc.strokeLine(prevSx, prevSy, nextSx, nextSy)
            gc.fillOval(nextSx - WaypointRadiusPx, nextSy - WaypointRadiusPx, WaypointRadiusPx * 2.0, WaypointRadiusPx * 2.0)
            prevSx = nextSx
            prevSy = nextSy
          case UnitOrder.Attack(targetId) =>
            frame.current.entityOf(targetId).foreach: targetBase =>
              gc.setStroke(AttackOrderLineColor)
              val (nextSx, nextSy) = camera.worldToScreen(targetBase.transform.position.x.toDouble, targetBase.transform.position.y.toDouble)
              gc.strokeLine(prevSx, prevSy, nextSx, nextSy)
              prevSx = nextSx
              prevSy = nextSy
          case UnitOrder.Stop | UnitOrder.Gather(_) | UnitOrder.Build(_, _) => ()
  end drawOrderLines

  private def drawEntities(
    gc: GraphicsContext,
    camera: Camera,
    frame: RenderFrame,
    rules: GameRules,
    controlledPlayer: PlayerId,
    visionOpt: Option[VisionGrid],
    alpha: Double,
    selected: Set[EntityId],
  ): Unit =
    frame.current.entities.foreach: (rawId, base) =>
      val isHostile: Boolean = !base.owner.isNeutral && base.owner != controlledPlayer
      val visibleToPlayer: Boolean =
        !isHostile || visionOpt.forall(v => v.isVisible(base.transform.position.x.floorInt, base.transform.position.y.floorInt))
      if visibleToPlayer then
        val entityId: EntityId = EntityId(rawId)
        val (wx, wy) = Interpolation.interpolatedPosition(rawId, base, frame, alpha)
        val (sx, sy) = camera.worldToScreen(wx, wy)
        val radiusPx: Double = base.transform.radius.toDouble * camera.pixelsPerTile
        val isSelected: Boolean = selected.contains(entityId)

        if isSelected then
          val ringR: Double = radiusPx + SelectionRingExpandPx
          gc.setStroke(SelectionColor)
          gc.setLineWidth(SelectionStrokeWidth)
          gc.strokeOval(sx - ringR, sy - ringR, ringR * 2.0, ringR * 2.0)

        val unitColor: Color = base.owner.value match
          case 1 => Player1Color
          case 2 => Player2Color
          case _ => NeutralColor

        frame.current.resources.get(rawId) match
          case Some(resNode) =>
            val resColor: Color = (resNode.kind.tag: @switch) match
              case ResourceKind.TagMinerals => MineralColor
              case ResourceKind.TagGas      => GasColor
              case other                    => throw IllegalStateException(s"Unhandled ResourceKind tag: $other")
            gc.setFill(resColor)
            val xs: Array[Double] = Array(sx, sx + radiusPx, sx, sx - radiusPx)
            val ys: Array[Double] = Array(sy - radiusPx, sy, sy + radiusPx, sy)
            gc.fillPolygon(xs, ys, DiamondVertices)

          case None =>
            val specOpt: Option[UnitSpec] = rules.specOf(base.kind)
            val isBuilding: Boolean = specOpt.exists(_.isBuilding)
            val isAir: Boolean = specOpt.exists(_.layer == MovementLayer.Air)

            if isBuilding then
              val sidePx: Double = specOpt.map(_.footprintTiles.toDouble * camera.pixelsPerTile).getOrElse(radiusPx * 2.0)
              val halfSide: Double = sidePx / 2.0
              val underBuild: Boolean = frame.current.underConstruction.contains(rawId)
              gc.setFill(if underBuild then unitColor.deriveColor(0.0, 1.0, 0.55, 0.7) else unitColor.deriveColor(0.0, 0.8, 0.7, 1.0))
              gc.fillRect(sx - halfSide, sy - halfSide, sidePx, sidePx)
              gc.setStroke(if isSelected then SelectionColor else BuildingStrokeColor)
              gc.setLineWidth(if isSelected then SelectionStrokeWidth else OrderLineWidth)
              gc.strokeRect(sx - halfSide, sy - halfSide, sidePx, sidePx)

              frame.current.vitals.get(rawId).foreach: vitals =>
                if vitals.hp < vitals.maxHp || isSelected then
                  val ratio: Double = if vitals.maxHp.isPositive then vitals.hp.toDouble / vitals.maxHp.toDouble else 0.0
                  drawProgressBar(gc, sx - halfSide, sy - halfSide - HpBarOffsetPx, sidePx, ratio, HpFgColor)

              frame.current.underConstruction.get(rawId).foreach: c =>
                val pct: Double = if c.totalTicks > 0 then 1.0 - (c.ticksRemaining.toDouble / c.totalTicks.toDouble) else 1.0
                drawProgressBar(gc, sx - halfSide, sy + halfSide + 3.0, sidePx, pct, ConstructionBarColor)

              frame.current.producers.get(rawId).flatMap(_.items.headOption).foreach: item =>
                val pct: Double = if item.totalTicks > 0 then 1.0 - (item.ticksRemaining.toDouble / item.totalTicks.toDouble) else 1.0
                drawProgressBar(gc, sx - halfSide, sy + halfSide + 3.0, sidePx, pct, ProductionBarColor)
            else
              gc.setFill(unitColor)
              if isAir then
                val xs: Array[Double] = Array(sx, sx + radiusPx, sx, sx - radiusPx)
                val ys: Array[Double] = Array(sy - radiusPx, sy, sy + radiusPx, sy)
                gc.fillPolygon(xs, ys, DiamondVertices)
              else
                gc.fillOval(sx - radiusPx, sy - radiusPx, radiusPx * 2.0, radiusPx * 2.0)

              frame.current.harvesters.get(rawId).foreach: h =>
                if h.carryingAmount > 0 then
                  val dotR: Double = radiusPx * 0.45
                  gc.setFill(CargoColor)
                  gc.fillOval(sx - dotR, sy - dotR, dotR * 2.0, dotR * 2.0)

              frame.current.vitals.get(rawId).foreach: vitals =>
                if isSelected || vitals.hp < vitals.maxHp then
                  val ratio: Double =
                    if vitals.maxHp.isPositive then vitals.hp.toDouble / vitals.maxHp.toDouble else 0.0
                  val barW: Double = radiusPx * 2.2
                  val barX: Double = sx - (barW / 2.0)
                  val barY: Double = sy - radiusPx - HpBarOffsetPx
                  drawProgressBar(gc, barX, barY, barW, ratio, HpFgColor)
  end drawEntities

  private def drawCombatVfx(
    gc: GraphicsContext,
    camera: Camera,
    state: GameState,
    tracers: Vector[VisualTracer],
    splashes: Vector[VisualSplash],
  ): Unit =
    gc.setStroke(TracerColor)
    gc.setLineWidth(OrderLineWidth)
    tracers.foreach: t =>
      val (x0, y0) = camera.worldToScreen(t.fromX, t.fromY)
      val (x1, y1) = camera.worldToScreen(t.toX, t.toY)
      gc.strokeLine(x0, y0, x1, y1)

    gc.setFill(ProjectileColor)
    state.projectiles.values.foreach: proj =>
      val (sx, sy) = camera.worldToScreen(proj.position.x.toDouble, proj.position.y.toDouble)
      gc.fillOval(sx - ProjectileRadiusPx, sy - ProjectileRadiusPx, ProjectileRadiusPx * 2.0, ProjectileRadiusPx * 2.0)

    gc.setStroke(SplashColor)
    gc.setLineWidth(SelectionStrokeWidth)
    splashes.foreach: s =>
      val (sx, sy) = camera.worldToScreen(s.x, s.y)
      val rPx: Double = s.radiusTiles * camera.pixelsPerTile
      gc.strokeOval(sx - rPx, sy - rPx, rPx * 2.0, rPx * 2.0)
  end drawCombatVfx

  private def drawFogOfWar(
    gc: GraphicsContext,
    width: Double,
    height: Double,
    camera: Camera,
    vision: VisionGrid,
  ): Unit =
    val (minWx, minWy) = camera.screenToWorld(0.0, 0.0)
    val (maxWx, maxWy) = camera.screenToWorld(width, height)
    val startX: Int = math.max(0, math.floor(minWx).toInt)
    val endX: Int = math.min(vision.width - 1, math.ceil(maxWx).toInt)
    val startY: Int = math.max(0, math.floor(minWy).toInt)
    val endY: Int = math.min(vision.height - 1, math.ceil(maxWy).toInt)
    val tilePx: Double = camera.pixelsPerTile

    var ty: Int = startY
    while ty <= endY do
      var tx: Int = startX
      while tx <= endX do
        val vis: Byte = vision.visibilityAt(tx, ty)
        if vis != VisionGrid.Visible then
          val (sx, sy) = camera.worldToScreen(tx.toDouble, ty.toDouble)
          gc.setFill(if vis == VisionGrid.Unexplored then UnexploredFogColor else ShroudFogColor)
          gc.fillRect(sx, sy, tilePx, tilePx)
        tx += 1
      ty += 1
  end drawFogOfWar

  private def drawProgressBar(
    gc: GraphicsContext,
    x: Double,
    y: Double,
    width: Double,
    ratio: Double,
    fgColor: Color,
  ): Unit =
    gc.setFill(HpBgColor)
    gc.fillRect(x, y, width, HpBarHeightPx)
    gc.setFill(fgColor)
    gc.fillRect(x, y, width * math.max(0.0, math.min(1.0, ratio)), HpBarHeightPx)
  end drawProgressBar

  private def findResourceAt(wx: Double, wy: Double, state: GameState): Option[EntityId] =
    state.resources.keysIterator
      .flatMap(id => state.entities.get(id).map(id -> _))
      .collect:
        case (id, base) =>
          val dx: Double = base.transform.position.x.toDouble - wx
          val dy: Double = base.transform.position.y.toDouble - wy
          val pickR: Double = base.transform.radius.toDouble + ClickSelectPaddingTiles
          (id, dx * dx + dy * dy, pickR * pickR)
      .filter((_, distSq, rSq) => distSq <= rSq)
      .minByOption((_, distSq, _) => distSq)
      .map((id, _, _) => EntityId(id))
  end findResourceAt

  private def findEnemyAt(wx: Double, wy: Double, state: GameState, player: PlayerId): Option[EntityId] =
    state.entities.iterator
      .collect:
        case (id, base) if !base.owner.isNeutral && base.owner != player =>
          val dx: Double = base.transform.position.x.toDouble - wx
          val dy: Double = base.transform.position.y.toDouble - wy
          val pickR: Double = base.transform.radius.toDouble + ClickSelectPaddingTiles
          (id, dx * dx + dy * dy, pickR * pickR)
      .filter((_, distSq, rSq) => distSq <= rSq)
      .minByOption((_, distSq, _) => distSq)
      .map((id, _, _) => EntityId(id))
  end findEnemyAt

  private def drawHud(
    gc: GraphicsContext,
    width: Double,
    state: GameState,
    controlledPlayer: PlayerId,
    selectedCount: Int,
    fogEnabled: Boolean,
    attackMoveArmed: Boolean,
    fps: Double,
    networkStatus: Option[NetworkStatus],
  ): Unit =
    gc.setFill(HudBgColor)
    gc.fillRect(0.0, 0.0, width, HudBarHeight)
    gc.setFill(HudTextColor)
    gc.setFont(HudFont)
    val econText: String = state.playerOf(controlledPlayer) match
      case Some(p) => s"P${controlledPlayer.value}  Min: ${p.minerals}  Gas: ${p.gas}  Sup: ${p.supplyUsed}/${p.supplyCap}"
      case None    => s"P${controlledPlayer.value}"
    val modeTag: String = if attackMoveArmed then " [A-MOVE]" else ""
    val fogTag: String = if fogEnabled then "Fog:ON" else "Fog:OFF"
    val netTag: String = networkStatus.fold("")(st => s"  ${formatNetBadge(st)}")
    val hudText: String =
      s"$econText  |  Tick: ${state.tick.value}  FPS: ${fps.toInt}  Sel: $selectedCount$modeTag  $fogTag$netTag  |  A+LMB: A-Move  RMB: Act  F: Fog  T: Train"
    gc.fillText(hudText, HudTextX, HudTextY)
  end drawHud

  private def formatNetBadge(status: NetworkStatus): String =
    (status.tag: @switch) match
      case NetworkStatus.TagConnecting     => "[NET: CONNECTING]"
      case NetworkStatus.TagInLobby        => "[NET: LOBBY]"
      case NetworkStatus.TagRunning        => "[NET: SYNC]"
      case NetworkStatus.TagWaitingForTurn => s"[NET: WAIT T${status.asInstanceOf[NetworkStatus.WaitingForTurn].tick.value}]"
      case NetworkStatus.TagDesynced       => "[NET: DESYNC!]"
      case NetworkStatus.TagDisconnected   => "[NET: DISCONNECTED]"
      case other                           => throw IllegalStateException(s"Unhandled NetworkStatus tag: $other")
  end formatNetBadge

  private def drawNetworkOverlay(
    gc: GraphicsContext,
    width: Double,
    height: Double,
    status: NetworkStatus,
  ): Unit =
    val overlayOpt: Option[(String, Color)] = (status.tag: @switch) match
      case NetworkStatus.TagWaitingForTurn =>
        val waitTick: Long = status.asInstanceOf[NetworkStatus.WaitingForTurn].tick.value
        Some((s"Waiting for opponent (tick $waitTick)...", WarningColor))
      case NetworkStatus.TagDesynced =>
        val desyncTick: Long = status.asInstanceOf[NetworkStatus.Desynced].tick.value
        Some((s"DESYNC DETECTED at tick $desyncTick", Player2Color))
      case NetworkStatus.TagDisconnected =>
        val reason: String = status.asInstanceOf[NetworkStatus.Disconnected].reason
        Some((s"DISCONNECTED: $reason", Player2Color))
      case NetworkStatus.TagConnecting | NetworkStatus.TagInLobby | NetworkStatus.TagRunning =>
        None
      case other =>
        throw IllegalStateException(s"Unhandled NetworkStatus tag: $other")

    overlayOpt.foreach: (text, color) =>
      val centerY: Double = height / 2.0
      gc.setFill(HudBgColor)
      gc.fillRect(0.0, centerY - OverlayBannerHalfH, width, OverlayBannerH)
      gc.setFill(color)
      gc.setFont(OverlayFont)
      gc.fillText(text, math.max(HudTextX, width / 2.0 - OverlayTextOffsetX), centerY + OverlayTextOffsetY)
  end drawNetworkOverlay

  private def selectSingleAt(
    sx: Double,
    sy: Double,
    camera: Camera,
    frame: RenderFrame,
    player: PlayerId,
  ): Set[EntityId] =
    val (wx, wy) = camera.screenToWorld(sx, sy)
    val hit: Option[EntityId] =
      frame.current.entities.iterator
        .collect:
          case (id, base) if base.owner == player =>
            val dx: Double = base.transform.position.x.toDouble - wx
            val dy: Double = base.transform.position.y.toDouble - wy
            val distSq: Double = dx * dx + dy * dy
            val pickR: Double = base.transform.radius.toDouble + ClickSelectPaddingTiles
            (id, distSq, pickR * pickR)
        .filter((_, distSq, rSq) => distSq <= rSq)
        .minByOption((_, distSq, _) => distSq)
        .map((id, _, _) => EntityId(id))
    hit.toSet
  end selectSingleAt

  private def selectInBox(
    x0: Double,
    y0: Double,
    x1: Double,
    y1: Double,
    camera: Camera,
    frame: RenderFrame,
    player: PlayerId,
  ): Set[EntityId] =
    val (wx0, wy0) = camera.screenToWorld(math.min(x0, x1), math.min(y0, y1))
    val (wx1, wy1) = camera.screenToWorld(math.max(x0, x1), math.max(y0, y1))
    frame.current.entities.iterator
      .collect:
        case (id, base)
            if base.owner == player &&
              base.transform.position.x.toDouble >= wx0 &&
              base.transform.position.x.toDouble <= wx1 &&
              base.transform.position.y.toDouble >= wy0 &&
              base.transform.position.y.toDouble <= wy1 =>
          EntityId(id)
      .toSet
  end selectInBox

  private def doubleToFixed(value: Double): Fixed =
    Fixed.fromRaw(math.round(value * FixedScaleDouble))
  end doubleToFixed

end JavaFxClient
