package bluesky.renderer

import bluesky.core.math.Vec2
import bluesky.core.model.*
import bluesky.core.sim.{ CommandPayload, GameEvent, PlayerCommand, Reducer }
import bluesky.core.world.{ StaticMap, VisionGrid }
import bluesky.engine.{ NetworkStatus, RenderFrame, SimulationEngine }
import bluesky.ui.*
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
import javafx.scene.text.{ Font, FontWeight }
import javafx.stage.Stage
import scala.annotation.switch
import scala.collection.immutable.IntMap

/** Hardware-accelerated JavaFX 2D RTS client reading lock-free `RenderFrame` snapshots from CE3. */
object JavaFxClient:
  private inline val DefaultWindowTitle = "BlueSky RTS"
  inline val InitialWidth = 1200.0
  inline val InitialHeight = 820.0
  private inline val DragThresholdPx = 5.0
  private inline val ZoomInFactor = 1.12
  private inline val ZoomOutFactor = 0.89
  private inline val KeyboardPanTilesPerSec = 26.0
  private inline val MaxFrameDtSec = 0.05
  inline val HudBarHeight = 40.0
  private inline val HudFontSize = 16.0
  private inline val HudHintFontSize = 13.0
  private inline val HudTextX = 14.0
  private inline val HudTextY = 26.0
  private inline val HudSectionGap = 22.0
  private inline val NanosPerSecond = 1_000_000_000.0
  private inline val FpsSmoothing = 0.1
  private inline val InitialFps = 60.0
  private inline val SelectionRingExpandPx = 3.5
  private inline val HpBarHeightPx = 3.5
  private inline val HpBarOffsetPx = 6.0
  private inline val WaypointRadiusPx = 3.0
  private inline val SelectionStrokeWidth = 2.0
  private inline val OrderLineWidth = 1.5
  private inline val EventTopicBuffer = 256
  private inline val TracerLifetimeNanos = 140_000_000L
  private inline val SplashLifetimeNanos = 320_000_000L
  private inline val ToastLifetimeNanos = 2_400_000_000L
  private inline val WaitOverlayGraceNanos = 500_000_000L
  private inline val BannerFontSize = 32.0
  private inline val OverlayFontSize = 22.0
  private inline val OverlayBannerHalfH = 34.0
  private inline val OverlayBannerH = 68.0
  private inline val OverlayTextOffsetX = 240.0
  private inline val OverlayTextOffsetY = 8.0
  private inline val FogToggleDisabledMessage = "Fog toggle is disabled in multiplayer"

  private final case class VisualTracer(fromX: Double, fromY: Double, toX: Double, toY: Double, expiresAt: Long)
  private final case class VisualSplash(
    x: Double,
    y: Double,
    radiusTiles: Double,
    startedAt: Long,
    expiresAt: Long,
  )

  private enum ArmedTargetOrder(val tag: Int):
    case AttackMove extends ArmedTargetOrder(ArmedTargetOrder.AttackMoveTag)
    case Patrol extends ArmedTargetOrder(ArmedTargetOrder.PatrolTag)
  end ArmedTargetOrder

  private object ArmedTargetOrder:
    inline val AttackMoveTag = 0
    inline val PatrolTag = 1
  end ArmedTargetOrder

  private val BlockedColor: Color = Color.rgb(18, 22, 28)
  private val Player1Color: Color = Color.rgb(64, 196, 255)
  private val Player2Color: Color = Color.rgb(255, 92, 92)
  private val NeutralColor: Color = Color.rgb(210, 210, 120)
  private val AttackOrderLineColor: Color = Color.rgb(255, 90, 90, 0.75)
  private val PatrolOrderLineColor: Color = Color.rgb(95, 190, 255, 0.78)
  private val ConstructionBarColor: Color = Color.rgb(255, 196, 64)
  private val ProductionBarColor: Color = Color.rgb(80, 210, 255)
  private val SelectionColor: Color = Color.rgb(80, 255, 120)
  private val SelectionBoxFill: Color = Color.rgb(80, 255, 120, 0.16)
  private val OrderLineColor: Color = Color.rgb(110, 255, 140, 0.65)
  private val GatherRallyLineColor: Color = Color.rgb(115, 242, 255, 0.75)
  private val HudBgColor: Color = Color.rgb(10, 14, 20, 0.94)
  private val HudBorderColor: Color = Color.rgb(72, 92, 120, 0.9)
  private val HudTextColor: Color = Color.rgb(245, 249, 255)
  private val HudHintColor: Color = Color.rgb(195, 210, 232)
  private val HudMineralsColor: Color = Color.rgb(115, 242, 255)
  private val HudGasColor: Color = Color.rgb(120, 255, 168)
  private val HudSupplyOkColor: Color = Color.rgb(255, 255, 255)
  private val HudSupplyFullColor: Color = Color.rgb(255, 115, 105)
  private val HpBgColor: Color = Color.rgb(30, 30, 30)
  private val HpFgColor: Color = Color.rgb(80, 220, 100)
  private val HudFont: Font = Font.font("Monospaced", FontWeight.BOLD, HudFontSize)
  private val HudHintFont: Font = Font.font("Monospaced", FontWeight.BOLD, HudHintFontSize)
  private val BannerFont: Font = Font.font("Monospaced", FontWeight.BOLD, BannerFontSize)
  private val OverlayFont: Font = Font.font("Monospaced", FontWeight.BOLD, OverlayFontSize)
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
    // Sequential so commands reach `submitCommand` in exactly the order the player issued them.
    Dispatcher.sequential[F].use: dispatcher =>
      for
        spriteKinds <- async.delay(SpriteKind.resolveAll(rules, SpriteKind.DefaultCatalog))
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
              val relevant: Boolean =
                evt.tag == GameEvent.WeaponFiredTag ||
                  evt.tag == GameEvent.ProjectileImpactedTag ||
                  evt.tag == GameEvent.InsufficientResourcesTag ||
                  evt.tag == GameEvent.SupplyBlockedTag ||
                  evt.tag == GameEvent.TechPrerequisiteMissingTag ||
                  evt.tag == GameEvent.PlacementBlockedTag
              if relevant then async.delay(vfxEvents.add(evt)).void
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
            spriteKinds = spriteKinds,
            controlledPlayer = controlledPlayer,
            tickDurationNanos = tickDurationNanos,
            initialCamera = initialCamera,
            windowTitle = windowTitle,
            allowFogToggle = networkStatus.isEmpty,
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
    spriteKinds: IntMap[SpriteKind],
    controlledPlayer: PlayerId,
    tickDurationNanos: Long,
    initialCamera: Camera,
    windowTitle: String,
    allowFogToggle: Boolean,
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
      var controlGroups: ControlGroups = ControlGroups.Empty
      var lastGroupTap: Option[(Int, Long)] = None
      var minimapDragging: Boolean = false
      var armedTargetOrder: Option[ArmedTargetOrder] = None
      var pendingBuildKind: Option[UnitKindId] = None
      var fogEnabled: Boolean = true
      var tracers: Vector[VisualTracer] = Vector.empty
      var splashes: Vector[VisualSplash] = Vector.empty
      var toastState: Option[(String, Long)] = None
      var waitingSinceTick: Option[(Long, Long)] = None
      var cursorScreen: (Double, Double) = (InitialWidth / 2.0, InitialHeight / 2.0)
      var dragStartScreen: Option[(Double, Double)] = None
      var dragCurrentScreen: Option[(Double, Double)] = None
      var panLastScreen: Option[(Double, Double)] = None
      val pressedKeys = scala.collection.mutable.HashSet.empty[KeyCode]
      val headings: HeadingCache = new HeadingCache()
      val textures: MapTextureCache = MapTextureCache.createOnFxThread(rules.map)
      val startNanos: Long = System.nanoTime()
      var lastFrameNanos: Long = startNanos
      var smoothedFps: Double = InitialFps

      def showToast(msg: String): Unit =
        toastState = Some((msg, System.nanoTime() + ToastLifetimeNanos))
      end showToast

      def executeCardAction(action: CardAction, state: GameState, queued: Boolean): Unit =
        (action.tag: @switch) match
          case CardAction.EnterBuildModeTag =>
            val bKind: UnitKindId = action.asInstanceOf[CardAction.EnterBuildMode].buildingKind
            armedTargetOrder = None
            pendingBuildKind = Some(bKind)

          case CardAction.TrainUnitTag =>
            val act: CardAction.TrainUnit = action.asInstanceOf[CardAction.TrainUnit]
            selected.foreach: id =>
              state.entityOf(id).foreach: base =>
                val canTrain: Boolean =
                  base.owner == controlledPlayer &&
                    base.kind == act.buildingKind &&
                    !state.underConstruction.contains(id.value)
                if canTrain then
                  submitCommand(PlayerCommand(state.tick, controlledPlayer, CommandPayload.TrainUnit(id, act.unitKind)))

          case CardAction.ArmAttackMoveTag =>
            if selected.nonEmpty then
              pendingBuildKind = None
              armedTargetOrder = Some(ArmedTargetOrder.AttackMove)

          case CardAction.ArmPatrolTag =>
            if selected.nonEmpty then
              pendingBuildKind = None
              armedTargetOrder = Some(ArmedTargetOrder.Patrol)

          case CardAction.HoldPositionSelectedTag =>
            if selected.nonEmpty then
              armedTargetOrder = None
              pendingBuildKind = None
              submitCommand(
                PlayerCommand(
                  state.tick,
                  controlledPlayer,
                  CommandPayload.IssueOrder(selected.toVector, UnitOrder.HoldPosition, queued = queued),
                ),
              )

          case CardAction.StopSelectedTag =>
            if selected.nonEmpty then
              armedTargetOrder = None
              pendingBuildKind = None
              submitCommand(PlayerCommand(state.tick, controlledPlayer, CommandPayload.StopUnits(selected.toVector)))

          case CardAction.CancelBuildModeTag =>
            pendingBuildKind = None

          case CardAction.CancelProductionTag =>
            val act: CardAction.CancelProduction = action.asInstanceOf[CardAction.CancelProduction]
            val payload: CommandPayload = CommandPayload.CancelProduction(act.buildingId, act.queueIndex)
            submitCommand(PlayerCommand(state.tick, controlledPlayer, payload))

          case other =>
            throw IllegalStateException(s"Unhandled CardAction tag: $other")
      end executeCardAction

      def issueArmedTargetOrder(
        mode: ArmedTargetOrder,
        state: GameState,
        wx: Double,
        wy: Double,
        queued: Boolean,
      ): Unit =
        val visionOpt: Option[VisionGrid] = if fogEnabled then state.fogOfWar.get(controlledPlayer.value) else None
        val target: Vec2 = Vec2(WorldPicking.doubleToFixed(wx), WorldPicking.doubleToFixed(wy))
        val order: UnitOrder = (mode.tag: @switch) match
          case ArmedTargetOrder.AttackMoveTag =>
            WorldPicking
              .findEnemyAt(wx, wy, state, controlledPlayer, visionOpt)
              .map(UnitOrder.Attack(_))
              .getOrElse(UnitOrder.AttackMove(target))
          case ArmedTargetOrder.PatrolTag =>
            UnitOrder.Patrol(target)
          case other =>
            throw IllegalStateException(s"Unhandled ArmedTargetOrder tag: $other")
        submitCommand(
          PlayerCommand(
            tick = state.tick,
            playerId = controlledPlayer,
            payload = CommandPayload.IssueOrder(selected.toVector, order, queued = queued),
          ),
        )
        armedTargetOrder = None
      end issueArmedTargetOrder

      def recallControlGroup(slot: Int, state: GameState, forceCenter: Boolean): Unit =
        controlGroups.recall(slot).foreach: ids =>
          selected = ids
          pendingBuildKind = None
          armedTargetOrder = None
          val nowNs: Long = System.nanoTime()
          val isDoubleTap: Boolean = forceCenter || lastGroupTap.exists: (prevSlot, prevNs) =>
            prevSlot == slot && (nowNs - prevNs) <= ControlGroups.DoubleTapWindowNanos
          lastGroupTap = Some((slot, nowNs))
          if isDoubleTap then
            controlGroups.centroidOf(slot, state).foreach: (cx, cy) =>
              camera = Camera.centeredOn(
                focusX = cx,
                focusY = cy,
                mapWidth = rules.map.width,
                mapHeight = rules.map.height,
                viewportWidth = canvas.getWidth,
                viewportHeight = canvas.getHeight,
                topInsetPx = HudBarHeight,
                pixelsPerTile = camera.pixelsPerTile,
              )
      end recallControlGroup

      scene.setOnKeyPressed: event =>
        Option(event.getCode).foreach: key =>
          pressedKeys += key
          val state: GameState = latestFrameRef.get().nn.current
          if key == KeyCode.F then
            if allowFogToggle then fogEnabled = !fogEnabled
            else showToast(FogToggleDisabledMessage)
          else if key == KeyCode.ESCAPE then
            if armedTargetOrder.isEmpty && pendingBuildKind.isEmpty then
              // Nothing to back out of: ESC falls through to the card (e.g. cancel last production).
              val (_, cardButtons) = CommandCard.buttonsFor(state, rules, controlledPlayer, selected, pendingBuildKind)
              cardButtons
                .find(btn => btn.hotkey == UiKey.Escape && btn.enabled)
                .foreach(btn => executeCardAction(btn.action, state, queued = event.isShiftDown))
            else
              armedTargetOrder = None
              pendingBuildKind = None
          else
            FxKeys.fromKeyCode(key).foreach: uiKey =>
              ControlGroups.slotForKey(uiKey) match
                case Some(slot) =>
                  if event.isControlDown then
                    controlGroups = controlGroups.assign(slot, selected)
                    if selected.nonEmpty then showToast(s"Control Group $slot set (${selected.size})")
                    else showToast(s"Control Group $slot cleared")
                  else if event.isShiftDown then
                    controlGroups = controlGroups.add(slot, selected)
                  else
                    recallControlGroup(slot, state, forceCenter = false)
                case None =>
                  val (_, cardButtons) =
                    CommandCard.buttonsFor(state, rules, controlledPlayer, selected, pendingBuildKind)
                  cardButtons.find(_.hotkey == uiKey) match
                    case Some(btn) =>
                      if btn.enabled then executeCardAction(btn.action, state, queued = event.isShiftDown)
                      else btn.statusNote.foreach(note => showToast(s"${btn.title}: $note"))
                    case None if selected.nonEmpty =>
                      (uiKey.tag: @switch) match
                        case UiKey.ATag =>
                          executeCardAction(CardAction.ArmAttackMove, state, queued = event.isShiftDown)
                        case UiKey.PTag =>
                          executeCardAction(CardAction.ArmPatrol, state, queued = event.isShiftDown)
                        case UiKey.HTag =>
                          executeCardAction(CardAction.HoldPositionSelected, state, queued = event.isShiftDown)
                        case UiKey.STag =>
                          executeCardAction(CardAction.StopSelected, state, queued = event.isShiftDown)
                        case UiKey.TTag =>
                          selected.foreach: id =>
                            for
                              base <- state.entityOf(id)
                              unitKind <- base.spec.trainableKinds.headOption
                              if base.owner == controlledPlayer
                            do
                              submitCommand(
                                PlayerCommand(state.tick, controlledPlayer, CommandPayload.TrainUnit(id, unitKind)),
                              )
                        case _ => ()
                    case None => ()

      scene.setOnKeyReleased: event =>
        Option(event.getCode).foreach(pressedKeys -= _)

      canvas.setOnMouseMoved: (event: MouseEvent) =>
        cursorScreen = (event.getX, event.getY)

      canvas.setOnScroll: (event: ScrollEvent) =>
        val factor: Double = if event.getDeltaY > 0.0 then ZoomInFactor else ZoomOutFactor
        camera = camera.zoomAt(factor, event.getX, event.getY)

      canvas.setOnMousePressed: (event: MouseEvent) =>
        cursorScreen = (event.getX, event.getY)
        val minimapRect: MinimapRect =
          Minimap.layoutFor(canvas.getWidth, canvas.getHeight, rules.map.width, rules.map.height)
        event.getButton match
          case MouseButton.PRIMARY =>
            val frame: RenderFrame = latestFrameRef.get().nn
            val state: GameState = frame.current
            if Minimap.containsPoint(event.getX, event.getY, minimapRect) then
              armedTargetOrder match
                case Some(mode) if selected.nonEmpty =>
                  val (wx, wy) =
                    Minimap.screenToWorld(event.getX, event.getY, minimapRect, rules.map.width, rules.map.height)
                  issueArmedTargetOrder(mode, state, wx, wy, event.isShiftDown)
                case _ =>
                  minimapDragging = true
                  camera = Minimap.jumpCameraTo(
                    event.getX,
                    event.getY,
                    minimapRect,
                    rules.map.width,
                    rules.map.height,
                    canvas.getWidth,
                    canvas.getHeight,
                    camera,
                    HudBarHeight,
                  )
            else
              val groupHit: Option[Int] = ControlGroups.hitTestBar(
                event.getX,
                event.getY,
                canvas.getHeight,
                minimapRect.panelRight,
                controlGroups,
              )
              groupHit match
                case Some(slot) =>
                  recallControlGroup(slot, state, forceCenter = event.getClickCount >= 2)
                case None =>
                  val (_, cardButtons) =
                    CommandCard.buttonsFor(state, rules, controlledPlayer, selected, pendingBuildKind)
                  val cardHit: Option[CardButton] =
                    CommandCard.hitTest(event.getX, event.getY, canvas.getWidth, canvas.getHeight, cardButtons)

                  cardHit match
                    case Some(btn) =>
                      if btn.enabled then executeCardAction(btn.action, state, queued = event.isShiftDown)
                      else btn.statusNote.foreach(note => showToast(s"${btn.title}: $note"))
                    case None
                        if cardButtons.nonEmpty &&
                          CommandCard.containsPoint(event.getX, event.getY, canvas.getWidth, canvas.getHeight) =>
                      ()
                    case None =>
                      pendingBuildKind match
                        case Some(bKind) =>
                          val workerOpt: Option[EntityId] = selected.find: id =>
                            state
                              .entityOf(id)
                              .exists(b => b.owner == controlledPlayer && b.spec.isWorker)
                          (workerOpt, rules.specOf(bKind)) match
                            case (Some(workerId), Some(bSpec)) =>
                              val (wx, wy) = camera.screenToWorld(event.getX, event.getY)
                              val anchor: TileCoord = CommandCard.placementAnchorFor(wx, wy, bSpec.footprintTiles)
                              val canPlace: Boolean =
                                Reducer.canPlaceFootprint(state.dynamicBlocked, rules.map, anchor, bSpec.footprintTiles)
                              if canPlace then
                                submitCommand(
                                  PlayerCommand(
                                    tick = state.tick,
                                    playerId = controlledPlayer,
                                    payload = CommandPayload.PlaceBuilding(workerId, bKind, anchor),
                                  ),
                                )
                                if !event.isShiftDown then pendingBuildKind = None
                              else
                                showToast("Placement blocked!")
                            case _ =>
                              pendingBuildKind = None
                              showToast("Select a Worker to build")
                        case None if armedTargetOrder.isDefined && selected.nonEmpty =>
                          val (wx, wy) = camera.screenToWorld(event.getX, event.getY)
                          issueArmedTargetOrder(armedTargetOrder.get, state, wx, wy, event.isShiftDown)
                        case None =>
                          dragStartScreen = Some((event.getX, event.getY))
                          dragCurrentScreen = Some((event.getX, event.getY))
          case MouseButton.MIDDLE =>
            panLastScreen = Some((event.getX, event.getY))
          case MouseButton.SECONDARY =>
            if pendingBuildKind.isDefined then
              pendingBuildKind = None
            else
              armedTargetOrder = None
              if selected.nonEmpty then
                val frame: RenderFrame = latestFrameRef.get().nn
                val tick: Tick = frame.current.tick
                if Minimap.containsPoint(event.getX, event.getY, minimapRect) then
                  val (wx, wy) =
                    Minimap.screenToWorld(event.getX, event.getY, minimapRect, rules.map.width, rules.map.height)
                  val order: UnitOrder =
                    UnitOrder.MoveTo(Vec2(WorldPicking.doubleToFixed(wx), WorldPicking.doubleToFixed(wy)))
                  submitCommand(
                    PlayerCommand(
                      tick = tick,
                      playerId = controlledPlayer,
                      payload = CommandPayload.IssueOrder(selected.toVector, order, queued = event.isShiftDown),
                    ),
                  )
                else
                  val (wx, wy) = camera.screenToWorld(event.getX, event.getY)
                  val visionOpt: Option[VisionGrid] =
                    if fogEnabled then frame.current.fogOfWar.get(controlledPlayer.value) else None
                  val clickedEnemy: Option[EntityId] =
                    WorldPicking.findEnemyAt(wx, wy, frame.current, controlledPlayer, visionOpt)
                  val clickedResource: Option[EntityId] = WorldPicking.findResourceAt(wx, wy, frame.current)
                  val order: UnitOrder =
                    clickedEnemy.map(UnitOrder.Attack(_))
                      .orElse(clickedResource.map(UnitOrder.Gather(_)))
                      .getOrElse(UnitOrder.MoveTo(Vec2(WorldPicking.doubleToFixed(wx), WorldPicking.doubleToFixed(wy))))
                  submitCommand(
                    PlayerCommand(
                      tick = tick,
                      playerId = controlledPlayer,
                      payload = CommandPayload.IssueOrder(selected.toVector, order, queued = event.isShiftDown),
                    ),
                  )
          case _ => ()

      canvas.setOnMouseDragged: (event: MouseEvent) =>
        cursorScreen = (event.getX, event.getY)
        event.getButton match
          case MouseButton.PRIMARY =>
            if minimapDragging then
              val minimapRect: MinimapRect =
                Minimap.layoutFor(canvas.getWidth, canvas.getHeight, rules.map.width, rules.map.height)
              camera = Minimap.jumpCameraTo(
                event.getX,
                event.getY,
                minimapRect,
                rules.map.width,
                rules.map.height,
                canvas.getWidth,
                canvas.getHeight,
                camera,
                HudBarHeight,
              )
            else if dragStartScreen.isDefined then
              dragCurrentScreen = Some((event.getX, event.getY))
          case MouseButton.MIDDLE =>
            panLastScreen.foreach: (lastX, lastY) =>
              camera = camera.panByPixels(event.getX - lastX, event.getY - lastY)
            panLastScreen = Some((event.getX, event.getY))
          case _ => ()

      canvas.setOnMouseReleased: (event: MouseEvent) =>
        event.getButton match
          case MouseButton.PRIMARY =>
            minimapDragging = false
            (dragStartScreen, dragCurrentScreen) match
              case (Some((x0, y0)), Some((x1, y1))) =>
                val frame: RenderFrame = latestFrameRef.get().nn
                val dx: Double = math.abs(x1 - x0)
                val dy: Double = math.abs(y1 - y0)
                val newSelection: Set[EntityId] =
                  if dx < DragThresholdPx && dy < DragThresholdPx then
                    WorldPicking.selectSingleAt(x1, y1, camera, frame.current, controlledPlayer)
                  else
                    WorldPicking.selectInBox(x0, y0, x1, y1, camera, frame.current, controlledPlayer)
                selected = if event.isShiftDown then selected ++ newSelection else newSelection
                pendingBuildKind = None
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

          val frame: RenderFrame = latestFrameRef.get().nn
          selected = selected.filter(id => frame.current.entities.contains(id.value))
          controlGroups = controlGroups.prune(frame.current.entities)
          if pendingBuildKind.isDefined then
            val hasSelectedWorker: Boolean = selected.exists: id =>
              frame.current
                .entityOf(id)
                .exists(b => b.owner == controlledPlayer && b.spec.isWorker)
            if !hasSelectedWorker then pendingBuildKind = None

          val (cardHeader, cardButtons) =
            CommandCard.buttonsFor(frame.current, rules, controlledPlayer, selected, pendingBuildKind)

          val dtSec: Double = Math.clamp(dtNanos.toDouble / NanosPerSecond, 0.0, MaxFrameDtSec)
          val panStep: Double = KeyboardPanTilesPerSec * dtSec

          val panUp: Boolean =
            (pressedKeys.contains(KeyCode.W) && !cardButtons.exists(_.hotkey == UiKey.W)) ||
              pressedKeys.contains(KeyCode.UP)
          if panUp then
            camera = camera.panByTiles(0.0, -panStep)
          if (pressedKeys.contains(KeyCode.S) && selected.isEmpty) || pressedKeys.contains(KeyCode.DOWN) then
            camera = camera.panByTiles(0.0, panStep)
          if (pressedKeys.contains(KeyCode.A) && selected.isEmpty) || pressedKeys.contains(KeyCode.LEFT) then
            camera = camera.panByTiles(-panStep, 0.0)
          if pressedKeys.contains(KeyCode.D) || pressedKeys.contains(KeyCode.RIGHT) then
            camera = camera.panByTiles(panStep, 0.0)

          camera = camera.clampedToMap(
            rules.map.width,
            rules.map.height,
            canvas.getWidth,
            canvas.getHeight,
            HudBarHeight,
          )

          val nowSys: Long = System.nanoTime()
          val timeSeconds: Double = (nowSys - startNanos).toDouble / NanosPerSecond
          val alpha: Double = Interpolation.computeAlpha(nowSys, frame.tickTimeNanos, tickDurationNanos)

          Iterator.continually(Option(vfxEvents.poll())).takeWhile(_.isDefined).flatten.foreach: evt =>
            (evt.tag: @switch) match
              case GameEvent.WeaponFiredTag =>
                val wf: GameEvent.WeaponFired = evt.asInstanceOf[GameEvent.WeaponFired]
                tracers = tracers :+ VisualTracer(
                  wf.from.x.toDouble,
                  wf.from.y.toDouble,
                  wf.to.x.toDouble,
                  wf.to.y.toDouble,
                  nowSys + TracerLifetimeNanos,
                )
              case GameEvent.ProjectileImpactedTag =>
                val pi: GameEvent.ProjectileImpacted = evt.asInstanceOf[GameEvent.ProjectileImpacted]
                if pi.splashRadius.isPositive then
                  splashes = splashes :+ VisualSplash(
                    pi.position.x.toDouble,
                    pi.position.y.toDouble,
                    pi.splashRadius.toDouble,
                    nowSys,
                    nowSys + SplashLifetimeNanos,
                  )
              case GameEvent.InsufficientResourcesTag =>
                val ir: GameEvent.InsufficientResources = evt.asInstanceOf[GameEvent.InsufficientResources]
                if ir.playerId == controlledPlayer then
                  val resName: String = if ir.kind.tag == ResourceKind.MineralsTag then "Minerals" else "Gas"
                  toastState = Some((s"Not enough $resName!", nowSys + ToastLifetimeNanos))
              case GameEvent.SupplyBlockedTag =>
                val sb: GameEvent.SupplyBlocked = evt.asInstanceOf[GameEvent.SupplyBlocked]
                if sb.playerId == controlledPlayer then
                  toastState = Some(("Supply blocked! Build a Supply Depot", nowSys + ToastLifetimeNanos))
              case GameEvent.TechPrerequisiteMissingTag =>
                val tp: GameEvent.TechPrerequisiteMissing = evt.asInstanceOf[GameEvent.TechPrerequisiteMissing]
                if tp.playerId == controlledPlayer then
                  val reqName: String = rules.specOf(tp.requiredKind).map(_.name).getOrElse("Tech")
                  toastState = Some((s"Requires $reqName!", nowSys + ToastLifetimeNanos))
              case GameEvent.PlacementBlockedTag =>
                val pb: GameEvent.PlacementBlocked = evt.asInstanceOf[GameEvent.PlacementBlocked]
                if pb.playerId == controlledPlayer then
                  toastState = Some(("Cannot build there!", nowSys + ToastLifetimeNanos))
              case _ => ()

          tracers = tracers.filter(_.expiresAt > nowSys)
          splashes = splashes.filter(_.expiresAt > nowSys)
          toastState = toastState.filter(_._2 > nowSys)
          headings.prune(frame.current)

          val netStatusOpt: Option[NetworkStatus] = latestNetRef.get().nn
          val showWaitOverlay: Boolean = netStatusOpt match
            case Some(st) if st.tag == NetworkStatus.WaitingForTurnTag =>
              val waitTick: Long = st.asInstanceOf[NetworkStatus.WaitingForTurn].tick.value
              val since: Long = waitingSinceTick match
                case Some((prevTick, prevSince)) if prevTick == waitTick => prevSince
                case _ =>
                  waitingSinceTick = Some((waitTick, nowSys))
                  nowSys
              (nowSys - since) >= WaitOverlayGraceNanos
            case _ =>
              waitingSinceTick = None
              false
          val gc: GraphicsContext = canvas.getGraphicsContext2D.nn
          renderScene(
            gc = gc,
            width = canvas.getWidth,
            height = canvas.getHeight,
            camera = camera,
            frame = frame,
            rules = rules,
            textures = textures,
            spriteKinds = spriteKinds,
            headings = headings,
            controlledPlayer = controlledPlayer,
            alpha = alpha,
            nowSys = nowSys,
            timeSeconds = timeSeconds,
            selected = selected,
            controlGroups = controlGroups,
            dragBox = dragStartScreen.zip(dragCurrentScreen),
            pendingBuildKind = pendingBuildKind,
            cursorScreen = cursorScreen,
            cardHeader = cardHeader,
            cardButtons = cardButtons,
            toastOpt = toastState.map(_._1),
            tracers = tracers,
            splashes = splashes,
            fogEnabled = fogEnabled,
            armedTargetOrder = armedTargetOrder,
            fps = smoothedFps,
            networkStatus = netStatusOpt,
            showWaitOverlay = showWaitOverlay,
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
    textures: MapTextureCache,
    spriteKinds: IntMap[SpriteKind],
    headings: HeadingCache,
    controlledPlayer: PlayerId,
    alpha: Double,
    nowSys: Long,
    timeSeconds: Double,
    selected: Set[EntityId],
    controlGroups: ControlGroups,
    dragBox: Option[((Double, Double), (Double, Double))],
    pendingBuildKind: Option[UnitKindId],
    cursorScreen: (Double, Double),
    cardHeader: String,
    cardButtons: Vector[CardButton],
    toastOpt: Option[String],
    tracers: Vector[VisualTracer],
    splashes: Vector[VisualSplash],
    fogEnabled: Boolean,
    armedTargetOrder: Option[ArmedTargetOrder],
    fps: Double,
    networkStatus: Option[NetworkStatus],
    showWaitOverlay: Boolean,
  ): Unit =
    gc.setFill(BlockedColor)
    gc.fillRect(0.0, 0.0, width, height)

    val visionOpt: Option[VisionGrid] =
      if fogEnabled then frame.current.fogOfWar.get(controlledPlayer.value) else None
    visionOpt.foreach(textures.updateFogIfNeeded(frame.current.tick.value, _))

    drawMap(gc, width, height, camera, rules.map, textures)
    drawResources(gc, camera, frame, timeSeconds)
    drawBuildings(gc, camera, frame, rules, spriteKinds, controlledPlayer, visionOpt, selected, timeSeconds)
    drawPlacementPreview(
      gc,
      camera,
      frame.current,
      rules,
      spriteKinds,
      controlledPlayer,
      pendingBuildKind,
      cursorScreen,
      timeSeconds,
    )
    drawOrderLines(gc, camera, frame, controlledPlayer, visionOpt, alpha, selected)
    drawUnits(
      gc,
      camera,
      frame,
      rules,
      spriteKinds,
      headings,
      controlledPlayer,
      visionOpt,
      alpha,
      selected,
      timeSeconds,
      airLayer = false,
    )
    drawUnits(
      gc,
      camera,
      frame,
      rules,
      spriteKinds,
      headings,
      controlledPlayer,
      visionOpt,
      alpha,
      selected,
      timeSeconds,
      airLayer = true,
    )
    drawCombatVfx(gc, camera, frame.current, visionOpt, tracers, splashes, nowSys)
    if visionOpt.isDefined then drawFogOfWar(gc, camera, rules.map, textures)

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

    drawHud(
      gc,
      width,
      frame.current,
      controlledPlayer,
      selected.size,
      fogEnabled,
      armedTargetOrder,
      pendingBuildKind.isDefined,
      fps,
      networkStatus,
      showWaitOverlay,
    )
    val minimapRect: MinimapRect = Minimap.layoutFor(width, height, rules.map.width, rules.map.height)
    FxMinimap.draw(gc, minimapRect, width, height, camera, frame.current, rules, textures, controlledPlayer, visionOpt)
    FxControlGroups.drawBar(gc, height, minimapRect.panelRight, controlGroups, selected)
    FxCommandCard.draw(gc, width, height, cardHeader, cardButtons, toastOpt)
    networkStatus.foreach(drawNetworkOverlay(gc, width, height, _, showWaitOverlay))

    MatchBanner.forOutcome(frame.current.outcome, controlledPlayer).foreach: banner =>
      gc.setFill(HudBgColor)
      gc.fillRect(0.0, height / 2.0 - 40.0, width, 80.0)
      gc.setFill(bannerColor(banner.tone))
      gc.setFont(BannerFont)
      gc.fillText(banner.message, width / 2.0 - 120.0, height / 2.0 + 10.0)
  end renderScene

  private def bannerColor(tone: BannerTone): Color =
    (tone.tag: @switch) match
      case BannerTone.VictoryTag => SelectionColor
      case BannerTone.DefeatTag  => Player2Color
      case BannerTone.DrawTag    => WarningColor
      case other => throw IllegalStateException(s"Unhandled BannerTone tag: $other")
  end bannerColor

  private def drawMap(
    gc: GraphicsContext,
    width: Double,
    height: Double,
    camera: Camera,
    map: StaticMap,
    textures: MapTextureCache,
  ): Unit =
    val (minWx, minWy) = camera.screenToWorld(0.0, 0.0)
    val (maxWx, maxWy) = camera.screenToWorld(width, height)
    val wx0: Double = Math.clamp(minWx, 0.0, map.width.toDouble)
    val wy0: Double = Math.clamp(minWy, 0.0, map.height.toDouble)
    val wx1: Double = Math.clamp(maxWx, 0.0, map.width.toDouble)
    val wy1: Double = Math.clamp(maxWy, 0.0, map.height.toDouble)
    val srcW: Double = (wx1 - wx0) * MapTextureCache.BakedTilePx
    val srcH: Double = (wy1 - wy0) * MapTextureCache.BakedTilePx
    if srcW > 0.0 && srcH > 0.0 then
      val (dstX, dstY) = camera.worldToScreen(wx0, wy0)
      val dstW: Double = (wx1 - wx0) * camera.pixelsPerTile
      val dstH: Double = (wy1 - wy0) * camera.pixelsPerTile
      gc.drawImage(
        textures.terrainImage,
        wx0 * MapTextureCache.BakedTilePx,
        wy0 * MapTextureCache.BakedTilePx,
        srcW,
        srcH,
        dstX,
        dstY,
        dstW,
        dstH,
      )
  end drawMap

  private def drawOrderLines(
    gc: GraphicsContext,
    camera: Camera,
    frame: RenderFrame,
    controlledPlayer: PlayerId,
    visionOpt: Option[VisionGrid],
    alpha: Double,
    selected: Set[EntityId],
  ): Unit =
    gc.setStroke(OrderLineColor)
    gc.setFill(OrderLineColor)
    gc.setLineWidth(OrderLineWidth)

    selected.foreach: id =>
      frame.current.entities.get(id.value).foreach: base =>
        val ordersToDraw: Vector[UnitOrder] =
          frame.current.producers.get(id.value) match
            case Some(prodQueue) => prodQueue.rallyOrders
            case None            => frame.current.orders.get(id.value).map(_.orders).getOrElse(Vector.empty)
        if ordersToDraw.nonEmpty then
          val (startWx, startWy) = Interpolation.interpolatedPosition(id.value, base, frame, alpha)
          var (prevSx, prevSy) = camera.worldToScreen(startWx, startWy)
          ordersToDraw.foreach: order =>
            (order.tag: @switch) match
              case UnitOrder.MoveToTag =>
                val target: Vec2 = order.asInstanceOf[UnitOrder.MoveTo].target
                gc.setStroke(OrderLineColor)
                gc.setFill(OrderLineColor)
                val (nextSx, nextSy) = camera.worldToScreen(target.x.toDouble, target.y.toDouble)
                gc.strokeLine(prevSx, prevSy, nextSx, nextSy)
                val wpDiam: Double = WaypointRadiusPx * 2.0
                gc.fillOval(nextSx - WaypointRadiusPx, nextSy - WaypointRadiusPx, wpDiam, wpDiam)
                prevSx = nextSx
                prevSy = nextSy
              case UnitOrder.AttackMoveTag =>
                val target: Vec2 = order.asInstanceOf[UnitOrder.AttackMove].target
                gc.setStroke(AttackOrderLineColor)
                gc.setFill(AttackOrderLineColor)
                val (nextSx, nextSy) = camera.worldToScreen(target.x.toDouble, target.y.toDouble)
                gc.strokeLine(prevSx, prevSy, nextSx, nextSy)
                val wpDiam: Double = WaypointRadiusPx * 2.0
                gc.fillOval(nextSx - WaypointRadiusPx, nextSy - WaypointRadiusPx, wpDiam, wpDiam)
                prevSx = nextSx
                prevSy = nextSy
              case UnitOrder.AttackTag =>
                val targetId: EntityId = order.asInstanceOf[UnitOrder.Attack].targetId
                val visibleTarget: Option[EntityBase] = frame.current.entityOf(targetId).filter: targetBase =>
                  targetBase.owner == controlledPlayer ||
                    FogFilter.isPointVisible(
                      visionOpt,
                      targetBase.transform.position.x.toDouble,
                      targetBase.transform.position.y.toDouble,
                    )
                visibleTarget.foreach: targetBase =>
                  gc.setStroke(AttackOrderLineColor)
                  val tPos: Vec2 = targetBase.transform.position
                  val (nextSx, nextSy) = camera.worldToScreen(tPos.x.toDouble, tPos.y.toDouble)
                  gc.strokeLine(prevSx, prevSy, nextSx, nextSy)
                  prevSx = nextSx
                  prevSy = nextSy
              case UnitOrder.GatherTag =>
                val resourceId: EntityId = order.asInstanceOf[UnitOrder.Gather].resourceId
                frame.current.entityOf(resourceId).foreach: resBase =>
                  gc.setStroke(GatherRallyLineColor)
                  gc.setFill(GatherRallyLineColor)
                  val rPos: Vec2 = resBase.transform.position
                  val (nextSx, nextSy) = camera.worldToScreen(rPos.x.toDouble, rPos.y.toDouble)
                  gc.strokeLine(prevSx, prevSy, nextSx, nextSy)
                  val wpDiam: Double = WaypointRadiusPx * 2.0
                  gc.fillOval(nextSx - WaypointRadiusPx, nextSy - WaypointRadiusPx, wpDiam, wpDiam)
                  prevSx = nextSx
                  prevSy = nextSy
              case UnitOrder.PatrolTag =>
                val patrol: UnitOrder.Patrol = order.asInstanceOf[UnitOrder.Patrol]
                gc.setStroke(PatrolOrderLineColor)
                gc.setFill(PatrolOrderLineColor)
                val (nextSx, nextSy) = camera.worldToScreen(patrol.target.x.toDouble, patrol.target.y.toDouble)
                gc.strokeLine(prevSx, prevSy, nextSx, nextSy)
                val wpDiam: Double = WaypointRadiusPx * 2.0
                gc.fillOval(nextSx - WaypointRadiusPx, nextSy - WaypointRadiusPx, wpDiam, wpDiam)
                patrol.returnPoint.foreach: origin =>
                  val (retSx, retSy) = camera.worldToScreen(origin.x.toDouble, origin.y.toDouble)
                  gc.strokeLine(nextSx, nextSy, retSx, retSy)
                  gc.fillOval(retSx - WaypointRadiusPx, retSy - WaypointRadiusPx, wpDiam, wpDiam)
                prevSx = nextSx
                prevSy = nextSy
              case UnitOrder.StopTag | UnitOrder.BuildTag | UnitOrder.HoldPositionTag => ()
              case other => throw IllegalStateException(s"Unhandled UnitOrder tag: $other")
  end drawOrderLines

  private def teamColorFor(owner: PlayerId): Color =
    owner.value match
      case 1 => Player1Color
      case 2 => Player2Color
      case _ => NeutralColor
  end teamColorFor

  private def isVisibleTo(base: EntityBase, controlledPlayer: PlayerId, visionOpt: Option[VisionGrid]): Boolean =
    val isHostile: Boolean = !base.owner.isNeutral && base.owner != controlledPlayer
    !isHostile ||
      visionOpt.forall(v => v.isVisible(base.transform.position.x.floorInt, base.transform.position.y.floorInt))
  end isVisibleTo

  private def drawResources(
    gc: GraphicsContext,
    camera: Camera,
    frame: RenderFrame,
    timeSeconds: Double,
  ): Unit =
    frame.current.resources.foreach: (rawId, resNode) =>
      frame.current.entities.get(rawId).foreach: base =>
        val (sx, sy) = camera.worldToScreen(base.transform.position.x.toDouble, base.transform.position.y.toDouble)
        val radiusPx: Double = base.transform.radius.toDouble * camera.pixelsPerTile
        SpriteRenderer.drawResource(gc, resNode.kind, resNode.remaining, sx, sy, radiusPx, timeSeconds)
  end drawResources

  private def drawBuildings(
    gc: GraphicsContext,
    camera: Camera,
    frame: RenderFrame,
    rules: GameRules,
    spriteKinds: IntMap[SpriteKind],
    controlledPlayer: PlayerId,
    visionOpt: Option[VisionGrid],
    selected: Set[EntityId],
    timeSeconds: Double,
  ): Unit =
    frame.current.entities.foreach: (rawId, base) =>
      val spec: UnitSpec = base.spec
      if !spec.isResource && spec.isBuilding && isVisibleTo(base, controlledPlayer, visionOpt) then
        val entityId: EntityId = EntityId(rawId)
        val (sx, sy) = camera.worldToScreen(base.transform.position.x.toDouble, base.transform.position.y.toDouble)
        val sidePx: Double = spec.footprintTiles.toDouble * camera.pixelsPerTile
        val halfSide: Double = sidePx / 2.0
        val isSelected: Boolean = selected.contains(entityId)
        val underBuild: Boolean = frame.current.underConstruction.contains(rawId)
        val spriteKind: SpriteKind = SpriteKind.require(spriteKinds, base.kind)

        SpriteRenderer.drawBuilding(
          gc,
          spriteKind,
          sx,
          sy,
          sidePx,
          teamColorFor(base.owner),
          underBuild,
          timeSeconds,
        )

        if isSelected then
          gc.setStroke(SelectionColor)
          gc.setLineWidth(SelectionStrokeWidth)
          gc.strokeRect(sx - halfSide - 2.0, sy - halfSide - 2.0, sidePx + 4.0, sidePx + 4.0)

        frame.current.vitals.get(rawId).foreach: vitals =>
          if vitals.hp < vitals.maxHp || isSelected then
            val ratio: Double = if vitals.maxHp.isPositive then vitals.hp.toDouble / vitals.maxHp.toDouble else 0.0
            drawProgressBar(gc, sx - halfSide, sy - halfSide - HpBarOffsetPx, sidePx, ratio, HpFgColor)

        frame.current.underConstruction.get(rawId).foreach: c =>
          val pct: Double =
            if c.totalTicks > 0 then 1.0 - (c.ticksRemaining.toDouble / c.totalTicks.toDouble) else 1.0
          drawProgressBar(gc, sx - halfSide, sy + halfSide + 3.0, sidePx, pct, ConstructionBarColor)

        frame.current.producers.get(rawId).flatMap(_.items.headOption).foreach: item =>
          val pct: Double =
            if item.totalTicks > 0 then 1.0 - (item.ticksRemaining.toDouble / item.totalTicks.toDouble) else 1.0
          drawProgressBar(gc, sx - halfSide, sy + halfSide + 3.0, sidePx, pct, ProductionBarColor)
  end drawBuildings

  private def drawPlacementPreview(
    gc: GraphicsContext,
    camera: Camera,
    state: GameState,
    rules: GameRules,
    spriteKinds: IntMap[SpriteKind],
    controlledPlayer: PlayerId,
    pendingBuildKind: Option[UnitKindId],
    cursorScreen: (Double, Double),
    timeSeconds: Double,
  ): Unit =
    pendingBuildKind.flatMap(rules.specOf).foreach: bSpec =>
      val (wx, wy) = camera.screenToWorld(cursorScreen._1, cursorScreen._2)
      val anchor: TileCoord = CommandCard.placementAnchorFor(wx, wy, bSpec.footprintTiles)
      val spriteKind: SpriteKind = SpriteKind.require(spriteKinds, bSpec.kind)
      SpriteRenderer.drawPlacementPreview(
        gc = gc,
        kind = spriteKind,
        anchorTileX = anchor.x,
        anchorTileY = anchor.y,
        footprintTiles = bSpec.footprintTiles,
        camera = camera,
        teamColor = teamColorFor(controlledPlayer),
        timeSeconds = timeSeconds,
        tileBuildable = (tx, ty) =>
          rules.map.isBuildable(tx, ty) && !state.dynamicBlocked.contains(rules.map.indexOf(tx, ty)),
      )
  end drawPlacementPreview

  private def drawUnits(
    gc: GraphicsContext,
    camera: Camera,
    frame: RenderFrame,
    rules: GameRules,
    spriteKinds: IntMap[SpriteKind],
    headings: HeadingCache,
    controlledPlayer: PlayerId,
    visionOpt: Option[VisionGrid],
    alpha: Double,
    selected: Set[EntityId],
    timeSeconds: Double,
    airLayer: Boolean,
  ): Unit =
    frame.current.entities.foreach: (rawId, base) =>
      val spec: UnitSpec = base.spec
      val isAir: Boolean = spec.layer == MovementLayer.Air
      if !spec.isResource && !spec.isBuilding && isAir == airLayer && isVisibleTo(base, controlledPlayer, visionOpt)
      then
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

        val spriteKind: SpriteKind = SpriteKind.require(spriteKinds, base.kind)
        val heading: Double = headings.resolve(rawId, base, frame.current)
        val cargoKind: Option[ResourceKind] =
          frame.current.harvesters.get(rawId).filter(_.carryingAmount > 0).flatMap(_.carryingKind)

        SpriteRenderer.drawUnit(
          gc,
          spriteKind,
          sx,
          sy,
          radiusPx,
          heading,
          teamColorFor(base.owner),
          cargoKind,
          timeSeconds,
        )

        frame.current.vitals.get(rawId).foreach: vitals =>
          if isSelected || vitals.hp < vitals.maxHp then
            val ratio: Double =
              if vitals.maxHp.isPositive then vitals.hp.toDouble / vitals.maxHp.toDouble else 0.0
            val barW: Double = radiusPx * 2.2
            val barX: Double = sx - (barW / 2.0)
            val barY: Double = sy - radiusPx - HpBarOffsetPx
            drawProgressBar(gc, barX, barY, barW, ratio, HpFgColor)
  end drawUnits

  private def drawCombatVfx(
    gc: GraphicsContext,
    camera: Camera,
    state: GameState,
    visionOpt: Option[VisionGrid],
    tracers: Vector[VisualTracer],
    splashes: Vector[VisualSplash],
    nowSys: Long,
  ): Unit =
    tracers.foreach: t =>
      if FogFilter.isSegmentVisible(visionOpt, t.fromX, t.fromY, t.toX, t.toY) then
        val (x0, y0) = camera.worldToScreen(t.fromX, t.fromY)
        val (x1, y1) = camera.worldToScreen(t.toX, t.toY)
        SpriteRenderer.drawTracer(gc, x0, y0, x1, y1)

    state.projectiles.values.foreach: proj =>
      val px: Double = proj.position.x.toDouble
      val py: Double = proj.position.y.toDouble
      if FogFilter.isPointVisible(visionOpt, px, py) then
        val (sx, sy) = camera.worldToScreen(px, py)
        val (tx, ty) = camera.worldToScreen(proj.targetPos.x.toDouble, proj.targetPos.y.toDouble)
        SpriteRenderer.drawProjectile(gc, sx, sy, tx, ty, camera.pixelsPerTile)

    splashes.foreach: s =>
      if FogFilter.isPointVisible(visionOpt, s.x, s.y) then
        val (sx, sy) = camera.worldToScreen(s.x, s.y)
        val rPx: Double = s.radiusTiles * camera.pixelsPerTile
        val duration: Double = math.max(1.0, (s.expiresAt - s.startedAt).toDouble)
        val progress: Double = (nowSys - s.startedAt).toDouble / duration
        SpriteRenderer.drawSplash(gc, sx, sy, rPx, progress)
  end drawCombatVfx

  private def drawFogOfWar(
    gc: GraphicsContext,
    camera: Camera,
    map: StaticMap,
    textures: MapTextureCache,
  ): Unit =
    val (dstX, dstY) = camera.worldToScreen(0.0, 0.0)
    val dstW: Double = map.width.toDouble * camera.pixelsPerTile
    val dstH: Double = map.height.toDouble * camera.pixelsPerTile
    gc.save()
    gc.setImageSmoothing(true)
    gc.drawImage(textures.fogImage, dstX, dstY, dstW, dstH)
    gc.restore()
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
    gc.fillRect(x, y, width * Math.clamp(ratio, 0.0, 1.0), HpBarHeightPx)
  end drawProgressBar

  private def drawHud(
    gc: GraphicsContext,
    width: Double,
    state: GameState,
    controlledPlayer: PlayerId,
    selectedCount: Int,
    fogEnabled: Boolean,
    armedTargetOrder: Option[ArmedTargetOrder],
    placingBuilding: Boolean,
    fps: Double,
    networkStatus: Option[NetworkStatus],
    showWaitOverlay: Boolean,
  ): Unit =
    gc.setFill(HudBgColor)
    gc.fillRect(0.0, 0.0, width, HudBarHeight)
    gc.setStroke(HudBorderColor)
    gc.setLineWidth(1.5)
    gc.strokeLine(0.0, HudBarHeight, width, HudBarHeight)

    gc.setFont(HudFont)
    val charW: Double = HudFontSize * 0.62
    var cursorX: Double = HudTextX

    def drawSegment(text: String, color: Color): Unit =
      gc.setFill(color)
      gc.fillText(text, cursorX, HudTextY)
      cursorX += text.length * charW + HudSectionGap
    end drawSegment

    drawSegment(s"P${controlledPlayer.value}", teamColorFor(controlledPlayer))

    state.playerOf(controlledPlayer).foreach: p =>
      drawSegment(s"MIN: ${p.minerals}", HudMineralsColor)
      drawSegment(s"GAS: ${p.gas}", HudGasColor)
      val supColor: Color = if p.supplyUsed >= p.supplyCap then HudSupplyFullColor else HudSupplyOkColor
      drawSegment(s"SUP: ${p.supplyUsed}/${p.supplyCap}", supColor)

    val modeTag: String =
      if placingBuilding then " [BUILD]"
      else
        armedTargetOrder match
          case Some(mode) =>
            (mode.tag: @switch) match
              case ArmedTargetOrder.AttackMoveTag => " [A-MOVE]"
              case ArmedTargetOrder.PatrolTag     => " [PATROL]"
              case other => throw IllegalStateException(s"Unhandled ArmedTargetOrder tag: $other")
          case None => ""
    val fogTag: String = if fogEnabled then "Fog:ON" else "Fog:OFF"
    drawSegment(s"Tick: ${state.tick.value}  FPS: ${fps.toInt}  Sel: $selectedCount$modeTag  $fogTag", HudTextColor)

    networkStatus.foreach: st =>
      val effectiveStatus: NetworkStatus =
        if st.tag == NetworkStatus.WaitingForTurnTag && !showWaitOverlay then NetworkStatus.Running
        else st
      val badgeColor: Color = (effectiveStatus.tag: @switch) match
        case NetworkStatus.RunningTag        => SelectionColor
        case NetworkStatus.WaitingForTurnTag => WarningColor
        case NetworkStatus.DesyncedTag | NetworkStatus.DisconnectedTag => Player2Color
        case _                               => HudHintColor
      drawSegment(WorldPicking.formatNetBadge(effectiveStatus), badgeColor)

    val hints: String = "Q/W/E/R: Card  A+LMB: A-Move  RMB: Act  F: Fog"
    val hintsW: Double = hints.length * (HudHintFontSize * 0.62)
    val hintsX: Double = width - hintsW - HudTextX
    if hintsX > cursorX then
      gc.setFont(HudHintFont)
      gc.setFill(HudHintColor)
      gc.fillText(hints, hintsX, HudTextY)
  end drawHud

  private def drawNetworkOverlay(
    gc: GraphicsContext,
    width: Double,
    height: Double,
    status: NetworkStatus,
    showWaitOverlay: Boolean,
  ): Unit =
    val overlayOpt: Option[(String, Color)] = (status.tag: @switch) match
      case NetworkStatus.WaitingForTurnTag =>
        if showWaitOverlay then
          val waitTick: Long = status.asInstanceOf[NetworkStatus.WaitingForTurn].tick.value
          Some((s"Waiting for opponent (tick $waitTick)...", WarningColor))
        else None
      case NetworkStatus.DesyncedTag =>
        val desyncTick: Long = status.asInstanceOf[NetworkStatus.Desynced].tick.value
        Some((s"DESYNC DETECTED at tick $desyncTick", Player2Color))
      case NetworkStatus.DisconnectedTag =>
        val reason: String = status.asInstanceOf[NetworkStatus.Disconnected].reason
        Some((s"DISCONNECTED: $reason", Player2Color))
      case NetworkStatus.ConnectingTag | NetworkStatus.InLobbyTag | NetworkStatus.RunningTag =>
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

end JavaFxClient
