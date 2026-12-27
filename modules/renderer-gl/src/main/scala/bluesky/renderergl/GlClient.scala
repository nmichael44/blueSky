package bluesky.renderergl

import bluesky.core.math.Vec2
import bluesky.core.model.*
import bluesky.core.scenario.{ MapLandmark, MapTheme }
import bluesky.core.sim.{ CommandPayload, GameEvent, PlayerCommand, PlayerKnowledge }
import bluesky.core.world.VisionGrid
import bluesky.engine.{ NetworkStatus, RenderFrame, SimulationEngine }
import bluesky.ui.*
import cats.effect.Async
import cats.effect.std.Dispatcher
import cats.syntax.flatMap.*
import cats.syntax.functor.*
import fs2.concurrent.SignallingRef
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.{ AtomicBoolean, AtomicReference }
import org.lwjgl.glfw.{ Callbacks, GLFWErrorCallback, GLFWVidMode }
import org.lwjgl.glfw.GLFW.*
import org.lwjgl.opengl.{ GL, GLDebugMessageCallback }
import org.lwjgl.opengl.GL46C.{ GL_MULTISAMPLE, GL_RENDERER, GL_VERSION, glEnable, glGetString }
import org.lwjgl.system.MemoryStack
import org.lwjgl.system.MemoryUtil.NULL
import scala.annotation.switch
import scala.collection.immutable.IntMap

/** LWJGL 3 (GLFW + OpenGL 4.6 Core) GPU-instanced RTS client consuming lock-free `RenderFrame` snapshots from CE3. */
object GlClient:
  inline val InitialWidth = 1280
  inline val InitialHeight = 820
  private inline val DefaultWindowTitle = "BlueSky RTS [GL]"
  private inline val DragThresholdPx = 5.0
  private inline val ZoomInFactor = 1.12
  private inline val ZoomOutFactor = 0.89
  private inline val KeyboardPanTilesPerSec = 28.0
  private inline val MaxFrameDtSec = 0.05
  private inline val MinimizedWaitTimeoutSec = 0.05
  private inline val NanosPerSecond = 1_000_000_000.0
  private inline val FpsSmoothing = 0.08
  private inline val InitialFps = 60.0
  private inline val TitleRefreshNanos = 250_000_000L
  private inline val EventTopicBuffer = 256
  private inline val TracerLifetimeNanos = 140_000_000L
  private inline val SplashLifetimeNanos = 320_000_000L
  private inline val ToastLifetimeNanos = 2_400_000_000L
  private inline val WaitOverlayGraceNanos = 500_000_000L
  private inline val OpenGlMajorVersion = 4
  private inline val OpenGlMinorVersion = 6
  private inline val MsaaSamples = 4
  private inline val StencilBits = 8
  private inline val DefaultShotHeight = 0.6f
  private inline val ShotAboveCenter = 0.25f
  private inline val DragBoxOutlinePx = 2.0f
  private inline val FogToggleDisabledMessage = "Fog toggle is disabled in multiplayer"
  private inline val PlacementBlockedMessage = "Placement blocked!"
  private inline val SiteUnreachableMessage = "Can't reach building location"
  private inline val RefineryPlacementMessage = "Place it on a free geyser"
  private inline val RefineryRequiredMessage = "Build a Refinery to harvest gas"
  private inline val WorkerRequiredMessage = "Select a Worker to build"
  private inline val MutedMessage = "Sound muted"
  private inline val UnmutedMessage = "Sound on"

  private enum ArmedTargetOrder(val tag: Int):
    case AttackMove extends ArmedTargetOrder(ArmedTargetOrder.AttackMoveTag)
    case Patrol extends ArmedTargetOrder(ArmedTargetOrder.PatrolTag)
  end ArmedTargetOrder

  private object ArmedTargetOrder:
    inline val AttackMoveTag = 0
    inline val PatrolTag = 1
  end ArmedTargetOrder

  private[renderergl] final case class FrameTiming(
    lastFrameNanos: Long,
    smoothedFps: Double,
    wasMinimized: Boolean,
  )

  /** Advances frame timing and smoothed FPS, freezing FPS and returning `0.0` dt while minimized and on the first
    * restored frame so the minimized wait interval never distorts camera panning or the FPS display.
    */
  private[renderergl] def stepFrameTiming(
    timing: FrameTiming,
    nowNanos: Long,
    minimized: Boolean,
  ): (FrameTiming, Double) =
    if minimized then (timing.copy(lastFrameNanos = nowNanos, wasMinimized = true), 0.0)
    else if timing.wasMinimized then (timing.copy(lastFrameNanos = nowNanos, wasMinimized = false), 0.0)
    else
      val dtNanos: Long = nowNanos - timing.lastFrameNanos
      val nextFps: Double =
        if dtNanos > 0L then
          val instantFps: Double = NanosPerSecond / dtNanos.toDouble
          timing.smoothedFps * (1.0 - FpsSmoothing) + instantFps * FpsSmoothing
        else timing.smoothedFps
      val dtSec: Double = Math.clamp(dtNanos.toDouble / NanosPerSecond, 0.0, MaxFrameDtSec)
      (FrameTiming(nowNanos, nextFps, wasMinimized = false), dtSec)
  end stepFrameTiming

  private[renderergl] def isAudioMuted(minimized: Boolean, soundMuted: Boolean, isFocused: Boolean): Boolean =
    minimized || soundMuted || !isFocused
  end isAudioMuted

  private[renderergl] def updateWaitingOverlay(
    netStatusOpt: Option[NetworkStatus],
    waitingSinceTick: Option[(Long, Long)],
    nowNanos: Long,
  ): (Option[(Long, Long)], Boolean) =
    netStatusOpt match
      case Some(st) if st.tag == NetworkStatus.WaitingForTurnTag =>
        val waitTick: Long = st.asInstanceOf[NetworkStatus.WaitingForTurn].tick.value
        val sinceNanos: Long = waitingSinceTick match
          case Some((prevTick, ts)) if prevTick == waitTick => ts
          case _                                            => nowNanos
        (Some((waitTick, sinceNanos)), (nowNanos - sinceNanos) >= WaitOverlayGraceNanos)
      case _ =>
        (None, false)
  end updateWaitingOverlay

  /** Launches the GLFW/OpenGL 4.6 Core window and completes when the user closes it.
    *
    * The window covers the primary monitor (borderless) unless `windowed` is set; F11 switches between the two.
    *
    * The render loop runs on a blocking-pool thread and polls a stop flag every frame, so cancelling this effect
    * (Ctrl+C, match teardown) closes the window cleanly. If a snapshot/event mirror stream fails, the window is closed
    * and the error is propagated instead of leaving a frozen frame on screen. Commands go through a sequential
    * `Dispatcher` so they reach `submitCommand` in exactly the order the player issued them. With `glDebug`, a debug
    * context is requested and driver debug messages are printed to stderr (see `GlDebug`). Without a
    * `voiceLanguage` there are only sound effects.
    */
  def run[F[_]: { Async as async }](
    engine: SimulationEngine[F],
    submitCommand: PlayerCommand => F[Unit],
    rules: GameRules,
    controlledPlayer: PlayerId,
    tickDurationNanos: Long = SimulationEngine.DefaultTickDuration.toNanos,
    networkStatus: Option[SignallingRef[F, NetworkStatus]] = None,
    initialCamera: Camera = Camera.Initial,
    windowTitle: String = DefaultWindowTitle,
    glDebug: Boolean = false,
    windowed: Boolean = false,
    voiceLanguage: Option[VoiceLanguage] = None,
    mapTheme: MapTheme = MapTheme.FrontierCanyon,
    mainBasePositions: Vector[(Double, Double)] = Vector.empty,
    landmarks: Vector[MapLandmark] = Vector.empty,
  ): F[Unit] =
    Dispatcher.sequential[F].use: dispatcher =>
      for
        spriteKinds <- async.delay(SpriteKind.resolveAll(rules, SpriteKind.DefaultCatalog))
        initialFrame <- engine.snapshots.get
        initialNet <- networkStatus.fold(async.pure(Option.empty[NetworkStatus]))(_.get.map(Some(_)))
        latestFrameRef = AtomicReference[RenderFrame](initialFrame)
        latestNetRef = AtomicReference[Option[NetworkStatus]](initialNet)
        vfxEvents = new ConcurrentLinkedQueue[GameEvent]()
        stopRequested = AtomicBoolean(false)
        frameMirror = engine.snapshots.discrete.evalMap(frame => async.delay(latestFrameRef.set(frame)))
        netMirror = networkStatus.fold(fs2.Stream.empty.covary[F]): netSignal =>
          netSignal.discrete.evalMap(st => async.delay(latestNetRef.set(Some(st))))
        vfxMirror = engine.events
          .subscribe(EventTopicBuffer)
          .filter(evt => isClientEvent(evt.tag))
          .evalMap(evt => async.delay(vfxEvents.add(evt)).void)
        // Mirrors that end normally (e.g. a closed topic after the match) must not close the window.
        mirrors = fs2.Stream(frameMirror, netMirror, vfxMirror).parJoinUnbounded.compile.drain >> async.never[Unit]
        glLoop = async.cancelable(
          async.blocking(
            runGlLoop(
              latestFrameRef = latestFrameRef,
              latestNetRef = latestNetRef,
              vfxEvents = vfxEvents,
              stopRequested = stopRequested,
              rules = rules,
              spriteKinds = spriteKinds,
              controlledPlayer = controlledPlayer,
              tickDurationNanos = tickDurationNanos,
              initialCamera = initialCamera,
              baseTitle = windowTitle,
              allowFogToggle = networkStatus.isEmpty,
              glDebug = glDebug,
              windowed = windowed,
              voiceLanguage = voiceLanguage,
              mapTheme = mapTheme,
              mainBasePositions = mainBasePositions,
              landmarks = landmarks,
              submitCommand = cmd => dispatcher.unsafeRunAndForget(submitCommand(cmd)),
            ),
          ),
          async.delay(stopRequested.set(true)),
        )
        _ <- async.race(mirrors, glLoop)
      yield ()
  end run

  private def isClientEvent(tag: Int): Boolean =
    (tag: @switch) match
      case GameEvent.WeaponFiredTag |
          GameEvent.ProjectileImpactedTag |
          GameEvent.InsufficientResourcesTag |
          GameEvent.SupplyBlockedTag |
          GameEvent.TechPrerequisiteMissingTag |
          GameEvent.PlacementBlockedTag |
          GameEvent.SiteUnreachableTag |
          GameEvent.EntitySpawnedTag |
          GameEvent.EntityDamagedTag |
          GameEvent.EntityDestroyedTag |
          GameEvent.BuildingCompletedTag |
          GameEvent.ConstructionCancelledTag |
          GameEvent.ResourceDepletedTag |
          GameEvent.MatchEndedTag =>
        true
      case _ =>
        false
  end isClientEvent

  private def runGlLoop(
    latestFrameRef: AtomicReference[RenderFrame],
    latestNetRef: AtomicReference[Option[NetworkStatus]],
    vfxEvents: ConcurrentLinkedQueue[GameEvent],
    stopRequested: AtomicBoolean,
    rules: GameRules,
    spriteKinds: IntMap[SpriteKind],
    controlledPlayer: PlayerId,
    tickDurationNanos: Long,
    initialCamera: Camera,
    baseTitle: String,
    allowFogToggle: Boolean,
    glDebug: Boolean,
    windowed: Boolean,
    voiceLanguage: Option[VoiceLanguage],
    mapTheme: MapTheme,
    mainBasePositions: Vector[(Double, Double)],
    landmarks: Vector[MapLandmark],
    submitCommand: PlayerCommand => Unit,
  ): Unit =
    val errCallback: GLFWErrorCallback = GLFWErrorCallback.createPrint(System.err)
    errCallback.set()
    if !glfwInit() then
      errCallback.free()
      throw IllegalStateException("Failed to initialize GLFW")

    var window: Long = NULL
    var crosshairCursor: Long = NULL
    var debugCallback: Option[GLDebugMessageCallback] = None
    var rendererOpt: Option[GlBattlefieldRenderer] = None
    var hudRendererOpt: Option[GlHudRenderer] = None
    var soundPlayerOpt: Option[SoundPlayer] = None
    try
      glfwDefaultWindowHints()
      glfwWindowHint(GLFW_VISIBLE, GLFW_FALSE)
      glfwWindowHint(GLFW_RESIZABLE, GLFW_TRUE)
      glfwWindowHint(GLFW_CONTEXT_VERSION_MAJOR, OpenGlMajorVersion)
      glfwWindowHint(GLFW_CONTEXT_VERSION_MINOR, OpenGlMinorVersion)
      glfwWindowHint(GLFW_OPENGL_PROFILE, GLFW_OPENGL_CORE_PROFILE)
      glfwWindowHint(GLFW_OPENGL_FORWARD_COMPAT, GLFW_TRUE)
      glfwWindowHint(GLFW_SAMPLES, MsaaSamples)
      glfwWindowHint(GLFW_STENCIL_BITS, StencilBits)
      glfwWindowHint(GLFW_OPENGL_DEBUG_CONTEXT, if glDebug then GLFW_TRUE else GLFW_FALSE)

      window = glfwCreateWindow(InitialWidth, InitialHeight, baseTitle, NULL, NULL)
      if window == NULL then
        throw IllegalStateException(
          s"Failed to create an OpenGL $OpenGlMajorVersion.$OpenGlMinorVersion Core window. The GL renderer needs a " +
            "GPU driver with OpenGL 4.6 support (see the GLFW error above).",
        )

      centerWindow(window, InitialWidth, InitialHeight)
      glfwMakeContextCurrent(window)
      GL.createCapabilities()
      if glDebug then debugCallback = Some(GlDebug.install(System.err))
      System.out.println(s"OpenGL ${glGetString(GL_VERSION)} | ${glGetString(GL_RENDERER)}")
      glEnable(GL_MULTISAMPLE)

      var vsyncEnabled: Boolean = true
      var cursorConfined: Boolean = false
      var soundMuted: Boolean = false
      var borderlessFullscreen: Boolean = false
      var savedWindowBounds: (Int, Int, Int, Int) = (100, 100, InitialWidth, InitialHeight)

      def toggleBorderlessFullscreen(): Unit =
        val monitor: Long = glfwGetPrimaryMonitor()
        if monitor != NULL then
          Option(glfwGetVideoMode(monitor)).foreach: mode =>
            if !borderlessFullscreen then
              val stack: MemoryStack = MemoryStack.stackPush()
              try
                val xBuf = stack.mallocInt(1)
                val yBuf = stack.mallocInt(1)
                val wBuf = stack.mallocInt(1)
                val hBuf = stack.mallocInt(1)
                glfwGetWindowPos(window, xBuf, yBuf)
                glfwGetWindowSize(window, wBuf, hBuf)
                savedWindowBounds = (xBuf.get(0), yBuf.get(0), wBuf.get(0), hBuf.get(0))
              finally stack.pop()
              glfwSetWindowAttrib(window, GLFW_DECORATED, GLFW_FALSE)
              glfwSetWindowPos(window, 0, 0)
              glfwSetWindowSize(window, mode.width(), mode.height())
              borderlessFullscreen = true
            else
              val (sx, sy, sw, sh) = savedWindowBounds
              glfwSetWindowAttrib(window, GLFW_DECORATED, GLFW_TRUE)
              glfwSetWindowPos(window, sx, sy)
              glfwSetWindowSize(window, sw, sh)
              borderlessFullscreen = false
      end toggleBorderlessFullscreen

      glfwSwapInterval(1)
      if !windowed then toggleBorderlessFullscreen()
      glfwShowWindow(window)
      crosshairCursor = glfwCreateStandardCursor(GLFW_CROSSHAIR_CURSOR)

      val terrainHeight: TerrainHeight = TerrainHeight.fromMap(rules.map)
      val renderer: GlBattlefieldRenderer =
        GlBattlefieldRenderer.create(rules.map, terrainHeight, mapTheme, mainBasePositions, landmarks)
      rendererOpt = Some(renderer)
      val hudRenderer: GlHudRenderer = GlHudRenderer.create()
      hudRendererOpt = Some(hudRenderer)
      soundPlayerOpt = SoundPlayer.open(voiceLanguage)
      val say: VoiceLine => Unit = line => soundPlayerOpt.foreach(_.say(line))
      val voices: VoiceDirector = VoiceDirector(controlledPlayer, say)
      say(VoiceLine.MatchStart)

      val groundBatch: InstanceBatch = new InstanceBatch()
      val models: ModelBatches = new ModelBatches()
      val overlayBatch: InstanceBatch = new InstanceBatch(256)
      val minimapBatch: InstanceBatch = new InstanceBatch(256)
      val pressedKeys = scala.collection.mutable.HashSet.empty[Int]
      val headings: HeadingCache = new HeadingCache()
      val projectileArcs: ProjectileArcCache = new ProjectileArcCache()

      var camera: Camera = initialCamera
      var selected: Set[EntityId] = Set.empty
      var inspectedResourceId: Option[EntityId] = None
      var controlGroups: ControlGroups = ControlGroups.Empty
      var lastGroupTap: Option[(Int, Long)] = None
      var minimapDragging: Boolean = false
      var armedTargetOrder: Option[ArmedTargetOrder] = None
      var pendingBuildKind: Option[UnitKindId] = None
      var fogEnabled: Boolean = true
      var cursorInsideWindow: Boolean = false
      var cursorScreen: (Double, Double) = (InitialWidth * 0.5, InitialHeight * 0.5)
      var dragStartScreen: Option[(Double, Double)] = None
      var dragCurrentScreen: Option[(Double, Double)] = None
      var pressPicked: Set[EntityId] = Set.empty
      var pressResourceOpt: Option[EntityId] = None
      var panLastScreen: Option[(Double, Double)] = None
      var tracers: Vector[GlTracer] = Vector.empty
      var splashes: Vector[GlSplash] = Vector.empty
      var toastState: Option[(String, Long)] = None
      var waitingSinceTick: Option[(Long, Long)] = None
      var showingCrosshair: Boolean = false

      def showToast(msg: String): Unit =
        toastState = Some((msg, System.nanoTime() + ToastLifetimeNanos))
      end showToast

      /** Tells the player, on screen and aloud, why nothing happens. */
      def refuse(msg: String, line: VoiceLine): Unit =
        showToast(msg)
        say(line)
      end refuse

      def refuseCardButton(button: CardButton): Unit =
        button.statusNote.foreach(note => showToast(s"${button.title}: $note"))
        button.refusal.foreach(say)
      end refuseCardButton

      def answerOrder(tone: OrderTone, state: GameState, queued: Boolean): Unit =
        voices.onOrder(tone, selected, state, queued)
      end answerOrder

      def syncCursorShape(): Unit =
        val wantCrosshair: Boolean = armedTargetOrder.isDefined || pendingBuildKind.isDefined
        if wantCrosshair != showingCrosshair then
          glfwSetCursor(window, if wantCrosshair then crosshairCursor else NULL)
          showingCrosshair = wantCrosshair
      end syncCursorShape

      def activeVision(state: GameState): Option[VisionGrid] =
        if fogEnabled then state.fogOfWar.get(controlledPlayer.value) else None
      end activeVision

      def viewportSize(): (Double, Double) =
        val stack: MemoryStack = MemoryStack.stackPush()
        try
          val wBuf = stack.mallocInt(1)
          val hBuf = stack.mallocInt(1)
          glfwGetWindowSize(window, wBuf, hBuf)
          (math.max(1, wBuf.get(0)).toDouble, math.max(1, hBuf.get(0)).toDouble)
        finally stack.pop()
      end viewportSize

      def framebufferSize(): (Int, Int) =
        val stack: MemoryStack = MemoryStack.stackPush()
        try
          val wBuf = stack.mallocInt(1)
          val hBuf = stack.mallocInt(1)
          glfwGetFramebufferSize(window, wBuf, hBuf)
          (math.max(1, wBuf.get(0)), math.max(1, hBuf.get(0)))
        finally stack.pop()
      end framebufferSize

      def recallControlGroup(slot: Int, state: GameState): Unit =
        controlGroups.recall(slot).foreach: ids =>
          selected = ids
          inspectedResourceId = None
          pendingBuildKind = None
          val nowNs: Long = System.nanoTime()
          voices.onSelect(selected, state, nowNs)
          val isDoubleTap: Boolean = lastGroupTap.exists: (prevSlot, prevNs) =>
            prevSlot == slot && (nowNs - prevNs) <= ControlGroups.DoubleTapWindowNanos
          if isDoubleTap then
            controlGroups.centroidOf(slot, state).foreach: (cx, cy) =>
              camera = camera
                .copy(focusX = cx, focusY = cy)
                .clampedToMap(rules.map.width, rules.map.height, terrainHeight.maxHeight)
          lastGroupTap = Some((slot, nowNs))
      end recallControlGroup

      def currentSelectionLayout(
        vw: Double,
        vh: Double,
        minimapRect: MinimapRect,
      ): Option[SelectionPanelRect] =
        val groupsRight: Double =
          if controlGroups.isEmpty then minimapRect.panelRight
          else
            minimapRect.panelRight + ControlGroups.BarMarginLeft +
              controlGroups.groups.size * (ControlGroups.PillWidth + ControlGroups.PillGap)
        SelectionPanel.layoutFor(vw, vh, groupsRight, CommandCard.panelLeft(vw))
      end currentSelectionLayout

      def issueArmedTargetOrder(
        mode: ArmedTargetOrder,
        state: GameState,
        wx: Double,
        wy: Double,
        enemyUnderCursor: Option[EntityId],
        queued: Boolean,
      ): Unit =
        val target: Vec2 = Vec2(WorldPicking.doubleToFixed(wx), WorldPicking.doubleToFixed(wy))
        val order: UnitOrder = (mode.tag: @switch) match
          case ArmedTargetOrder.AttackMoveTag =>
            enemyUnderCursor.fold(UnitOrder.AttackMove(target))(UnitOrder.Attack(_))
          case ArmedTargetOrder.PatrolTag =>
            UnitOrder.Patrol(target, None)
          case other =>
            throw IllegalStateException(s"Unhandled ArmedTargetOrder tag: $other")
        submitCommand(
          PlayerCommand(
            tick = state.tick,
            playerId = controlledPlayer,
            payload = CommandPayload.IssueOrder(selected.toVector, order, queued = queued),
          ),
        )
        answerOrder(OrderTone.of(order), state, queued)
        armedTargetOrder = None
        syncCursorShape()
      end issueArmedTargetOrder

      def executeCardAction(action: CardAction, state: GameState, queued: Boolean): Unit =
        (action.tag: @switch) match
          case CardAction.EnterBuildModeTag =>
            pendingBuildKind = Some(action.asInstanceOf[CardAction.EnterBuildMode].buildingKind)
            armedTargetOrder = None
          case CardAction.TrainUnitTag =>
            val act: CardAction.TrainUnit = action.asInstanceOf[CardAction.TrainUnit]
            selected
              .find: id =>
                state
                  .entityOf(id)
                  .exists: b =>
                    b.owner == controlledPlayer && b.kind == act.buildingKind && !state.underConstruction
                      .contains(id.value)
              .foreach: producerId =>
                submitCommand(
                  PlayerCommand(state.tick, controlledPlayer, CommandPayload.TrainUnit(producerId, act.unitKind)),
                )
          case CardAction.ArmAttackMoveTag =>
            if selected.nonEmpty then
              armedTargetOrder = Some(ArmedTargetOrder.AttackMove)
              pendingBuildKind = None
          case CardAction.ArmPatrolTag =>
            if selected.nonEmpty then
              armedTargetOrder = Some(ArmedTargetOrder.Patrol)
              pendingBuildKind = None
          case CardAction.HoldPositionSelectedTag =>
            if selected.nonEmpty then
              armedTargetOrder = None
              pendingBuildKind = None
              submitCommand(
                PlayerCommand(
                  tick = state.tick,
                  playerId = controlledPlayer,
                  payload = CommandPayload.IssueOrder(selected.toVector, UnitOrder.HoldPosition, queued = queued),
                ),
              )
              answerOrder(OrderTone.Move, state, queued)
          case CardAction.StopSelectedTag =>
            if selected.nonEmpty then
              armedTargetOrder = None
              submitCommand(PlayerCommand(state.tick, controlledPlayer, CommandPayload.StopUnits(selected.toVector)))
              answerOrder(OrderTone.Move, state, queued = false)
          case CardAction.ReturnCargoSelectedTag =>
            val workers: Vector[EntityId] = CommandCard.ownedWorkers(state, controlledPlayer, selected)
            if workers.nonEmpty then
              armedTargetOrder = None
              pendingBuildKind = None
              submitCommand(PlayerCommand(state.tick, controlledPlayer, CommandPayload.ReturnCargo(workers)))
              answerOrder(OrderTone.Work, state, queued = false)
          case CardAction.HaltConstructionSelectedTag =>
            val workers: Vector[EntityId] = CommandCard.ownedWorkers(state, controlledPlayer, selected)
            submitCommand(PlayerCommand(state.tick, controlledPlayer, CommandPayload.HaltConstruction(workers)))
          case CardAction.CancelBuildModeTag =>
            pendingBuildKind = None
          case CardAction.CancelProductionTag =>
            val act: CardAction.CancelProduction = action.asInstanceOf[CardAction.CancelProduction]
            val payload: CommandPayload = CommandPayload.CancelProduction(act.buildingId, act.queueIndex)
            submitCommand(PlayerCommand(state.tick, controlledPlayer, payload))
          case CardAction.CancelConstructionTag =>
            val buildingId: EntityId = action.asInstanceOf[CardAction.CancelConstruction].buildingId
            submitCommand(PlayerCommand(state.tick, controlledPlayer, CommandPayload.CancelConstruction(buildingId)))
          case other =>
            throw IllegalStateException(s"Unhandled CardAction tag: $other")
        syncCursorShape()
      end executeCardAction

      glfwSetCursorEnterCallback(
        window,
        (_, entered) => cursorInsideWindow = entered,
      )

      glfwSetCursorPosCallback(
        window,
        (_, xpos, ypos) =>
          if minimapDragging then
            val (vw, vh) = viewportSize()
            val mmRect: MinimapRect = Minimap.layoutFor(vw, vh, rules.map.width, rules.map.height)
            camera = Minimap.jumpCameraTo(
              xpos,
              ypos,
              mmRect,
              rules.map.width,
              rules.map.height,
              camera,
              terrainHeight.maxHeight,
            )
          else
            panLastScreen match
              case Some((lastX, lastY)) =>
                camera = camera.dragGround(lastX, lastY, xpos, ypos, terrainHeight)
                panLastScreen = Some((xpos, ypos))
              case None => ()
            if dragStartScreen.isDefined then dragCurrentScreen = Some((xpos, ypos))
          cursorScreen = (xpos, ypos),
      )

      glfwSetScrollCallback(
        window,
        (_, _, yoffset) =>
          // Scale by the scroll amount: high-resolution wheels and trackpads send many fractional offsets.
          val factor: Double =
            if yoffset > 0.0 then math.pow(ZoomInFactor, yoffset) else math.pow(ZoomOutFactor, -yoffset)
          camera = camera.zoomAt(factor, cursorScreen._1, cursorScreen._2, terrainHeight),
      )

      glfwSetKeyCallback(
        window,
        (_, key, _, action, mods) =>
          (action: @switch) match
            case GLFW_PRESS =>
              pressedKeys += key
              val shiftDown: Boolean = (mods & GLFW_MOD_SHIFT) != 0
              val ctrlDown: Boolean = (mods & GLFW_MOD_CONTROL) != 0
              val state: GameState = latestFrameRef.get().nn.current
              (key: @switch) match
                case GLFW_KEY_F11 =>
                  toggleBorderlessFullscreen()
                case GLFW_KEY_V =>
                  vsyncEnabled = !vsyncEnabled
                  glfwSwapInterval(if vsyncEnabled then 1 else 0)
                case GLFW_KEY_M =>
                  if soundPlayerOpt.isDefined then
                    soundMuted = !soundMuted
                    showToast(if soundMuted then MutedMessage else UnmutedMessage)
                case GLFW_KEY_L =>
                  cursorConfined = !cursorConfined
                  glfwSetInputMode(
                    window,
                    GLFW_CURSOR,
                    if cursorConfined then GLFW_CURSOR_CAPTURED else GLFW_CURSOR_NORMAL,
                  )
                case _ =>
                  GlKeys.fromGlfwKey(key).foreach: uiKey =>
                    (uiKey.tag: @switch) match
                      case UiKey.FTag =>
                        if allowFogToggle then fogEnabled = !fogEnabled
                        else refuse(FogToggleDisabledMessage, VoiceLine.FogLocked)
                      case UiKey.EscapeTag =>
                        if armedTargetOrder.isEmpty && pendingBuildKind.isEmpty then
                          // Nothing to back out of: ESC falls through to the card (e.g. cancel production).
                          val (_, cardButtons) =
                            CommandCard.buttonsFor(state, rules, controlledPlayer, selected, pendingBuildKind)
                          cardButtons
                            .find(btn => btn.hotkey == UiKey.Escape && btn.enabled)
                            .foreach(btn => executeCardAction(btn.action, state, queued = shiftDown))
                        else
                          armedTargetOrder = None
                          pendingBuildKind = None
                          syncCursorShape()
                      case _ =>
                        ControlGroups.slotForKey(uiKey) match
                          case Some(slot) =>
                            if ctrlDown then
                              controlGroups = controlGroups.assign(slot, selected)
                              showToast(
                                if selected.nonEmpty then s"Control Group $slot set (${selected.size})"
                                else s"Control Group $slot cleared",
                              )
                            else if shiftDown then controlGroups = controlGroups.add(slot, selected)
                            else recallControlGroup(slot, state)
                          case None =>
                            val (_, cardButtons) =
                              CommandCard.buttonsFor(state, rules, controlledPlayer, selected, pendingBuildKind)
                            cardButtons.find(_.hotkey == uiKey) match
                              case Some(btn) if btn.enabled =>
                                executeCardAction(btn.action, state, queued = shiftDown)
                              case Some(btn) =>
                                refuseCardButton(btn)
                              case None if selected.nonEmpty =>
                                CommandCard.actionWithoutButton(uiKey) match
                                  case Some(cardAction) =>
                                    executeCardAction(cardAction, state, queued = shiftDown)
                                  case None if uiKey == UiKey.T =>
                                    selected.foreach: id =>
                                      for
                                        base <- state.entityOf(id)
                                        unitKind <- base.spec.trainableKinds.headOption
                                        if base.owner == controlledPlayer
                                      do
                                        submitCommand(
                                          PlayerCommand(
                                            state.tick,
                                            controlledPlayer,
                                            CommandPayload.TrainUnit(id, unitKind),
                                          ),
                                        )
                                  case None => ()
                              case None => ()
            case GLFW_RELEASE =>
              pressedKeys -= key
            case _ => (),
      )

      glfwSetMouseButtonCallback(
        window,
        (_, button, action, mods) =>
          val shiftDown: Boolean = (mods & GLFW_MOD_SHIFT) != 0
          val ctrlDown: Boolean = (mods & GLFW_MOD_CONTROL) != 0
          val frame: RenderFrame = latestFrameRef.get().nn
          val state: GameState = frame.current
          val alpha: Double = Interpolation.computeAlpha(System.nanoTime(), frame.tickTimeNanos, tickDurationNanos)
          val (vw, vh) = viewportSize()
          val mmRect: MinimapRect = Minimap.layoutFor(vw, vh, rules.map.width, rules.map.height)
          val cx: Double = cursorScreen._1
          val cy: Double = cursorScreen._2

          (action: @switch) match
            case GLFW_PRESS =>
              (button: @switch) match
                case GLFW_MOUSE_BUTTON_LEFT =>
                  if cy <= GlHudRenderer.HudBarHeight then ()
                  else if Minimap.containsPoint(cx, cy, mmRect) then
                    armedTargetOrder match
                      case Some(mode) if selected.nonEmpty =>
                        val (wx, wy) = Minimap.screenToWorld(cx, cy, mmRect, rules.map.width, rules.map.height)
                        val enemy: Option[EntityId] =
                          WorldPicking.findEnemyAt(wx, wy, state, controlledPlayer, activeVision(state))
                        issueArmedTargetOrder(mode, state, wx, wy, enemy, shiftDown)
                      case _ =>
                        minimapDragging = true
                        camera = Minimap.jumpCameraTo(
                          cx,
                          cy,
                          mmRect,
                          rules.map.width,
                          rules.map.height,
                          camera,
                          terrainHeight.maxHeight,
                        )
                  else
                    ControlGroups.hitTestBar(cx, cy, vh, mmRect.panelRight, controlGroups) match
                      case Some(slot) =>
                        recallControlGroup(slot, state)
                      case None =>
                        val (_, cardButtons) =
                          CommandCard.buttonsFor(state, rules, controlledPlayer, selected, pendingBuildKind)
                        val cardHit: Option[CardButton] = CommandCard.hitTest(cx, cy, vw, vh, cardButtons)
                        cardHit match
                          case Some(btn) =>
                            if btn.enabled then executeCardAction(btn.action, state, queued = shiftDown)
                            else refuseCardButton(btn)
                          case None if cardButtons.nonEmpty && CommandCard.containsPoint(cx, cy, vw, vh) =>
                            ()
                          case None =>
                            val selRectOpt: Option[SelectionPanelRect] = currentSelectionLayout(vw, vh, mmRect)
                            val selView: SelectionView =
                              SelectionPanel.viewFor(
                                state,
                                rules,
                                spriteKinds,
                                controlledPlayer,
                                selected,
                                inspectedResourceId,
                              )
                            val consumedBySelectionPanel: Boolean = selRectOpt.exists: selRect =>
                              if selView.tag != SelectionView.EmptyTag && SelectionPanel.containsPoint(cx, cy, selRect)
                              then
                                if selView.tag == SelectionView.EntitiesTag then
                                  val ent: SelectionView.Entities = selView.asInstanceOf[SelectionView.Entities]
                                  SelectionPanel.hitTestSlot(cx, cy, selRect, ent.slots).foreach: clickedId =>
                                    if ctrlDown then
                                      selected = SelectionPanel.filterSameKind(clickedId, state, selected)
                                    else if shiftDown then selected = selected - clickedId
                                    else selected = Set(clickedId)
                                    voices.onSelect(selected, state, System.nanoTime())
                                    pendingBuildKind = None
                                true
                              else false

                            if !consumedBySelectionPanel then
                              pendingBuildKind match
                                case Some(bKind) =>
                                  val workerOpt: Option[EntityId] =
                                    CommandCard.builderFor(state, controlledPlayer, selected, queued = shiftDown)
                                  (workerOpt, rules.specOf(bKind)) match
                                    case (Some(workerId), Some(bSpec)) =>
                                      val (wx, wy) = camera.screenToWorld(cx, cy, terrainHeight)
                                      val anchor: TileCoord = CommandCard.placementAnchor(state, bSpec, wx, wy)
                                      val canPlace: Boolean =
                                        PlayerKnowledge.canPlace(state, rules.map, bSpec, anchor, controlledPlayer)
                                      if canPlace then
                                        submitCommand(
                                          PlayerCommand(
                                            tick = state.tick,
                                            playerId = controlledPlayer,
                                            payload =
                                              CommandPayload.PlaceBuilding(workerId, bKind, anchor, queued = shiftDown),
                                          ),
                                        )
                                        soundPlayerOpt.foreach(_.play(SoundEffect.ConstructionOrdered))
                                        // Only the worker that builds answers, not the whole selection.
                                        voices.onOrder(OrderTone.Build, Set(workerId), state, queued = shiftDown)
                                        if !shiftDown then pendingBuildKind = None
                                      else if bSpec.isRefinery then
                                        refuse(RefineryPlacementMessage, VoiceLine.RefineryNeedsGeyser)
                                      else refuse(PlacementBlockedMessage, VoiceLine.CannotBuildHere)
                                    case _ =>
                                      pendingBuildKind = None
                                      refuse(WorkerRequiredMessage, VoiceLine.WorkerNeeded)
                                case None if armedTargetOrder.isDefined && selected.nonEmpty =>
                                  val (wx, wy) = camera.screenToWorld(cx, cy, terrainHeight)
                                  val enemy: Option[EntityId] =
                                    WorldPicking.findEnemyAtScreen(
                                      cx,
                                      cy,
                                      camera,
                                      frame,
                                      alpha,
                                      controlledPlayer,
                                      activeVision(state),
                                      terrainHeight,
                                    )
                                  issueArmedTargetOrder(armedTargetOrder.get, state, wx, wy, enemy, shiftDown)
                                case None =>
                                  dragStartScreen = Some(cursorScreen)
                                  dragCurrentScreen = Some(cursorScreen)
                                  pressPicked =
                                    WorldPicking.selectSingleAt(
                                      cx,
                                      cy,
                                      camera,
                                      frame,
                                      alpha,
                                      controlledPlayer,
                                      terrainHeight,
                                    )
                                  pressResourceOpt =
                                    if pressPicked.nonEmpty then None
                                    else WorldPicking.findResourceAtScreen(cx, cy, camera, state, terrainHeight)
                case GLFW_MOUSE_BUTTON_MIDDLE =>
                  panLastScreen = Some(cursorScreen)
                case GLFW_MOUSE_BUTTON_RIGHT =>
                  if pendingBuildKind.isDefined then
                    pendingBuildKind = None
                    syncCursorShape()
                  else
                    armedTargetOrder = None
                    syncCursorShape()
                    if selected.nonEmpty then
                      if Minimap.containsPoint(cx, cy, mmRect) then
                        val (wx, wy) = Minimap.screenToWorld(cx, cy, mmRect, rules.map.width, rules.map.height)
                        val order: UnitOrder =
                          UnitOrder.MoveTo(Vec2(WorldPicking.doubleToFixed(wx), WorldPicking.doubleToFixed(wy)))
                        submitCommand(
                          PlayerCommand(
                            tick = state.tick,
                            playerId = controlledPlayer,
                            payload = CommandPayload.IssueOrder(selected.toVector, order, queued = shiftDown),
                          ),
                        )
                        answerOrder(OrderTone.Move, state, queued = shiftDown)
                      else
                        val (wx, wy) = camera.screenToWorld(cx, cy, terrainHeight)
                        val clickedEnemy: Option[EntityId] =
                          WorldPicking.findEnemyAtScreen(
                            cx,
                            cy,
                            camera,
                            frame,
                            alpha,
                            controlledPlayer,
                            activeVision(state),
                            terrainHeight,
                          )
                        val gatherTarget: Option[EntityId] =
                          WorldPicking.findGatherTargetAtScreen(cx, cy, camera, state, controlledPlayer, terrainHeight)
                        val hasWorkers: Boolean =
                          CommandCard.ownedWorkers(state, controlledPlayer, selected).nonEmpty
                        val pausedBuilding: Option[EntityId] =
                          if !hasWorkers then None
                          else
                            WorldPicking
                              .findPausedBuildingAtScreen(cx, cy, camera, state, controlledPlayer, terrainHeight)
                        // Workers can only walk to a geyser without a refinery, so tell the player what is missing.
                        val isBareGeyser: Boolean =
                          clickedEnemy.isEmpty && gatherTarget.isEmpty &&
                            WorldPicking
                              .findResourceAtScreen(cx, cy, camera, state, terrainHeight)
                              .flatMap(id => state.resources.get(id.value))
                              .exists(node => node.kind == ResourceKind.Gas && node.refineryId.isEmpty)
                        val order: UnitOrder =
                          clickedEnemy
                            .map(UnitOrder.Attack(_))
                            .orElse(gatherTarget.map(UnitOrder.Gather(_)))
                            .orElse(pausedBuilding.map(UnitOrder.Construct(_)))
                            .getOrElse(
                              UnitOrder.MoveTo(Vec2(WorldPicking.doubleToFixed(wx), WorldPicking.doubleToFixed(wy))),
                            )
                        submitCommand(
                          PlayerCommand(
                            tick = state.tick,
                            playerId = controlledPlayer,
                            payload = CommandPayload.IssueOrder(selected.toVector, order, queued = shiftDown),
                          ),
                        )
                        if isBareGeyser && hasWorkers then
                          refuse(RefineryRequiredMessage, VoiceLine.RefineryRequired)
                        else answerOrder(OrderTone.of(order), state, queued = shiftDown)
                case _ => ()
            case GLFW_RELEASE =>
              (button: @switch) match
                case GLFW_MOUSE_BUTTON_LEFT =>
                  minimapDragging = false
                  (dragStartScreen, dragCurrentScreen) match
                    case (Some((x0, y0)), Some((x1, y1))) =>
                      val dx: Double = math.abs(x1 - x0)
                      val dy: Double = math.abs(y1 - y0)
                      val isClick: Boolean = dx < DragThresholdPx && dy < DragThresholdPx
                      val picked: Set[EntityId] =
                        if isClick then
                          val alivePress: Set[EntityId] = pressPicked.filter(id => state.entities.contains(id.value))
                          if alivePress.nonEmpty then alivePress
                          else
                            WorldPicking.selectSingleAt(
                              x1,
                              y1,
                              camera,
                              frame,
                              alpha,
                              controlledPlayer,
                              terrainHeight,
                            )
                        else
                          WorldPicking.selectInBox(
                            x0,
                            y0,
                            x1,
                            y1,
                            camera,
                            frame,
                            alpha,
                            controlledPlayer,
                            terrainHeight,
                          )
                      selected = if shiftDown then selected ++ picked else picked
                      if picked.nonEmpty then voices.onSelect(selected, state, System.nanoTime())
                      if selected.nonEmpty then inspectedResourceId = None
                      else if isClick then
                        inspectedResourceId = pressResourceOpt
                          .filter(id => state.resources.contains(id.value))
                          .orElse(WorldPicking.findResourceAtScreen(x1, y1, camera, state, terrainHeight))
                      else inspectedResourceId = None
                      pendingBuildKind = None
                    case _ => ()
                  dragStartScreen = None
                  dragCurrentScreen = None
                  pressPicked = Set.empty
                  pressResourceOpt = None
                case GLFW_MOUSE_BUTTON_MIDDLE =>
                  panLastScreen = None
                case _ => ()
            case _ => (),
      )

      def clearTransientInput(): Unit =
        pressedKeys.clear()
        minimapDragging = false
        dragStartScreen = None
        dragCurrentScreen = None
        pressPicked = Set.empty
        pressResourceOpt = None
        panLastScreen = None
      end clearTransientInput

      def stepEventsAndAudio(
        state: GameState,
        netStatusOpt: Option[NetworkStatus],
        showWaitOverlay: Boolean,
        nowNanos: Long,
        minimized: Boolean,
        isOnScreen: Vec2 => Boolean,
      ): Unit =
        val (nextTracers, nextSplashes, nextToast) =
          drainVfxEvents(
            vfxEvents,
            tracers,
            splashes,
            toastState,
            state,
            controlledPlayer,
            terrainHeight,
            nowNanos,
            voices.onEvent(_, nowNanos, isOnScreen),
          )
        voices.onState(state)
        voices.onNetwork(netStatusOpt, showWaitOverlay, nowNanos)
        tracers = nextTracers
        splashes = nextSplashes
        toastState = nextToast.filter(_._2 > nowNanos)
        inspectedResourceId = inspectedResourceId.filter(id => state.resources.contains(id.value))
        // Like most games, stay quiet in the background. It also keeps two clients on one PC from talking at once.
        val isFocused: Boolean = !minimized && glfwGetWindowAttrib(window, GLFW_FOCUSED) == GLFW_TRUE
        soundPlayerOpt.foreach(_.update(muted = isAudioMuted(minimized, soundMuted, isFocused)))
      end stepEventsAndAudio

      val startNanos: Long = System.nanoTime()
      var frameTiming: FrameTiming = FrameTiming(startNanos, InitialFps, wasMinimized = false)
      var lastTitleNanos: Long = startNanos

      while !glfwWindowShouldClose(window) && !stopRequested.get() do
        if frameTiming.wasMinimized then glfwWaitEventsTimeout(MinimizedWaitTimeoutSec)
        else glfwPollEvents()

        if !glfwWindowShouldClose(window) && !stopRequested.get() then
          val minimized: Boolean = glfwGetWindowAttrib(window, GLFW_ICONIFIED) == GLFW_TRUE
          val nowNanos: Long = System.nanoTime()
          val (nextTiming, dtSec) = stepFrameTiming(frameTiming, nowNanos, minimized)
          frameTiming = nextTiming

          val frame: RenderFrame = latestFrameRef.get().nn
          val state: GameState = frame.current
          selected = selected.filter(id => state.entities.contains(id.value))
          if !controlGroups.isEmpty then controlGroups = controlGroups.prune(state.entities)
          headings.prune(state)
          projectileArcs.prune(state)
          if pendingBuildKind.isDefined then
            val hasWorker: Boolean = selected.exists: id =>
              state.entityOf(id).exists(b => b.owner == controlledPlayer && b.spec.isWorker)
            if !hasWorker then pendingBuildKind = None
          if selected.isEmpty then armedTargetOrder = None

          val netStatusOpt: Option[NetworkStatus] = latestNetRef.get()
          val (nextWaitingSince, showWaitOverlay) = updateWaitingOverlay(netStatusOpt, waitingSinceTick, nowNanos)
          waitingSinceTick = nextWaitingSince

          if minimized then
            clearTransientInput()
            stepEventsAndAudio(
              state,
              netStatusOpt,
              showWaitOverlay,
              nowNanos,
              minimized = true,
              isOnScreen = _ => false,
            )
          else
            syncCursorShape()

            val (vw, vh) = viewportSize()
            val (fbW, fbH) = framebufferSize()

            // Keyboard + RTS edge-scroll camera panning
            val (cardHeader, cardButtons) =
              CommandCard.buttonsFor(state, rules, controlledPlayer, selected, pendingBuildKind)
            val keyStep: Double = KeyboardPanTilesPerSec * dtSec
            if (pressedKeys.contains(GLFW_KEY_W) && !cardButtons.exists(_.hotkey == UiKey.W)) ||
              pressedKeys.contains(GLFW_KEY_UP)
            then camera = camera.panByTiles(0.0, -keyStep)
            if (pressedKeys.contains(GLFW_KEY_S) && selected.isEmpty) || pressedKeys.contains(GLFW_KEY_DOWN) then
              camera = camera.panByTiles(0.0, keyStep)
            if (pressedKeys.contains(GLFW_KEY_A) && selected.isEmpty) || pressedKeys.contains(GLFW_KEY_LEFT) then
              camera = camera.panByTiles(-keyStep, 0.0)
            if pressedKeys.contains(GLFW_KEY_D) || pressedKeys.contains(GLFW_KEY_RIGHT) then
              camera = camera.panByTiles(keyStep, 0.0)

            if dragStartScreen.isEmpty && panLastScreen.isEmpty && !minimapDragging then
              val (edgeDx, edgeDy) =
                EdgeScroll.deltaTiles(cursorScreen._1, cursorScreen._2, vw, vh, cursorInsideWindow, dtSec)
              if edgeDx != 0.0 || edgeDy != 0.0 then camera = camera.panByTiles(edgeDx, edgeDy)

            camera = camera
              .copy(viewport = Viewport(vw, vh, GlHudRenderer.HudBarHeight))
              .clampedToMap(rules.map.width, rules.map.height, terrainHeight.maxHeight)

            // Drain combat VFX, feedback toast & voice events
            val isOnScreen: Vec2 => Boolean = position =>
              val (sx, sy) = camera.worldToScreen(position.x.toDouble, position.y.toDouble, terrainHeight)
              sx >= 0.0 && sx <= vw && sy >= GlHudRenderer.HudBarHeight && sy <= vh
            stepEventsAndAudio(state, netStatusOpt, showWaitOverlay, nowNanos, minimized = false, isOnScreen)

            // Update GPU Fog of War texture only when tick advances
            val visionOpt: Option[VisionGrid] =
              if fogEnabled then state.fogOfWar.get(controlledPlayer.value) else None
            visionOpt.foreach(renderer.updateFogIfNeeded(state.tick.value, _))

            val timeSeconds: Float = ((nowNanos - startNanos).toDouble / NanosPerSecond).toFloat
            val alpha: Double = Interpolation.computeAlpha(nowNanos, frame.tickTimeNanos, tickDurationNanos)
            val cursorWorld: (Double, Double) = camera.screenToWorld(cursorScreen._1, cursorScreen._2, terrainHeight)
            val mmRect: MinimapRect = Minimap.layoutFor(vw, vh, rules.map.width, rules.map.height)

            overlayBatch.clear()
            BattlefieldPacker.pack(
              ground = groundBatch,
              models = models,
              overlay = overlayBatch,
              camera = camera,
              frame = frame,
              rules = rules,
              spriteKinds = spriteKinds,
              controlledPlayer = controlledPlayer,
              visionOpt = visionOpt,
              selected = selected,
              pendingBuildKind = pendingBuildKind,
              cursorWorld = cursorWorld,
              alpha = alpha,
              timeSeconds = timeSeconds,
              nowNanos = nowNanos,
              tracers = tracers,
              splashes = splashes,
              headings = headings,
              terrain = terrainHeight,
              projectileArcs = projectileArcs,
            )

            // Minimap dark frame backing
            overlayBatch.push(
              (mmRect.panelX + mmRect.panelW * 0.5).toFloat,
              (mmRect.panelY + mmRect.panelH * 0.5).toFloat,
              (mmRect.panelW * 0.5).toFloat,
              (mmRect.panelH * 0.5).toFloat,
              0.04f,
              0.055f,
              0.08f,
              0.92f,
              0f,
              InstanceBatch.SolidRectShape,
              0f,
              0f,
            )
            (dragStartScreen, dragCurrentScreen) match
              case (Some((x0, y0)), Some((x1, y1)))
                  if math.abs(x1 - x0) >= DragThresholdPx || math.abs(y1 - y0) >= DragThresholdPx =>
                val cx: Float = ((x0 + x1) * 0.5).toFloat
                val cy: Float = ((y0 + y1) * 0.5).toFloat
                val hw: Float = (math.abs(x1 - x0) * 0.5).toFloat
                val hh: Float = (math.abs(y1 - y0) * 0.5).toFloat
                overlayBatch.push(cx, cy, hw, hh, 0.31f, 1.0f, 0.47f, 0.16f, 0f, InstanceBatch.SolidRectShape, 0f, 0f)
                overlayBatch.push(
                  cx,
                  cy,
                  hw,
                  hh,
                  0.31f,
                  1.0f,
                  0.47f,
                  0.92f,
                  0f,
                  InstanceBatch.HollowRectShape,
                  DragBoxOutlinePx,
                  0f,
                )
              case _ => ()

            MinimapPacker.pack(
              batch = minimapBatch,
              rect = mmRect,
              camera = camera,
              state = state,
              rules = rules,
              controlledPlayer = controlledPlayer,
              visionOpt = visionOpt,
            )

            renderer.renderFrame(
              fbW,
              fbH,
              camera,
              groundBatch,
              models,
              overlayBatch,
              mmRect,
              minimapBatch,
              visionOpt.isDefined,
              pendingBuildKind.isDefined,
              timeSeconds,
            )

            val modeTag: String =
              if pendingBuildKind.isDefined then " [BUILD]"
              else
                armedTargetOrder match
                  case Some(mode) =>
                    (mode.tag: @switch) match
                      case ArmedTargetOrder.AttackMoveTag => " [A-MOVE]"
                      case ArmedTargetOrder.PatrolTag     => " [PATROL]"
                      case other => throw IllegalStateException(s"Unhandled ArmedTargetOrder tag: $other")
                  case None => ""

            val selRectOpt: Option[SelectionPanelRect] = currentSelectionLayout(vw, vh, mmRect)
            val selView: SelectionView =
              SelectionPanel.viewFor(state, rules, spriteKinds, controlledPlayer, selected, inspectedResourceId)
            val saturationBadges: Vector[SaturationBadge] =
              WorkerSaturation.badgesFor(state, controlledPlayer, camera, spriteKinds, terrainHeight)
            val pixelRatio: Float = (fbW.toDouble / math.max(1.0, vw)).toFloat
            val fps: Int = frameTiming.smoothedFps.toInt

            hudRenderer.render(
              HudFrameData(
                viewportWidth = vw.toFloat,
                viewportHeight = vh.toFloat,
                pixelRatio = pixelRatio,
                state = state,
                controlledPlayer = controlledPlayer,
                selected = selected,
                controlGroups = controlGroups,
                minimapRect = mmRect,
                selectionRectOpt = selRectOpt,
                selectionView = selView,
                cardHeader = cardHeader,
                cardButtons = cardButtons,
                toastOpt = toastState.map(_._1),
                modeTag = modeTag,
                fogEnabled = fogEnabled,
                vsyncEnabled = vsyncEnabled,
                cursorConfined = cursorConfined,
                fps = fps,
                networkStatus = netStatusOpt,
                showWaitOverlay = showWaitOverlay,
                saturationBadges = saturationBadges,
              ),
            )

            glfwSwapBuffers(window)

            if nowNanos - lastTitleNanos >= TitleRefreshNanos then
              val title: String = formatWindowTitle(
                baseTitle = baseTitle,
                state = state,
                controlledPlayer = controlledPlayer,
                selectedCount = selected.size,
                armedTargetOrder = armedTargetOrder,
                placingBuilding = pendingBuildKind.isDefined,
                fogEnabled = fogEnabled,
                vsyncEnabled = vsyncEnabled,
                cursorConfined = cursorConfined,
                fps = fps,
                gpuStalls = renderer.gpuStallCount,
                netStatus = netStatusOpt,
              )
              glfwSetWindowTitle(window, title)
              lastTitleNanos = nowNanos
    finally
      soundPlayerOpt.foreach(_.dispose())
      hudRendererOpt.foreach(_.dispose())
      rendererOpt.foreach(_.dispose())
      if crosshairCursor != NULL then glfwDestroyCursor(crosshairCursor)
      if window != NULL then
        Callbacks.glfwFreeCallbacks(window)
        glfwDestroyWindow(window)
      // Free the debug callback only once its context is gone, so the driver can no longer invoke it.
      debugCallback.foreach(_.free())
      glfwTerminate()
      Option(glfwSetErrorCallback(null)).foreach(_.free())
  end runGlLoop

  private def centerWindow(window: Long, width: Int, height: Int): Unit =
    val monitor: Long = glfwGetPrimaryMonitor()
    if monitor != NULL then
      Option(glfwGetVideoMode(monitor)).foreach: (mode: GLFWVidMode) =>
        glfwSetWindowPos(window, (mode.width() - width) / 2, (mode.height() - height) / 2)
  end centerWindow

  private def drainVfxEvents(
    vfxEvents: ConcurrentLinkedQueue[GameEvent],
    currentTracers: Vector[GlTracer],
    currentSplashes: Vector[GlSplash],
    currentToast: Option[(String, Long)],
    state: GameState,
    controlledPlayer: PlayerId,
    terrainHeight: TerrainHeight,
    nowNanos: Long,
    onEvent: GameEvent => Unit,
  ): (Vector[GlTracer], Vector[GlSplash], Option[(String, Long)]) =
    var tracers: Vector[GlTracer] = currentTracers.filter(_.expiresAtNanos > nowNanos)
    var splashes: Vector[GlSplash] = currentSplashes.filter(_.expiresAtNanos > nowNanos)
    var toast: Option[(String, Long)] = currentToast
    var polled: GameEvent | Null = vfxEvents.poll()
    while polled ne null do
      val evt: GameEvent = polled
      onEvent(evt)
      (evt.tag: @switch) match
        case GameEvent.WeaponFiredTag =>
          val wf: GameEvent.WeaponFired = evt.asInstanceOf[GameEvent.WeaponFired]
          tracers = tracers :+ GlTracer(
            wf.from.x.toFloat,
            wf.from.y.toFloat,
            shotHeight(state, wf.attackerId, wf.from, terrainHeight),
            wf.to.x.toFloat,
            wf.to.y.toFloat,
            shotHeight(state, wf.targetId, wf.to, terrainHeight),
            nowNanos + TracerLifetimeNanos,
          )
        case GameEvent.ProjectileImpactedTag =>
          val pi: GameEvent.ProjectileImpacted = evt.asInstanceOf[GameEvent.ProjectileImpacted]
          if pi.splashRadius.isPositive then
            splashes = splashes :+ GlSplash(
              pi.position.x.toFloat,
              pi.position.y.toFloat,
              pi.splashRadius.toFloat,
              nowNanos,
              nowNanos + SplashLifetimeNanos,
            )
        case GameEvent.InsufficientResourcesTag =>
          val ir: GameEvent.InsufficientResources = evt.asInstanceOf[GameEvent.InsufficientResources]
          if ir.playerId == controlledPlayer then
            val msg: String =
              if ir.kind.tag == ResourceKind.GasTag then "Not enough gas!" else "Not enough minerals!"
            toast = Some((msg, nowNanos + ToastLifetimeNanos))
        case GameEvent.SupplyBlockedTag =>
          val sb: GameEvent.SupplyBlocked = evt.asInstanceOf[GameEvent.SupplyBlocked]
          if sb.playerId == controlledPlayer then
            toast = Some(("Supply blocked! Build a Supply Depot", nowNanos + ToastLifetimeNanos))
        case GameEvent.TechPrerequisiteMissingTag =>
          val tm: GameEvent.TechPrerequisiteMissing = evt.asInstanceOf[GameEvent.TechPrerequisiteMissing]
          if tm.playerId == controlledPlayer then
            toast = Some(("Tech prerequisite missing!", nowNanos + ToastLifetimeNanos))
        case GameEvent.PlacementBlockedTag =>
          val pb: GameEvent.PlacementBlocked = evt.asInstanceOf[GameEvent.PlacementBlocked]
          if pb.playerId == controlledPlayer then
            toast = Some((PlacementBlockedMessage, nowNanos + ToastLifetimeNanos))
        case GameEvent.SiteUnreachableTag =>
          val su: GameEvent.SiteUnreachable = evt.asInstanceOf[GameEvent.SiteUnreachable]
          if su.playerId == controlledPlayer then
            toast = Some((SiteUnreachableMessage, nowNanos + ToastLifetimeNanos))
        case _ => ()
      polled = vfxEvents.poll()
    (tracers, splashes, toast)
  end drainVfxEvents

  /** Where a shot leaves or hits `id`; the entity may already be gone when its event is drawn. */
  private def shotHeight(state: GameState, id: EntityId, pos: Vec2, terrainHeight: TerrainHeight): Float =
    val wx: Double = pos.x.toDouble
    val wy: Double = pos.y.toDouble
    state.entityOf(id) match
      case Some(base) =>
        (BodyHeight.surfaceZ(base, wx, wy, terrainHeight) + BodyHeight.center(base)).toFloat + ShotAboveCenter
      case None =>
        terrainHeight.heightAt(wx, wy).toFloat + DefaultShotHeight
  end shotHeight

  private def formatWindowTitle(
    baseTitle: String,
    state: GameState,
    controlledPlayer: PlayerId,
    selectedCount: Int,
    armedTargetOrder: Option[ArmedTargetOrder],
    placingBuilding: Boolean,
    fogEnabled: Boolean,
    vsyncEnabled: Boolean,
    cursorConfined: Boolean,
    fps: Int,
    gpuStalls: Long,
    netStatus: Option[NetworkStatus],
  ): String =
    val econ: String = state.playerOf(controlledPlayer) match
      case Some(p) => s"MIN:${p.minerals} GAS:${p.gas} SUP:${p.supplyUsed}/${p.supplyCap}"
      case None    => ""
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
    val fogStr: String = if fogEnabled then "ON" else "OFF"
    val vsyncStr: String = if vsyncEnabled then "ON" else "OFF"
    val lockStr: String = if cursorConfined then " [LOCK]" else ""
    val netStr: String = netStatus.fold("")(st => s" ${WorldPicking.formatNetBadge(st)}")
    val endPrefix: String = MatchBanner.forOutcome(state.outcome, controlledPlayer).fold("")(_.titlePrefix)
    s"$endPrefix$baseTitle | $econ | Sel:$selectedCount$modeTag | " +
      s"Fog:$fogStr | FPS:$fps | GPU waits:$gpuStalls | VSync:$vsyncStr$lockStr$netStr"
  end formatWindowTitle

end GlClient
