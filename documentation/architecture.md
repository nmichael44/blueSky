# BlueSky RTS — Engine & Game Architecture

> **Living Architectural Reference.** Read this document at the start of any development session to align on BlueSky's design philosophy, locked-in decisions, module boundaries, invariants, and roadmap.

---

## 1. Vision & Core Philosophy

**BlueSky** is a Real-Time Strategy (RTS) game engine and game inspired by StarCraft 2 (with room to innovate on factions, economy, and mechanics once the core engine is playable), written in **Scala 3** using **Functional Programming** and **Cats Effect 3**.

### The Golden Rule: Functional Core, Effectful Shell
We enforce a strict, compile-time boundary between pure simulation and effectful runtime:

1. **Pure Functional Core (`modules/core`):**
   - **Zero `cats-effect` / `IO`**, zero graphics, zero wall-clock time, zero `scala.util.Random`, zero networking.
   - The entire game world advances via a single pure, deterministic transition function:
     ```scala
     def step(
       state: GameState,
       commands: Vector[PlayerCommand],
       rules: GameRules
     ): (GameState, Vector[GameEvent])
     ```
2. **Effectful Runtime (`modules/engine`):**
   - Powered by **Cats Effect 3** and **fs2**.
   - Owns the fixed-timestep simulation loop (~20 Hz), `CommandSource[F]`, immutable snapshot publishing (`SignallingRef[IO, RenderFrame]`), domain event broadcasting (`fs2.concurrent.Topic[IO, GameEvent]`), replay I/O, and fiber lifecycle management (`Resource` / `Supervisor`).

### Critical Concurrency Principle: Coarse Fibers + Deterministic Fork-Join Parallelism
We explicitly **reject** modeling individual units as long-lived Cats Effect fibers or actors ("1 fiber per unit"). Per-unit concurrency destroys determinism, causes heavy synchronization overhead during collision/combat checks, and breaks replays.

Instead, we maximize multi-core CPU utilization through **two complementary layers of Cats Effect 3 parallelism**:
1. **Inter-Subsystem Concurrency (Coarse-Grained Fibers):** Separate fibers run the Simulation Loop, JavaFX Renderer, AI Bot Thinkers (one or more fibers per AI player), Audio/VFX, and Network/Replay I/O concurrently with zero locks thanks to immutable `GameState` snapshots.
2. **Intra-Tick Deterministic Fork-Join Parallelism (`parTraverse` / `parSequence`):** Because every simulation phase reads a **frozen immutable `GameState`** and emits pure `(Vector[WorldDelta], Vector[GameEvent])` with zero shared mutable state, heavy phases are designed as **pure, shardable functions in `core`** and executed **in parallel across all CPU cores in `engine`** via Cats Effect 3's work-stealing compute pool (`Parallel[F]` / `parTraverse`), then joined in **strict deterministic order** before reduction:
   - **Flow-Field Computation:** Compute multiple independent destination flow fields in parallel, merging into the cache in sorted `TileCoord` order.
   - **Movement & Steering:** Partition moving entities into deterministic chunks (above a granularity threshold, e.g., `>= 64` entities), compute steering/separation concurrently across cores, and merge transform updates in ascending `EntityId` order.
   - **Combat & Target Acquisition:** Partition armed entities into deterministic chunks, run lock-free `SpatialGrid` target queries concurrently, and concatenate emitted deltas in ascending `EntityId` order.
   - **Per-Player Fog of War:** Compute each player's `VisionGrid` concurrently (`players.parTraverse(...)`) since player vision grids are completely independent.

> **Determinism Guarantee:** Parallelism is strictly **fork-join over read-only immutable state** with **deterministic merge ordering**. Results are 100% bit-identical regardless of thread scheduling or CPU core count.

---

## 2. Locked-In Architectural Decisions

| Area | Decision | Rationale |
| :--- | :--- | :--- |
| **Determinism & Math** | `opaque type Fixed = Long` (48.16 fixed-point arithmetic) + pure `DeterministicRng` (`SplitMix64`) stored in `GameState`. | Guarantees 100% bit-identical cross-machine determinism (immune to CPU/JVM FPU and JIT FMA differences). Enables tiny command-only replays and lockstep multiplayer. |
| **Purity & Performance** | 100% immutable `GameState` and referentially transparent APIs; **local mutation allowed inside hot pure functions** (e.g., local `Array` frozen to `IArray` on return). | Preserves referential transparency and thread safety while avoiding excessive GC pressure in spatial grid construction, flow-field BFS, and Fog of War updates. |
| **Entity Modeling** | **Hybrid ECS** with global `IntMap`s: `entities: IntMap[EntityBase]` + separate optional component `IntMap`s. | Avoids OOP inheritance; 1 `IntMap` lookup gets `(kind, owner, transform)` while optional behaviors (`vitals`, `orders`, `combat`, `harvesters`, `producers`, `resources`, `buffs`) stay decoupled with strong structural sharing. |
| **Entity Identity** | `opaque type EntityId = Int` (monotonic counter, never reused). Ownership is **not** bit-packed into `EntityId`. | Keeps identity stable across ownership changes (mind control, capturing neutral structures) so attack orders, homing projectiles, and control groups never break. |
| **Deterministic Ordering** | Use `scala.collection.immutable.IntMap[A]` for all entity component tables. | `IntMap` iterates in strict ascending `Int` key order (unlike `HashMap`), eliminating hash-order nondeterminism across runs/JVMs. |
| **State Transitions** | **Phase + Delta/Event Reducer** pattern (`Read -> Emit WorldDelta/GameEvent -> Pure Reducer`). | Eliminates nested `state.copy` spaghetti, guarantees fair simultaneous combat (no ID-order bias), handles chained reactions cleanly, and makes systems trivially unit-testable. |
| **Command Pipeline** | Lockstep-ready `CommandSource[F]` abstraction from Phase 1. | Local play (`inputDelay = 0`), deterministic replay playback, and network lockstep multiplayer all plug into the exact same interface without touching `core` or the sim loop. |
| **Multiplayer Topology** | **Lightweight Relay Server** (`modules/server`) + deterministic lockstep over `fs2-io` **TCP (`TCP_NODELAY`)** with Room-Code lobbies and periodic `StateHash` desync checks. | Each client runs the full `core` simulation locally; the server only validates `PlayerId`, aggregates tiny `PlayerCommand` turns, checks `StateHash`, and handles NAT/firewalls cleanly (matching SC2 / AoE2:DE). Wire protocol lives in pure `modules/protocol` so transport is swappable later. |
| **Visual Renderer** | **JavaFX (OpenJFX)** hardware-accelerated 2D `Canvas` + HUD in a pluggable `renderer` module (Phase 3). | Modern, hardware-accelerated JVM UI with VSync `AnimationTimer` and easy HUD layouts. Swappable later for LibGDX, LWJGL, or a web frontend via `SignallingRef[IO, RenderFrame]`. |
| **Multi-Core Parallelism** | **Cats Effect 3 `Parallel[F]` (`parTraverse`)** for intra-tick deterministic fork-join + coarse subsystem fibers. | Exploits multi-core CPUs to the max (parallel flow fields, sharded steering/combat, per-player fog of war, concurrent AI & rendering) while keeping `core` 100% pure and preserving bit-identical determinism via deterministic merge order. |
| **Testing Stack** | `munit` + `munit-cats-effect` + `cats-effect-testkit` (`TestControl`) + `munit-scalacheck`. | Idiomatic Typelevel/CE3 testing: native `IO` suites, instant virtual-time simulation loop tests via `TestControl`, and property-based tests for math & determinism invariants. |

---

## 3. High-Level Runtime Architecture

```mermaid
flowchart LR
    subgraph Inputs["Concurrent Input Producers (CE3 Fibers)"]
        UI["JavaFX Input / UI"]
        AI["AI Bot Fibers"]
        NET["Network / Replay Stream"]
    end

    subgraph Runtime["Cats Effect 3 Engine Runtime"]
        CS["CommandSource[IO]\n(Local / Replay / Lockstep)"]
        SIM["Simulation Loop Fiber\n(Fixed Timestep 20 Hz)"]
        SNAP["Latest Snapshot\n(SignallingRef[IO, RenderFrame])"]
        EVT["Event Bus\n(fs2 Topic[IO, GameEvent])"]
    end

    subgraph PureCore["Pure Functional Core (No IO)"]
        STEP["step(GameState, Commands, GameRules)\n-> (GameState, Vector[GameEvent])"]
    end

    subgraph Consumers["Decoupled Consumers (CE3 Fibers)"]
        REND["JavaFX Renderer\n(Interpolated 60+ FPS)"]
        AUDIO["Audio / VFX / Match Stats"]
        REC["Replay Recorder"]
    end

    UI --> CS
    AI --> CS
    NET --> CS
    CS --> SIM
    SIM <--> STEP
    SIM --> SNAP
    SIM --> EVT
    SNAP --> REND
    SNAP -. "Fog-filtered view" .-> AI
    EVT --> AUDIO
    CS -. "Log (Tick, PlayerCommand)" .-> REC
```

### Runtime Mechanics
- **Fixed Timestep (20 Hz / 50 ms per tick):** Driven by `Clock[IO].monotonic` with a time accumulator. Simulation logic always advances by exactly `1` logical tick—never variable `dt`—preserving determinism regardless of machine speed.
- **Render Interpolation:** `SignallingRef[IO, RenderFrame]` holds `RenderFrame(prev: GameState, curr: GameState, tickTimeNanos: Long)`. The JavaFX `AnimationTimer` runs at 60–144 FPS and linearly interpolates entity positions between `prev` and `curr` based on elapsed fraction `alpha in [0, 1]`. Because `GameState` is immutable, reading snapshots requires **zero locks**.
- **AI Fibers:** AI agents observe fog-filtered snapshots asynchronously on separate CE3 fibers and submit `PlayerCommand`s into `CommandSource[IO]`—identical to a human player. AI computation never blocks the simulation tick and never breaks determinism.
- **Structured Concurrency:** A match runs inside a `Resource[IO, MatchHandle]` backed by a CE3 `Supervisor`. Ending a match cleanly cancels all fibers (sim loop, AI bots, event subscribers) with no leaked threads.

---

## 4. Data Modeling (`modules/core`)

### 4.1 Opaque Primitive Types
Zero-overhead type safety via Scala 3 `opaque type`:
- `opaque type EntityId = Int`
- `opaque type PlayerId = Int` (`0` = Neutral, `1..N` = Players)
- `opaque type UnitKindId = Int`
- `opaque type AbilityId = Int`
- `opaque type Tick = Long`
- `opaque type Fixed = Long` (48.16 fixed-point: `1.0 == 65536L`, precision `~0.000015`)

### 4.2 Static Blueprints (`GameRules`) vs. Dynamic State (`GameState`)
- **`GameRules` (Immutable, loaded once per match):**
  - `unitSpecs: IntMap[UnitSpec]` (max HP, shield, energy, armor, move speed, radius, sight range, movement layer, weapon spec, mineral/gas cost, supply cost/provided, build time, building footprint, prerequisites).
  - `abilitySpecs: IntMap[AbilitySpec]`
  - `terrain: StaticMap` (width, height, base walkability, buildability, elevation, ramps).
- **`GameState` (Immutable, updated every tick):**
  ```scala
  final case class EntityBase(
    kind: UnitKindId,
    owner: PlayerId,
    transform: Transform // pos: Vec2, facing: Fixed, radius: Fixed
  )

  final case class GameState(
    tick: Tick,
    rng: DeterministicRng,
    nextEntityId: EntityId,
    obstacleVersion: Int, // bumped when buildings are placed/destroyed (invalidates cached flow fields)
    players: IntMap[PlayerState],

    // Universal entity table (every physical object on the map)
    entities: IntMap[EntityBase],

    // Optional / specialized component tables
    vitals: IntMap[Vitals],
    velocities: IntMap[Vec2],
    orders: IntMap[OrderQueue],
    combat: IntMap[CombatState],
    harvesters: IntMap[HarvesterState],
    producers: IntMap[ProductionQueue],
    underConstruction: IntMap[ConstructionState],
    resources: IntMap[ResourceNode],
    buffs: IntMap[Vector[ActiveBuff]],
    projectiles: IntMap[Projectile],

    // Derived per-tick structures (rebuilt deterministically in Phase 7)
    dynamicBlocked: BitSet, // tiles currently occupied by buildings
    spatialGrid: SpatialGrid,
    fogOfWar: IntMap[VisionGrid] // per PlayerId
  )
  ```

---

## 5. Tick Pipeline & Phase/Delta Reducer Pattern

Every tick executes a fixed, deterministic pipeline of pure phases:
```scala
type Phase = (GameState, GameRules) => (Vector[WorldDelta], Vector[GameEvent])
```

### The 7 Phases
1. **`CommandPhase`:** Validates and ingests this tick's `Vector[PlayerCommand]` (sorted deterministically by `(playerId, index)`), translating them into order queue updates, production requests, build placements, or ability casts.
2. **`EconomyPhase`:** Advances worker harvesting state machines, building construction progress, production queues, unit spawning, and resource income.
3. **`MicroFsmPhase`:** Evaluates each unit's `OrderQueue` (`Idle`, `Move`, `AttackMove`, `Attack`, `Gather`, `Build`, `Cast`, `Patrol`) and handles auto-acquiring enemies within acquisition range.
4. **`MovementPhase`:** Computes/looks up flow fields, blends steering & local separation forces (via `SpatialGrid`), resolves terrain/building collisions, and emits `BatchUpdateTransforms` / velocity updates.
5. **`CombatPhase`:** Ticks weapon cooldowns, fires hitscan or projectile attacks, advances active projectiles, triggers impacts and AoE splash `DealDamage` deltas, and ticks timed `ActiveBuff` durations.
6. **`ResolutionPhase`:** Applies all damage deltas, processes entity deaths (`hp <= 0`), runs a bounded fixed-point loop for chained on-death effects (e.g., explosive splash deaths), updates player supply, and checks victory/defeat conditions.
7. **`VisionAndSpatialPhase`:** Rebuilds `SpatialGrid` and per-player `VisionGrid` (Fog of War) for the next tick using referentially transparent local mutation (`Array` -> frozen `IArray`).

### Delta vs. Event Separation
- **`WorldDelta` (private to `core`):** Internal state mutations (`DealDamage`, `BatchUpdateTransforms`, `SpawnUnit`, `DestroyEntity`, `AddResources`, `SetOrderQueue`, `SpawnProjectile`, etc.). Only `Reducer.applyDeltas` modifies `GameState`.
- **`GameEvent` (public, published to `fs2.Topic`):** External domain notifications (`WeaponFired`, `UnitDied`, `BuildingCompleted`, `NotEnoughMinerals`, `PlacementBlocked`, `PlayerDefeated`, etc.) consumed by UI, audio, VFX, and telemetry.

### Key Invariants
- **Simultaneous Fairness:** Within any phase, all entities read the same frozen `GameState` from the start of the phase; simultaneous lethal attacks trade kills fairly rather than favoring lower `EntityId`s.
- **Deterministic Conflict Resolution:** If two players/units contend for the same resource or build tile on the same tick, the Reducer validates preconditions in deterministic order—the first succeeds, the second fails gracefully with a `GameEvent`.

---

## 6. Core RTS Subsystems

### 6.1 Map & Coordinate System
- **Discrete Tile Grid (`IArray[Tile]`):** Stores terrain type (`Walkable`, `Blocked`, `Buildable`) and `Elevation`. Buildings snap to integer tile footprints (`2×2`, `3×3`, `4×4`) and update `dynamicBlocked` + `obstacleVersion`.
- **Continuous World Space (`Vec2(Fixed, Fixed)`):** `1.0` world unit = 1 tile width. Units have circular collision `radius: Fixed` and a `MovementLayer` (`Ground` or `Air`).

### 6.2 Spatial Partitioning (`SpatialGrid`)
- Coarse uniform grid (e.g., `4×4` tiles per cell) rebuilt once per tick in `VisionAndSpatialPhase` using a local mutable `Array` frozen to `IArray`.
- Answers *"all entities within radius $R$"* in $O(1)$ local cell lookups, returning results in deterministic `EntityId` order.

### 6.3 Pathfinding & Steering (Flow Fields + Boids Separation)
- **Flow Fields:** A single BFS/Dijkstra outward from `goalTile` (using local mutable `Array`s inside a pure function) generates a direction vector per tile routing around cliffs and buildings. Cached deterministically by `(goalTile, obstacleVersion)`.
- **Determinism Rule:** Pathfinding runs **synchronously and budget-capped** inside `MovementPhase` (never asynchronously on arbitrary CE3 fibers) so path availability is 100% identical across machines.
- **Local Steering:** Blends flow-field direction (or direct line-of-sight when unobstructed) + neighbor separation force from `SpatialGrid` + smooth wall/building sliding.

### 6.4 Fog of War (`VisionGrid`)
- Per-player byte/2-bit grid (`Unexplored`, `Shroud`, `Visible`) updated from friendly entities' `sightRange` (respecting elevation/high ground later).
- Used both by the JavaFX renderer and to filter `GameState` before passing snapshots to AI fibers (preventing AI maphacking).

---

## 7. Multiplayer Architecture (Lightweight Relay Server)

BlueSky is designed as a **deterministic lockstep multiplayer RTS** backed by a standalone, headless **Lightweight Relay Server**.

### 7.1 Topology & Responsibilities
- **Clients run the full simulation:** Each player's machine runs the exact same pure `core` simulation at 20 Hz from an identical `(scenarioId, seed, rulesHash)` starting state. Unit positions, HP, projectiles, and map state are **never** streamed over the network—only compact `PlayerCommand`s are exchanged.
- **What the Relay Server (`modules/server`) DOES:**
  1. **Room-Code Lobbies:** Hosts multiple concurrent matches in isolated Cats Effect 3 `Supervisor` scopes. Players create a room (receiving a room code) or join an existing room code and ready up.
  2. **Match Initialization:** Assigns `PlayerId`s (`1..N`), generates the match `seed: Long`, verifies `rulesHash: Long` across clients, sets `inputDelayTicks` and `hashIntervalTicks`, and broadcasts `MatchStart`.
  3. **Canonical Turn Aggregation & Anti-Spoofing:** Collects `SubmitTurn(tick, commands, stateHashOpt)` from every connected player for turn `T`, enforces that every command's `playerId` matches the authenticated socket (preventing opponent command spoofing), sorts deterministically, and broadcasts `TurnBundle(tick, allCommands)` to all participants.
  4. **Desync Detection:** Compares periodic `StateHash` values submitted by clients (e.g., every 20 ticks / 1 second). On mismatch, broadcasts `DesyncDetected(tick, hashes)` and saves the match's `ReplayLog` for post-mortem debugging.
  5. **Disconnect & Timeout Handling:** Detects dropped connections (`EOF`) and stalled turns via a single supervised watchdog fiber (`RelaySettings.turnTimeout`, default `15s`, swept every `RelaySettings.timeoutSweepInterval`, default `1s`) that tracks each room's last turn-progress timestamp, closes timed-out client sockets, and broadcasts `PlayerDisconnected` (`ClientClosed` / `TurnTimeout` / `ProtocolError`) to remaining players:
     - **In lobby:** Removes the disconnected slot and broadcasts an updated `RoomUpdated` roster.
     - **Mid-match with `< 2` players remaining (e.g., 1v1):** Halts the match immediately, clears buffered `pendingTurns`, and ignores any late in-flight `SubmitTurn` frames so no 1-player `TurnBundle`s are broadcast or recorded.
     - **Mid-match with `>= 2` players remaining (e.g., 3+ player FFA/team matches):** Immediately re-evaluates `drainReadyTurns` over the remaining active players (excluding the dropped player's stale pending hashes/commands) so any turn only waiting on the disconnected player broadcasts without deadlocking.
  6. **Server-Side Replay Recording:** Because the server sees every `TurnBundle`, it records non-empty turns per match (`RecordedMatch`) and retains completed rooms in a bounded FIFO cache (`RelaySettings.maxCompletedRecordedMatches`, default `256`, `0` for immediate eviction on room close) while never evicting active matches.
- **What the Relay Server DOES NOT DO:**
  - It **never** executes `Simulation.step`, pathfinding, combat, AI, or rendering—keeping per-match CPU and memory footprint minimal and allowing zero JavaFX dependencies on the server.

### 7.2 Transport & Wire Framing (`modules/protocol`)
- **Transport (v1):** `fs2-io` **TCP with `TCP_NODELAY = true`** (disabling Nagle's algorithm so small turn packets flush immediately). Because lockstep requires every turn in strict order, TCP provides kernel-managed reliability, ordering, NAT/firewall traversal, and clean disconnect detection (matching StarCraft 2 and Age of Empires II: DE).
- **Binary Framing:** Length-prefixed big-endian binary frames `[4-byte length][1-byte tag][payload]`, with a `ProtocolVersion` check during the initial handshake.
- **Transport-Agnostic Codecs:** All wire message ADTs (`ClientMessage`, `ServerMessage`) and pure binary codecs live in `modules/protocol` (depending only on `core`), keeping the transport cleanly swappable (e.g., to a redundant-UDP transport later) without changing `core`, `engine`, or room/turn logic.

### 7.3 Lockstep Turn Flow & Input Delay

```mermaid
sequenceDiagram
    participant C1 as Client 1 (Player 1)
    participant S as Lightweight Relay Server
    participant C2 as Client 2 (Player 2)

    C1->>S: CreateRoom(name, scenarioId)
    S-->>C1: RoomCreated(roomCode, playerId=1)
    C2->>S: JoinRoom(roomCode, name)
    S-->>C1: RoomUpdated(players)
    S-->>C2: RoomUpdated(players)
    C1->>S: SetReady(true)
    C2->>S: SetReady(true)
    S-->>C1: MatchStart(seed, scenarioId, rulesHash, playerId=1, inputDelay=3)
    S-->>C2: MatchStart(seed, scenarioId, rulesHash, playerId=2, inputDelay=3)

    Note over C1,C2: Pre-seed empty turns 0..2 and start 20 Hz simulation immediately

    C1->>S: SubmitTurn(tick=3, cmds, stateHashOpt)
    C2->>S: SubmitTurn(tick=3, cmds, stateHashOpt)
    Note over S: Validate playerId per socket, sort deterministically,<br/>verify stateHash if present, record ReplayLog
    S-->>C1: TurnBundle(tick=3, allCommands)
    S-->>C2: TurnBundle(tick=3, allCommands)
```

- **Input Delay Buffer:** At match start, `NetworkCommandSource[F]` pre-populates empty turns for ticks `0 .. inputDelay - 1` (default `inputDelay = 3` ticks = `150 ms`). Commands issued locally during tick `T` are stamped for target tick `T + inputDelay` and sent immediately. As long as one-way latency is below `inputDelay * 50 ms`, the simulation runs smoothly at 20 Hz with zero stalls.
- **Natural Lockstep Stalls:** Because `SimulationEngine[F]` calls `commandSource.commandsForTick(prev.tick)` every tick, if `TurnBundle(T)` has not yet arrived (e.g., due to a TCP retransmit or lagging peer), `NetworkCommandSource[F]` semantically suspends the simulation fiber until `TurnBundle(T)` arrives—never skipping tick `T`—while JavaFX keeps rendering at 60+ FPS and displays the current `NetworkStatus` (`Connected`, `WaitingForTurn`, `Desynced`, `Disconnected`).

### 7.4 Deterministic `StateHash` (`modules/core`)
- `StateHash.compute(state: GameState): Long` computes a pure, deterministic 64-bit hash (e.g., FNV-1a / SplitMix-mixed) over `tick`, `rng`, `nextEntityId`, `obstacleVersion`, `winner`, and all authoritative `IntMap` tables (`players`, `entities`, `vitals`, `velocities`, `orders`, `combat`, `harvesters`, `producers`, `underConstruction`, `resources`, `projectiles`, `dynamicBlocked`) in strict ascending key order.
- Clients report `stateHash` every `hashIntervalTicks` (default `20` ticks = 1 second) inside `SubmitTurn`.

---

## 8. Multi-Module Project Structure

Enforcing architectural boundaries at compile time via `build.sbt`:

```text
blueSky/
├── build.sbt
├── documentation/
│   └── architecture.md        # This document
└── modules/
    ├── core/                  # Pure Scala 3 ONLY (NO cats-effect, NO JavaFX, NO networking).
    │                          # Fixed math, Vec2, RNG, GameState, StateHash, Rules, Phases, Reducer, Pathfinding.
    ├── protocol/              # Pure Scala 3, depends on: core.
    │                          # Wire message ADTs (ClientMessage, ServerMessage) & versioned binary codecs.
    ├── transport/             # Depends on: protocol. Cats Effect 3 + fs2-io.
    │                          # Shared length-prefixed TCP framing (FramedSocket) over fs2.io.net.Socket.
    ├── engine/                # Depends on: core, protocol, transport. Cats Effect 3 + fs2-io.
    │                          # CommandSource[F] (Local, Scripted, NetworkCommandSource), Fixed-timestep loop,
    │                          # SignallingRef, Topic, ParallelStepper, Replays.
    ├── server/                # Depends on: core, protocol, transport. Cats Effect 3 + fs2-io (NO JavaFX).
    │                          # Standalone headless Lightweight Relay Server (IOApp): rooms, turn aggregation,
    │                          # anti-spoofing, StateHash desync detection, server-side ReplayLog.
    ├── ai/                    # Depends on: core, engine.
    │                          # Asynchronous CE3 AI bot fibers reading fog-filtered snapshots.
    ├── renderer/              # Depends on: core, engine. OpenJFX (JavaFX).
    │                          # Interpolated 2D Canvas, camera pan/zoom, box-select, HUD, NetworkStatus overlay.
    └── app/                   # Depends on: core, engine, ai, renderer, protocol.
                               # IOApp entry point wiring local skirmish or networked multiplayer client.
```

---

## 9. First Vertical Slice & Phased Roadmap

### Vertical Slice Goal
Build a minimal, data-driven **1v1 symmetric skirmish** on a `64 × 64` arena that exercises every core RTS engine mechanic, leaving faction themes and gameplay innovations easy to iterate on once playable:
- **Economy:** Minerals + Gas + Supply (`used / cap`).
- **4 Starter Buildings:** Main Base (`4×4`, drop-off + trains workers + supply), Supply Structure (`2×2`), Basic Production (`3×3`), Advanced Production (`3×3`, requires Basic Production — exercises Tech Tree).
- **4 Starter Unit Archetypes:**
  1. **Worker** (harvesting + construction FSM)
  2. **Ranged Infantry** (hitscan combat + timed buff ability)
  3. **Fast Melee Unit** (steering, chasing, surrounding)
  4. **Heavy Artillery** (projectiles + AoE splash damage + chained deaths)
- **Victory:** Elimination (all opponent buildings destroyed).

### Implementation Phases (Completed: Phases 0–6)

- [x] **Phase 0 — Foundation & Build Setup**
  - Multi-module `build.sbt` (`core`, `engine`, `ai`, `renderer`, `app`) with Scala `3.10.1`, Java `25.0.3`, sbt `2.1.2`, Cats Effect `3.7.1`, fs2 `3.12.0`, `munit`, `munit-cats-effect`, `cats-effect-testkit`, `munit-scalacheck`, `-language:strictEquality`, `-Yexplicit-nulls`, and `-XX:+UseCompactObjectHeaders` on `app/run`.
  - Pure `core` foundation: `Fixed` (48.16 `Long` arithmetic with `Math.multiplyHigh` + exact integer `sqrt`), `Vec2`, opaque IDs (`EntityId`, `PlayerId`, `UnitKindId`, `AbilityId`, `Tick`, `TileCoord`), and `DeterministicRng` (`SplitMix64`).

- [x] **Phase 1 — Walking Skeleton (Headless Engine)**
  - Hybrid ECS `GameState` (`IntMap`s), `GameRules`, `PlayerCommand`, `WorldDelta`, `GameEvent`, pure `Reducer`, `CommandPhase`, `ResolutionPhase`, `Simulation.step`, and headless `Simulation.runScript`.
  - `engine`: lockstep-ready `CommandSource[F]` (`LocalCommandQueue`, `ScriptedCommandSource`), `RenderFrame`, 20 Hz fixed-timestep `SimulationEngine[F]` publishing to `SignallingRef` and `fs2.concurrent.Topic`.

- [x] **Phase 2a & 2b — Map, Spatial Grid, Flow Fields & Multi-Core Movement**
  - `StaticMap` (`IArray[Tile]`), `SpatialGrid` (coarse `4×4` uniform hash grid via referentially transparent local mutation), and 8-directional `FlowField` (corner-cutting prevention, `dynamicBlocked` support, doorway-centering `nextTileFrom`, and walkable-ring seeding for building goals).
  - Shardable `MovementPhase` (Ground flow-field routing, Air direct flight, Shift-queued waypoints, boids local separation, axis-separated wall sliding) with `BatchUpdateMovement`.
  - Multi-core `ParallelStepper[F]` (`Parallel[F]` / `parTraverse`) verified bit-identical to sequential `Simulation.runScript`.

- [x] **Phase 3 — JavaFX 2D Visual Client (`modules/renderer` & `modules/app`)**
  - OpenJFX `23.0.2` (OS-classifier auto-detected, isolated to `renderer` and `app`) with `Camera` (pan + cursor-anchored clamped zoom), `Interpolation` (20 Hz -> 60+ FPS), and `JavaFxClient` (`Dispatcher.parallel[F]`, lock-free snapshot mirror, clean implicit exit on window close).
  - Click/drag-box selection, right-click + Shift-queued move orders, `S` stop, WASD/scroll/middle-drag camera, and live HUD.

- [x] **Phase 4 — Economy, Buildings, Production & Tech Tree**
  - `ResourceNode` (`Minerals` / `Gas`), continuous `HarvesterState` worker FSM, `ProductionQueue` with `SupplyBlocked` enforcement, `ConstructionState` (marking/clearing `dynamicBlocked` footprints & bumping `obstacleVersion`), `supplyProvided`, and Tech Tree `prerequisites` (`GameState.hasCompletedBuilding`).
  - JavaFX visuals for Mineral patches, Gas geysers, building footprints & progress bars, worker cargo dots, `Min / Gas / Sup` HUD, right-click-to-gather, and `T` to train.

- [x] **Phase 5 — Combat, Projectiles, AoE Splash, Fog of War & Victory**
  - `WeaponSpec` (hitscan & homing projectiles + AoE `splashRadius`), `CombatState`, `Projectile`, `UnitOrder.Attack` / `AttackMove`, fair simultaneous lethal trades, per-player `VisionGrid` (`Unexplored`, `Shroud`, `Visible`), and elimination `MatchWon` victory detection.
  - 4-stage multi-core `ParallelStepper[F]` parallelizing **Flow Fields**, **Movement Shards**, **Combat Shards**, and **Per-Player Fog of War** via `parTraverse`.
  - JavaFX combat tracers, flying projectiles, AoE splash rings, Fog of War overlay (`F` toggle), `A + LMB` Attack-Move, `RMB` focus-fire, Victory banner, and Blue Artillery Tanks + Marines + Scouts vs. Red Base + Marines.

- [x] **Phase 6 — Cats Effect 3 AI Bot Fibers & Deterministic Replays**
  - `ReplayLog`, `RecordingCommandSource[F]`, and `ReplayVerifier` proving live matches replay bit-identically.
  - `FogView.forPlayer` (prevents AI maphacking) and asynchronous `SkirmishBot[F]` fiber controlling Red (mining, training, base defense, coordinated `AttackMove` counterattacks) in `Main.scala`.
  - **Test status:** All **17 test suites** across `core`, `engine`, `ai`, and `renderer` passing with zero compiler warnings under `sbt z x`.

### Active Roadmap: Phase 7 — Lightweight Relay Server & Deterministic Lockstep Multiplayer

- [x] **Phase 7a — Deterministic `StateHash` & Wire Protocol (`modules/core`, `modules/protocol`)**
  - Add pure `StateHash.compute(state: GameState): Long` and `ScenarioId` / `RulesHash` helpers in `core`.
  - Create `modules/protocol` with `ClientMessage` / `ServerMessage` ADTs, `ProtocolVersion`, and length-prefixed binary framing/codecs, verified with ScalaCheck round-trip property tests.
- [x] **Phase 7b — Headless Lightweight Relay Server (`modules/server`)**
  - Add `fs2-io` TCP (`TCP_NODELAY`) server `IOApp` with Room-Code lobby management (`CreateRoom`, `JoinRoom`, `SetReady`, `MatchStart`).
  - Implement per-room lockstep turn aggregation, socket-bound `PlayerId` anti-spoofing, periodic `StateHash` desync detection, disconnect/timeout handling, and server-side `ReplayLog` capture.
  - Verify with automated loopback integration tests (multiple concurrent rooms, desync detection, disconnect handling).
- [x] **Phase 7c — Lockstep Client `NetworkCommandSource[F]` (`modules/engine`)**
  - Implement `NetworkCommandSource[F]` over `fs2-io` TCP (`TCP_NODELAY`) with pre-seeded input-delay buffer, semantic fiber suspension on late turns, `SignallingRef[F, NetworkStatus]`, and periodic `StateHash` reporting in `SimulationEngine[F]`.
  - Verify with end-to-end 2-client loopback tests proving bit-identical final `GameState` across two independent `SimulationEngine` instances.
- [x] **Phase 7d — Multiplayer Client Wiring & HUD (`modules/app`, `modules/renderer`)**
  - Add client connection/lobby CLI flags (`--server host:port`, `--create`, `--join <code>`) and local player perspective wiring (Player 1 vs. Player 2 Fog of War & command ownership).
  - Surface `NetworkStatus` in the JavaFX HUD (`Waiting for opponent...`, `Desync detected`, `Opponent disconnected`).

---

## 10. Other Future Directions (Post-Phase 7)

Once networked 1v1 multiplayer is playable end-to-end, future sessions can pick from:

1. **RTS UX & Playability Polish (`modules/renderer`):**
   - Click-to-place buildings from Workers with green/red tile footprint previews (`Supply Depot`, `Barracks`, `Factory`).
   - Interactive **Minimap** (click/drag to jump camera, showing Fog of War & unit blips).
   - Control Groups (`Ctrl+1..9` / `1..9`) and a bottom **Command Card** HUD.
   - Persistent replay file save/load + **JavaFX Replay Viewer** (pause, 2x/4x speed, scrubbing).
2. **Gameplay Innovation & Asymmetric Factions (`modules/core`):**
   - Active abilities & timed buffs (`ActiveBuff`s: cloaking/detection, shields, dash/blink, area denial, or original BlueSky mechanics).
   - A truly asymmetric 2nd faction with distinct economy/building mechanics.
   - High-ground vision & combat advantage, capturable neutral objectives/watchtowers.
3. **Scale, Transport & AI Depth (`modules/core`, `modules/ai`, `modules/server`):**
   - Flow-Field LRU cache keyed by `(goalTile, obstacleVersion)` + 500-unit multi-core performance benchmarks.
   - Smarter AI bots (expanding to natural bases, constructing buildings, scouting, microing damaged units).
   - Optional redundant-UDP transport behind `modules/protocol` if lower packet-loss recovery latency is needed on lossy Wi-Fi.
