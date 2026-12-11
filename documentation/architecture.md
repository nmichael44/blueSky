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
| **Command Pipeline** | Lockstep-ready `CommandSource[F]` abstraction from Phase 1. | Local play (`inputDelay = 0`), deterministic replay playback, and future lockstep multiplayer all plug into the exact same interface without touching `core` or the sim loop. |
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

## 7. Multi-Module Project Structure

Enforcing architectural boundaries at compile time via `build.sbt`:

```text
blueSky/
├── build.sbt
├── documentation/
│   └── architecture.md        # This document
└── modules/
    ├── core/                  # Pure Scala 3 ONLY (NO cats-effect, NO JavaFX).
    │                          # Fixed math, Vec2, RNG, GameState, Rules, Phases, Reducer, Pathfinding.
    ├── engine/                # Depends on: core. Cats Effect 3 + fs2.
    │                          # CommandSource[F], Fixed-timestep loop, SignallingRef, Topic, Replays.
    ├── ai/                    # Depends on: core, engine.
    │                          # Asynchronous CE3 AI bot fibers reading fog-filtered snapshots.
    ├── renderer/              # Depends on: core, engine. OpenJFX (JavaFX).
    │                          # Interpolated 2D Canvas, camera pan/zoom, box-select, HUD.
    └── app/                   # Depends on: all modules.
                               # IOApp entry point wiring MatchConfig, Engine, AI, and JavaFX.
```

---

## 8. First Vertical Slice & Phased Roadmap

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

### Implementation Phases

- **Phase 0 — Foundation & Build Setup**
  - Configure multi-module `build.sbt` (`core`, `engine`, `ai`, `renderer`, `app`) with Scala `3.10.1`, Cats Effect 3, fs2, `munit`, `munit-cats-effect`, `cats-effect-testkit`, `munit-scalacheck`.
  - Implement in `core`: `Fixed` (48.16 `Long` arithmetic, `sqrt`, trig/normalization helpers), `Vec2`, opaque IDs (`EntityId`, `PlayerId`, `UnitKindId`, `Tick`), `DeterministicRng` (`SplitMix64`).
  - Full unit + ScalaCheck property test suite verifying math accuracy, overflow safety, and determinism.

- **Phase 1 — Walking Skeleton (Headless Engine)**
  - Implement minimal `GameRules`, `GameState` (Hybrid ECS), `PlayerCommand`, `WorldDelta`, `GameEvent`, `Reducer`, and `step`.
  - Implement `engine`: `CommandSource[F]` (local queue + scripted/replay source), fixed-timestep 20 Hz simulation loop, `SignallingRef[IO, RenderFrame]`, `fs2.Topic[IO, GameEvent]`.
  - Verify with `CatsEffectSuite` + `TestControl` virtual-time tests and a bit-identical replay determinism test.

- **Phase 2 — Map, Spatial Grid, Movement & Pathfinding**
  - Implement `StaticMap`, `SpatialGrid`, `MovementPhase` (direct movement -> boids separation -> cached Flow Fields + wall sliding), and `OrderQueue` (`Move`, `Patrol`, `Stop`, Shift-queuing).
  - Headless stress test: 200+ units navigating around obstacles without clipping or desyncing.

- **Phase 3 — JavaFX 2D Visual Client (`modules/renderer`)**
  - Hardware-accelerated JavaFX `Canvas` with VSync `AnimationTimer` interpolating `RenderFrame(prev, curr)`.
  - Camera pan/zoom, click & drag-box unit selection, right-click move/attack orders, basic HUD (tick/FPS, selection info, resources).

- **Phase 4 — Economy, Buildings, Production & Tech Tree**
  - Mineral/gas nodes, worker harvesting FSM, building placement validation & construction progress, production queues, rally points, supply caps, and tech prerequisites.

- **Phase 5 — Combat, Projectiles, Abilities & Fog of War**
  - Auto-acquire & `AttackMove`, weapon cooldowns, hitscan & physical projectiles, AoE splash & chained deaths, timed buffs/abilities, per-player `VisionGrid` (Fog of War), and victory/defeat detection.

- **Phase 6 — AI Opponents, Replays & Multiplayer**
  - Asynchronous CE3 AI bot fibers reading fog-filtered snapshots.
  - Persistent replay save/load + deterministic verification harness.
  - Optional lockstep networking `CommandSource[IO]` with periodic state-hash desync detection.
