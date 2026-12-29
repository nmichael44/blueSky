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
1. **Inter-Subsystem Concurrency (Coarse-Grained Fibers):** Separate fibers run the Simulation Loop, LWJGL 3 Renderer, AI Bot Thinkers (one or more fibers per AI player), Audio/VFX, and Network/Replay I/O concurrently with zero locks thanks to immutable `GameState` snapshots.
2. **Intra-Tick Deterministic Fork-Join Parallelism (`parTraverse` / `parSequence`):** Because every simulation phase reads a **frozen immutable `GameState`** and emits pure `(Vector[WorldDelta], Vector[GameEvent])` with zero shared mutable state, heavy phases are designed as **pure, shardable functions in `core`** and executed **in parallel across all CPU cores in `engine`** via Cats Effect 3's work-stealing compute pool (`Parallel[F]` / `parTraverse`), then joined in **strict deterministic order** before reduction:
   - **Flow-Field Computation:** Compute multiple independent destination flow fields (per player and goal) in parallel, merging into each player's cache in sorted `TileCoord` order.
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
| **Entity Modeling** | **Hybrid ECS** with global `IntMap`s: `entities: IntMap[EntityBase]` + separate optional component `IntMap`s. | Avoids OOP inheritance; 1 `IntMap` lookup gets `(spec, owner, transform)` (direct immutable `UnitSpec` flyweight ref with zero per-tick `specOf` lookups) while optional behaviors (`vitals`, `orders`, `combat`, `harvesters`, `producers`, `resources`, `buffs`) stay decoupled with strong structural sharing. |
| **Entity Identity** | `opaque type EntityId = Int` (monotonic counter, never reused). Ownership is **not** bit-packed into `EntityId`. | Keeps identity stable across ownership changes (mind control, capturing neutral structures) so attack orders, homing projectiles, and control groups never break. |
| **Deterministic Ordering** | Use `scala.collection.immutable.IntMap[A]` for all entity component tables. | `IntMap` iterates in strict ascending `Int` key order (unlike `HashMap`), eliminating hash-order nondeterminism across runs/JVMs. |
| **State Transitions** | **Phase + Delta/Event Reducer** pattern (`Read -> Emit WorldDelta/GameEvent -> Pure Reducer`). | Eliminates nested `state.copy` spaghetti, guarantees fair simultaneous combat (no ID-order bias), handles chained reactions cleanly, and makes systems trivially unit-testable. |
| **Command Pipeline** | Lockstep-ready `CommandSource[F]` abstraction from Phase 1. | Local play (`inputDelay = 0`), deterministic replay playback, and network lockstep multiplayer all plug into the exact same interface without touching `core` or the sim loop. |
| **Multiplayer Topology** | **Lightweight Relay Server** (`modules/server`) + deterministic lockstep over `fs2-io` **TCP (`TCP_NODELAY`)** with Room-Code lobbies and periodic `StateHash` desync checks. | Each client runs the full `core` simulation locally; the server only validates `PlayerId`, aggregates tiny `PlayerCommand` turns, checks `StateHash`, and handles NAT/firewalls cleanly (matching SC2 / AoE2:DE). Wire protocol lives in pure `modules/protocol` so transport is swappable later. |
| **Visual Renderer** | A single **LWJGL 3** (`OpenGL 4.6 Core` + `GLFW` + `NanoVG`, Windows-only target) GPU client in `modules/renderer-gl` (Phases 5a/5b complete, `OpenAL` voices; replay viewer and sound effects still to come). The provisional JavaFX client was removed once the GL client reached parity. Shared presentation-agnostic UI logic (camera, picking, command card, minimap, selection panel, control groups) lives in `modules/ui`. | Decoupled behind `SignallingRef[IO, RenderFrame]` and `CommandSource[IO]`, so the presentation layer (GPU instancing, SDF shaders, edge-scrolling, 144 FPS, and a future 3D battlefield) evolves without disrupting `core` or `engine`. |
| **Multi-Core Parallelism** | **Cats Effect 3 `Parallel[F]` (`parTraverse`)** for intra-tick deterministic fork-join + coarse subsystem fibers. | Exploits multi-core CPUs to the max (parallel flow fields, sharded steering/combat, per-player fog of war, concurrent AI & rendering) while keeping `core` 100% pure and preserving bit-identical determinism via deterministic merge order. |
| **Testing Stack** | `munit` + `munit-cats-effect` + `cats-effect-testkit` (`TestControl`) + `munit-scalacheck`. | Idiomatic Typelevel/CE3 testing: native `IO` suites, instant virtual-time simulation loop tests via `TestControl`, and property-based tests for math & determinism invariants. |

---

## 3. High-Level Runtime Architecture

```mermaid
flowchart LR
    subgraph Inputs["Concurrent Input Producers (CE3 Fibers)"]
        UI["LWJGL 3 Input / UI"]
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
        REND["LWJGL 3 Renderer\n(Interpolated 60+ FPS)"]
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
- **Fixed Timestep (20 Hz / 50 ms per tick):** Driven by `Clock[IO].monotonic` using **monotonic target-deadline pacing** (`stepUntilDeadline` in `SimulationEngine`). Each tick advances the target deadline by `tickDuration` (`50 ms`), absorbing OS sleep jitter and minor overruns (`<= 2` ticks) with zero cumulative clock drift, while resyncing `deadline = now + tickDuration` after longer stalls (`> 100 ms`, e.g., lockstep network waits) so the engine never fast-forwards a burst of catch-up ticks. Simulation logic always advances by exactly `1` logical tick—never variable `dt`.
- **Render Interpolation:** `SignallingRef[IO, RenderFrame]` holds `RenderFrame(prev: GameState, curr: GameState, tickTimeNanos: Long)`. The LWJGL 3 render loop runs at 60–144 FPS and linearly interpolates entity positions between `prev` and `curr` based on elapsed fraction `alpha in [0, 1]`. Because `GameState` is immutable, reading snapshots requires **zero locks**.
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
- `opaque type Tick = Long` (`Tick.TicksPerSecond = 20` / `Tick.TicksPerSecondFixed` as the single simulation rate source of truth)
- `opaque type Fixed = Long` (48.16 fixed-point: `1.0 == 65536L`, precision `~0.000015`)

### 4.2 Static Blueprints (`GameRules`) vs. Dynamic State (`GameState`)
- **`GameRules` (Immutable, loaded once per match):**
  - `unitSpecs: IntMap[UnitSpec]` (max HP, shield, energy, armor, move speed, radius, sight range, `visionElevationBonus`, precomputed shared unboxed `sightMask: IArray[Int]` interned across unit types in `GameRules.fromSpecs`, precomputed per-tick movement/combat constants `isBuilding` / `maxStepPerTick` / `maxStepPerTickSq` / `attackReach`, movement layer, weapon spec, mineral/gas cost, supply cost/provided, build time, building footprint, prerequisites, plus `UnitSpec.Resource` sentinel for neutral resource nodes).
  - `abilitySpecs: IntMap[AbilitySpec]`
  - `terrain: StaticMap` (width, height, base walkability, buildability, ramps, and precomputed `elevations: IArray[Int]` / `maxElevation` / `hasElevation`).
- **`GameState` (Immutable, updated every tick):**
  ```scala
  final case class EntityBase(
    spec: UnitSpec,      // direct immutable flyweight ref (def kind: UnitKindId = spec.kind)
    owner: PlayerId,
    transform: Transform // pos: Vec2, facing: Fixed, radius: Fixed
  )

  final case class GameState(
    tick: Tick,
    rng: DeterministicRng,
    nextEntityId: EntityId,
    dropoffVersion: Int,  // bumped when completed dropoffs spawn/complete/die (invalidates harvester cache)
    players: IntMap[PlayerState],

    // Universal entity table (every physical object on the map)
    entities: IntMap[EntityBase],

    // Optional / specialized component tables
    vitals: IntMap[Vitals],
    velocities: IntMap[Vec2],
    orders: IntMap[OrderQueue],
    combat: IntMap[CombatState],
    projectiles: IntMap[Projectile],
    resources: IntMap[ResourceNode],
    harvesters: IntMap[HarvesterState],
    cargo: IntMap[Cargo],     // resources carried by workers, kept when harvesting ends
    producers: IntMap[ProductionQueue],
    underConstruction: IntMap[ConstructionState],

    // Derived / memoized structures (excluded from StateHash)
    dropoffs: IntMap[Vector[EntityId]], // per-player completed dropoff IDs in ascending order (FogView-filtered)
    buildings: IntMap[Vector[EntityId]], // per-player building IDs in ascending order, also unfinished ones (FogView-filtered)
    dynamicBlocked: BitSet,             // authoritative building-blocked tiles (included in StateHash)
    spatialGrid: SpatialGrid,
    fogOfWar: IntMap[VisionGrid], // per PlayerId
    rememberedBuildings: IntMap[IntMap[RememberedBuilding]], // per PlayerId: enemy buildings in sight or as last seen (included in StateHash)
    outcome: MatchOutcome,   // Ongoing | Won(winner) | Draw (terminal once left Ongoing)
    flowFieldCaches: IntMap[FlowFieldCache] // per PlayerId, derived (excluded from StateHash)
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
2. **`EconomyPhase`:** Advances worker harvesting state machines, workers putting up buildings (`ConstructionPhase`), production queues, unit spawning, and resource income.
3. **`MicroFsmPhase`:** Evaluates each unit's `OrderQueue` (`Idle`, `Move`, `AttackMove`, `Attack`, `Gather`, `Build`, `HoldPosition`, `Patrol`, `Cast`) and handles auto-acquiring enemies within acquisition range and Fog-of-War visibility.
4. **`MovementPhase`:** Computes/looks up flow fields, blends steering & local separation forces (via `SpatialGrid` inside `ShardRunner`), resolves terrain/building collisions, and emits `BatchUpdateMovement` transform/velocity/order updates.
5. **`CombatPhase`:** Ticks weapon cooldowns, enforces Fog-of-War target visibility (`VisionGrid.isPositionVisible`), fires hitscan or projectile attacks, advances active projectiles, and triggers impacts and AoE splash `DealDamage` deltas. (Ticking timed `ActiveBuff` durations is planned here; see Track 4.)
6. **`ResolutionPhase`:** Processes entity deaths (`hp <= 0`) by emitting `DestroyEntity` deltas; `Reducer` updates player supply and `PlayerState.buildingCount` incrementally (masked for opponents in `FogView`), and detects building elimination in `O(players)` with zero extra allocations whenever a building is destroyed: a sole surviving building owner sets `MatchOutcome.Won`, and simultaneous destruction of every remaining player's last building sets an explicit `MatchOutcome.Draw` (each emitting one `GameEvent.MatchEnded`).
7. **`VisionAndSpatialPhase`:** Rebuilds `SpatialGrid` and per-player `VisionGrid` (Fog of War) for the next tick using referentially transparent local mutation (`Array` -> frozen `IArray`).

### Delta vs. Event Separation
- **`WorldDelta` (private to `core`):** Internal state mutations (`DealDamage`, `BatchUpdateMovement`, `SpawnEntity`, `DestroyEntity`, `AddResources`, `SetOrderQueue`, `SpawnProjectile`, etc.). Only `Reducer.applyDeltas` modifies `GameState` — using a local-only `StateAccumulator` plus `@switch` empty/single-delta fast paths so each phase allocates **at most one `GameState`** (<= 8 per tick regardless of army/worker count).
- **`GameEvent` (public, published to `fs2.Topic`):** External domain notifications (`WeaponFired`, `UnitDied`, `BuildingCompleted`, `NotEnoughMinerals`, `PlacementBlocked`, `PlayerDefeated`, etc.) consumed by UI, audio, VFX, and telemetry.

### Key Invariants
- **Simultaneous Fairness:** Within any phase, all entities read the same frozen `GameState` from the start of the phase; simultaneous lethal attacks trade kills fairly rather than favoring lower `EntityId`s.
- **Deterministic Conflict Resolution:** If two players/units contend for the same resource or build tile on the same tick, the Reducer validates preconditions in deterministic order—the first succeeds, the second fails gracefully with a `GameEvent`.

---

## 6. Core RTS Subsystems

### 6.1 Map & Coordinate System
- **Discrete Tile Grid (`IArray[Tile]`):** Stores terrain type (`Walkable`, `Blocked`, `Buildable`) and `Elevation`. Buildings snap to integer tile footprints (`2×2`, `3×3`, `4×4`) and update `dynamicBlocked`.
- **Continuous World Space (`Vec2(Fixed, Fixed)`):** `1.0` world unit = 1 tile width. Units have circular collision `radius: Fixed` and a `MovementLayer` (`Ground` or `Air`).

### 6.2 Spatial Partitioning (`SpatialGrid`)
- Coarse uniform grid (`4×4` tiles per cell) rebuilt once per tick in `SpatialPhase` using lazy per-cell buffers (allocating buffers only for populated cells and sharing `EmptyBucket` for empty cells) frozen into unboxed `IArray[IArray[Int]]` buckets.
- Provides two deterministic query paths:
  - **`foreachInRadius(center, radius, entities)(visitor: RadiusVisitor)`:** Zero-allocation traversal for occasional queries (e.g., `PlayerKnowledge`). Uses a dedicated SAM trait (`RadiusVisitor`) so `rawId: Int` and `distSq: Fixed` (`Long`) pass unboxed on the JVM with zero intermediate `ArrayBuffer`, sorting, or `Vector` allocations.
  - **`queryRadius(center, radius, entities)`:** Returns `Vector[EntityId]` sorted in strict ascending `EntityId` order for callers requiring global ID ordering (e.g., AoE splash damage).
- **Hot-Path Queries (`NearbyEntities`, `GameState.nearby`):** A flat copy of the ids, positions and radii in the grid, in cell order. Movement, target scans, and parked/holding unit checks use it, as they ask about the surroundings of every unit. It visits the same entities in the same order as `SpatialGrid.foreachInRadius`, but looks up each entity in the `IntMap` only once per state instead of once per query. `foreachEnemyInRadius` also skips cells without enemies, which `CombatPhase.findNearestEnemy` uses. It is a `lazy val` derived from `spatialGrid` and `entities`, so it is always in step with them and is not part of equality or `StateHash`.

### 6.3 Pathfinding & Steering (Flow Fields + Boids Separation)
- **Flow Fields (`FlowField`):** A single SPFA/BFS outward from `goalTile` (using referentially transparent local `Array`s frozen to `IArray`) computes downhill directions around static walls and the buildings the unit's player knows of:
  - Records the direction of a tile whenever the search finds a shorter way to it, so no second pass over the map is needed and every direction is the first step of a shortest way.
  - Precomputes a flat `IArray[Boolean]` passability mask once per tick (`buildPassabilityMask`, shared across parallel cache-miss computations) to eliminate per-neighbor `BitSet.contains` lookups.
  - Stores compact `IArray[Byte]` direction indices (`0` for none, or `1..8` into the neighbor vector table) rather than per-tile `Vec2` object references.
  - **Held tiles:** The search first treats the tiles held by units on hold position as walls. A second pass then starts from their neighbors and leads across them, to the tiles that are still without a way.
  - **Goals inside a building:** The field starts from all free tiles along the four sides of the building's `Footprint`, so units go to the side nearest to them, whatever the size of the building. All workers returning to a base share this one field. Any other blocked goal (a cliff, or a building without a free side) is approached from the nearest ring of free tiles around the goal tile.
- **Immutable Memoization (`FlowFieldCache`):** One per player in `GameState.flowFieldCaches` (`IntMap[FlowField]` keyed by packed goal tile index), together with the blocked and held tiles its entries avoid. It is dropped as soon as the player's known blocked or held tiles differ from these (routes around holding units also when nobody uses them), and an entry is recomputed when the player knows of a different building at its goal. Bounded to `64` entries with deterministic eviction of oldest inactive entries, zero allocations on hit-only ticks, and excluded from `StateHash` so cached and uncached ticks produce bit-identical state.
- **Determinism Rule:** Pathfinding runs **synchronously** inside `MovementPhase` / `ParallelStepper` (never asynchronously across ticks) so path availability is 100% identical across machines.
- **Paths Follow Player Knowledge:** Ground units find their way by `PlayerKnowledge.blockedTiles`, not by the real map: the terrain, their player's own buildings, and the enemy buildings in `rememberedBuildings` (6.4), which are those in sight at the end of the last tick and those seen before. A unit therefore walks toward an enemy building its player has never seen as if it was not there, and every path of that player is recomputed once it is discovered, or once a remembered one is seen to be gone. Collisions always use the real `dynamicBlocked`. When a player knows of no way, their units head straight for the goal until something stops them.
- **Arrival (`MovementPhase.hasArrived`, `ParkedCrowds`):** Only one unit fits on the point a group is sent to. The others have arrived as well once they touch a crowd of the player's own parked units (no order, or holding position) that covers the point, so a crowd grows outward from the first unit instead of everybody pushing for the same spot. `CrowdSpread` limits how far from the point this counts, by the size of the crowd, and `StuckSpread` allows more for a unit that hardly gets any closer. A unit without room at the point (at a wall or the edge of the map) has arrived right next to it. Harvesting workers are exempt, as `EconomyPhase` decides when they have arrived.
- **Making Way (`computeSeparation`, `makeWayDirection`):** A unit on its way ignores the parked units of its own player, so a crowd cannot turn it to and fro. Parked units without an order step aside instead, mostly at right angles to its course.
- **Hold Position (`HoldingUnits`):** Like in SC2, a ground unit that holds its position is solid for all other ground units, which slide around it (`stepAround`). Only harvesting workers pass through, so they always take the direct routes and are not pushed by it. Flow fields avoid the tiles it holds (`PlayerKnowledge.heldTiles`, for own units and visible enemies) at a cost of `HeldTileCost` each, so they lead across held tiles only where there is no way around them. A unit whose route crosses more of them than others have to is shut in (`isCutOff`): if the goal itself is held, the tiles held around it do not count. A unit that is shut in, or has only held tiles left to cross (`isAtHeldTile`), takes the direct route instead, walks up to the holding units, and pushes against them for half a second before its order ends (`hasGivenUp`, counted in `OrderQueue.blockedTicks`). A unit that has a way only gives up if a holding unit is right in front of it, not beside it. Those behind it stop when they touch it. While any unit holds its position, wide units have routes of their own (`RouteKey`), as they need larger gaps.
- **Standing Units (`StandingUnits`):** Which units are parked or hold their position is worked out once per tick, before the shards run, and shared by all of them as two `BitSet`s. The separation loop asks for this about every overlapping neighbor.
- **Local Steering & Target Handoff:** `MovementPhase.ShardRunner` blends flow-field direction + single-`sqrt` overlap-filtered neighbor separation force (`Fixed` `Long` addition is commutative and associative, so cell traversal order is bit-identical) + smooth axis-separated wall/building sliding. Uses precomputed `UnitSpec.maxStepPerTick` / `maxStepPerTickSq`, defers separation computation until a unit actually moves (skipping stationary/cooldown-engaged units), avoids redundant `sqrt`/re-normalization when `sepForce.isZero` or `toTargetDistSq >= maxStepPerTickSq`, and pushes units whose squared distance is 0 (on the same spot, or too close for `Fixed`) in opposite, precomputed directions (`deterministicOverlapNudge`). `MovementPhase.runShard` also captures `AttackMove` / `Patrol` enemy acquisitions into an ephemeral, zero-boxing `AcquiredTargets` table (`IArray[Int]` pairs) handed off directly to `CombatPhase` (eliminating duplicate `SpatialGrid` scans), and `MovementPhase.mergeShards` passes ordered `Vector[(Int, ...)]` updates directly via `WorldDelta.BatchUpdateMovement` to `Reducer` without intermediate `IntMap` construction.

### 6.4 Fog of War (`VisionGrid`) & High-Ground Occlusion
- Per-player byte grid (`Unexplored`, `Shroud`, `Visible`) updated from friendly entities' precomputed, shared row half-width circular sight masks (`base.spec.sightMask`, interned across unit types with equal `sightRange`) with zero `IntMap` lookups and zero `Fixed` math in the inner loop.
- **High-Ground Vision Occlusion:** Enforces uphill terrain occlusion via `StaticMap.elevations` and `UnitSpec.visionElevationBonus` (`0` for standard ground units, `+1` for tall Colossus-class units, `MovementLayer.Air` ignores elevation). Preserves the `java.util.Arrays.fill` row fast path whenever `!terrain.hasElevation || Air || unitElevation + visionElevationBonus >= maxElevation`, falling back to per-tile elevation checks only for low-ground spotters on multi-level maps.
- **Combat & AI Enforcement:** `VisionGrid.isPositionVisible` gates enemy acquisition and `Attack` target locking in both `CombatPhase` and `MovementPhase` (so low-ground units cannot target or shoot unseen high-ground enemies without an air/high-ground spotter), and filters `GameState` snapshots via `FogView.forPlayer` for both the renderer and AI fibers (preventing AI maphacking).
- **Remembered Buildings:** `VisionPhase` also records every enemy building a player sees in `GameState.rememberedBuildings` (position, health and construction progress). A building in the fog of war stays the way it was last seen. It is forgotten only when it is gone and the player sees a part of the ground it stood on, so neither a refused command, nor the path of a unit, nor the screen reveals that it was destroyed. A ground unit also discovers a building it walks into without seeing it (for example at the top of a ramp), and that a remembered one is gone by walking onto its ground; otherwise it would push against it forever. `PlayerKnowledge.blockedTiles`, `FogView`, the battlefield and the minimap all use this memory. A remembered building is deliberately not an attack target: a right-click on it is an ordinary move order (`WorldPicking` only picks visible enemies).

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
  6. **Server-Side Replay Recording:** Because the server sees every `TurnBundle`, it records non-empty turns per match (`RecordedMatch`) in a bounded FIFO cache (`RelaySettings.maxCompletedRecordedMatches`, default `256`, `0` for immediate eviction on room close) while never evicting active matches, and optionally persists archived matches to `.bsrep` binary replay files on disk when configured with `--replay-dir <dir>` (opt-in, disabled by default).
- **What the Relay Server DOES NOT DO:**
  - It **never** executes `Simulation.step`, pathfinding, combat, AI, or rendering—keeping per-match CPU and memory footprint minimal and allowing zero graphics dependencies on the server.

### 7.2 Transport & Wire Framing (`modules/protocol`, `modules/transport`)
- **Transport (v1):** `fs2-io` **TCP with `TCP_NODELAY = true`** (disabling Nagle's algorithm so small turn packets flush immediately). Because lockstep requires every turn in strict order, TCP provides kernel-managed reliability, ordering, NAT/firewall traversal, and clean disconnect detection (matching StarCraft 2 and Age of Empires II: DE).
- **Binary Framing & Shared `FramedSocket`:** Length-prefixed big-endian binary frames `[4-byte length][1-byte tag][payload]` implemented once in `modules/transport` (`FramedSocket`, shared by `RelayServer` and `NetworkCommandSource`) on top of pure `BinaryCodec.decodeFrameHeader` and single-pass `writeFrame`.
- **Zero-Copy Bounds-Checked Codecs:** All wire message ADTs (`ClientMessage`, `ServerMessage`) and pure binary codecs live in `modules/protocol` (depending only on `core`), using a pure bounds-checked `ByteReader` (zero `DataInputStream` / `try-catch` exceptions) with cached constant `Either` results (`RightEmptyVector`, `RightEmptyString`, pre-wrapped singleton payloads) to minimize per-turn allocations.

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
- **Natural Lockstep Stalls:** Because `SimulationEngine[F]` calls `commandSource.commandsForTick(prev.tick)` every tick, if `TurnBundle(T)` has not yet arrived (e.g., due to a TCP retransmit or lagging peer), `NetworkCommandSource[F]` semantically suspends the simulation fiber until `TurnBundle(T)` arrives—never skipping tick `T`—while the client keeps rendering at 60+ FPS and displays the current `NetworkStatus` (`Connected`, `WaitingForTurn`, `Desynced`, `Disconnected`).

### 7.4 Deterministic `StateHash` (`modules/core`)
- `StateHash.compute(state: GameState): Long` computes a pure, deterministic 64-bit hash (one multiply and shift per value, with a SplitMix64 finalizer) over `tick`, `rng`, `nextEntityId`, `outcome`, and all authoritative `IntMap` tables (`players`, `entities`, `vitals`, `velocities`, `orders`, `combat`, `harvesters`, `cargo`, `producers`, `underConstruction`, `resources`, `projectiles`, `dynamicBlocked`, `rememberedBuildings`) in strict ascending key order.
- Clients report `stateHash` every `hashIntervalTicks` (default `20` ticks = 1 second) inside `SubmitTurn`.

---

## 8. Multi-Module Project Structure

Enforcing architectural boundaries at compile time via `build.sbt`:

```text
blueSky/
├── .github/
│   ├── bench-dashboard/       # Static Chart.js performance dashboard deployed to gh-pages.
│   ├── scripts/               # compare_bench.py (PR vs main + Mermaid chart) & update_bench_history.py.
│   └── workflows/             # ci.yml, benchmark.yml (PR gating), benchmark-history.yml (gh-pages).
├── build.sbt
├── documentation/
│   └── architecture.md        # This document
└── modules/
    ├── core/                  # Pure Scala 3 ONLY (NO cats-effect, NO graphics, NO networking).
    │                          # Fixed math, Vec2, RNG, ScenarioRegistry, GameState, StateHash, Rules,
    │                          # Phases, Reducer, SpatialGrid, FlowField + FlowFieldCache.
    ├── protocol/              # Pure Scala 3, depends on: core.
    │                          # Wire message ADTs, zero-copy ByteReader binary codecs, and ReplayCodec (.bsrep v1).
    ├── transport/             # Depends on: protocol. Cats Effect 3 + fs2-io.
    │                          # Shared length-prefixed TCP framing (FramedSocket) over fs2.io.net.Socket.
    ├── engine/                # Depends on: core, protocol, transport. Cats Effect 3 + fs2-io.
    │                          # CommandSource[F] (Local, Scripted, NetworkCommandSource), monotonic-deadline
    │                          # 20 Hz SimulationEngine, SignallingRef, Topic, ParallelStepper,
    │                          # ReplayStorage, ReplayVerifier, and ReplayFormatter.
    ├── server/                # Depends on: core, protocol, transport. Cats Effect 3 + fs2-io (NO graphics).
    │                          # Standalone headless Lightweight Relay Server (IOApp): rooms, turn aggregation,
    │                          # anti-spoofing, StateHash desync detection, timeout watchdog, opt-in --replay-dir.
    ├── ai/                    # Depends on: core, engine.
    │                          # Asynchronous CE3 AI bot fibers reading fog-filtered snapshots.
    ├── bench/                 # Depends on: core, engine. Headless SC2-scale (160x160, 580-entity full match)
    │                          # warm-JIT benchmark runner (SimulationBenchmark --json) & StressScenario verification.
    ├── ui/                    # Depends on: core, engine. Presentation-agnostic UI logic for the client:
    │                          # Camera, Interpolation, WorldPicking, CommandCard, Minimap, SelectionPanel, VoiceDirector,
    │                          # ControlGroups, HeadingCache, SpriteKind, UiKey (no LWJGL / GPU code).
    ├── renderer-gl/           # Depends on: core, engine, ui. LWJGL 3 (GLFW + OpenGL 4.6 Core + NanoVG + OpenAL) client:
    │                          # DSA, persistent-mapped fenced instance ring, instanced 3D models with sun shadows, terrain &
    │                          # fog shaders, GPU minimap, NanoVG HUD, opt-in KHR_debug output (--gl-debug).
    └── app/                   # Depends on: core, protocol, engine, ai, ui, renderer-gl.
                               # IOApp entry point: local skirmish, networked multiplayer, full screen unless --window,
                               # opt-in --replay-dir, and headless --verify / --inspect CLI tools for .bsrep replays.
```

### 8.1 CI, Automated PR Benchmarking & Performance Dashboard
- **Unit & Property Test CI (`.github/workflows/ci.yml`):** Runs `sbt --batch test` across all modules on every PR and push to `main` (Corretto JDK 25, cached sbt, clean `sbt shutdown`).
- **Same-Runner PR Benchmark Gate (`.github/workflows/benchmark.yml`):** On PRs touching `core`, `engine`, `bench`, or `build.sbt`, runs `SimulationBenchmark --json` (`160×160` arena, 580 initial entities: 500 combat units + 48 mining workers + 18 base/production buildings + periodic tactical retargeting & mid-match building placement; 2-round untimed C2 JIT warmup followed by 60 warmup + 120 measured ticks for steppers and per-phase breakdown) on **both the PR head and `base.sha` back-to-back on the same VM** to cancel out cloud hardware variance.
  - Posts/updates a sticky PR comment containing side-by-side `main` vs PR end-to-end and per-phase tables, determinism verification (`Sequential == Parallel` `StateHash`), and an inline **Mermaid `xychart-beta` trend graph**.
  - **Guardrails:** Warns at `> +10%` slowdown; fails the check at `> +25%` regression, `ParallelStepper` avg `> 50 ms/tick` (20 Hz budget), or `StateHash` divergence.
- **Historical Performance Dashboard (`.github/workflows/benchmark-history.yml`):** On merges to `main`, appends the benchmark report to `bench-history.json` on the orphan `gh-pages` branch and publishes an interactive auto-scaled Chart.js dashboard (filtering the pre-cache `e06d238` outlier and toggling the 50 ms budget line off by default) at **`https://nmichael44.github.io/blueSky/`**.

### 8.2 Voice Generation Tools (Installed Outside the Repository)

The voices are made by `tools/voices`, which needs speech models: Kokoro (English), Chatterbox (Greek) and Whisper (checks what the clips say). They are only needed to **create or change** voice lines. The build, the tests and the game never use them, because the finished `.ogg` files are committed.

On the development PC they are installed in two places, about 7.4 GB in total:

| Folder | Contents | Size |
| :--- | :--- | :--- |
| `%USERPROFILE%\work\kokoro` | Python 3.12 and the Python packages. Run the generator with `.venv-chatterbox\Scripts\python.exe` in it. | 2.4 GB |
| `%USERPROFILE%\.cache\huggingface\hub` | The models: `models--hexgrad--Kokoro-82M`, `models--ResembleAI--chatterbox`, `models--mobiuslabsgmbh--faster-whisper-large-v3-turbo` | 5 GB |

**To uninstall:** once no voice line needs changing any more, delete the first folder and the three model folders in the second one. Other programs that use Hugging Face models keep theirs in the same place, so check what else is there before deleting all of it. Nothing else was installed for the voices. `tools/sounds` runs with the same Python, but only needs numpy, scipy and soundfile. To get the tools back, follow the setup in `tools/voices/README.md`, and remove or update this section when the folders change.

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

### Implementation Phases (Completed: Phases 0–11)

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
  - `ResourceNode` (`Minerals` / `Gas`), continuous `HarvesterState` worker FSM, `ProductionQueue` with `SupplyBlocked` enforcement, `ConstructionState` (marking/clearing `dynamicBlocked` footprints), `supplyProvided`, and Tech Tree `prerequisites` (`GameState.hasCompletedBuilding`).
  - JavaFX visuals for Mineral patches, Gas geysers, building footprints & progress bars, worker cargo dots, `Min / Gas / Sup` HUD, right-click-to-gather, and `T` to train.

- [x] **Phase 5 — Combat, Projectiles, AoE Splash, Fog of War & Victory**
  - `WeaponSpec` (hitscan & homing projectiles + AoE `splashRadius`), `CombatState`, `Projectile`, `UnitOrder.Attack` / `AttackMove`, fair simultaneous lethal trades, per-player `VisionGrid` (`Unexplored`, `Shroud`, `Visible`), and elimination `MatchWon` victory detection.
  - 4-stage multi-core `ParallelStepper[F]` parallelizing **Flow Fields**, **Movement Shards**, **Combat Shards**, and **Per-Player Fog of War** via `parTraverse`.
  - JavaFX combat tracers, flying projectiles, AoE splash rings, Fog of War overlay (`F` toggle), `A + LMB` Attack-Move, `RMB` focus-fire, Victory banner, and Blue Artillery Tanks + Marines + Scouts vs. Red Base + Marines.

- [x] **Phase 6 — Cats Effect 3 AI Bot Fibers & Deterministic Replays**
  - `ReplayLog`, `RecordingCommandSource[F]`, and `ReplayVerifier` proving live matches replay bit-identically.
  - `FogView.forPlayer` (prevents AI maphacking) and asynchronous `SkirmishBot[F]` fiber controlling Red (mining, training, base defense, coordinated `AttackMove` counterattacks) in `Main.scala`.
  - **Test status:** All **17 test suites** across `core`, `engine`, `ai`, and `renderer` passing with zero compiler warnings under `sbt z x`.

### Completed Roadmap: Phase 7 — Lightweight Relay Server & Deterministic Lockstep Multiplayer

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

### Completed Roadmap: Phase 8 — Architecture Hardening, CI Benchmarking & SC2-Scale Optimizations (PRs #23–#39)

- [x] **Phase 8a — Networking, Relay Server & Codec Hardening (`transport`, `protocol`, `server`, `core`)**
  - Extracted shared length-prefixed TCP framing into `modules/transport` (`FramedSocket`) with single-pass `BinaryCodec.writeFrame` (PR #23).
  - Bounded `RoomManager` completed-match `ReplayLog` retention via O(1) FIFO eviction (`maxCompletedRecordedMatches = 256`, PR #24), handled mid-match player disconnects cleanly for both `< 2` and `>= 2` remaining players (PR #26), added a supervised turn-timeout watchdog (`turnTimeout = 15s`, PR #27), and flattened `RoomManager` state transitions (PR #28).
  - Extracted pure `Scenario`, `ScenarioRegistry`, and `Skirmish80x56` into `modules/core` with `--scenario <id>` CLI support (PR #30).
  - Replaced `DataInputStream` / `try-catch EOFException` in `BinaryCodec` with a pure bounds-checked `ByteReader`, modular per-message decoder helpers, and cached constant `Either` results for zero-allocation fast paths (PRs #31–#32).
  - Enforced a strict `<= 120`-character max line length across all Scala sources and added GitHub Actions test CI (PRs #25, #28–#29).
- [x] **Phase 8b — Full-Game SC2-Scale Benchmark & Automated Performance Pipeline (`bench`, `.github/`)**
  - Created `modules/bench` (`StressScenario`, `SimulationBenchmark`, `StressScenarioSuite`) modeling a realistic `160×160` full match: 500 combat units across 4 walled/ramped lanes, 48 active workers mining minerals and gas, 18 base/production structures training reinforcements, tactical squad retargeting every 20 ticks, and mid-game building construction every 40 ticks (~23 active flow-field goals/tick, PRs #33, #35).
  - Added same-runner `PR vs main` GitHub Actions benchmark gating (`benchmark.yml`) with sticky PR delta reports + Mermaid `xychart-beta` trend charts, plus `gh-pages` Chart.js performance history (`benchmark-history.yml`, PRs #34, #38).
- [x] **Phase 8c — Simulation Hot-Path Optimizations & Pacing Accuracy (`core`, `engine`)**
  - **FlowField Caching & Compact BFS (PR #36):** Added pure immutable `FlowFieldCache` on `GameState` (keyed by goal tile index + `obstacleVersion`, bounded to 64 entries, excluded from `StateHash`) plus precomputed `IArray[Boolean]` passability masks and compact `IArray[Byte]` directions in `FlowField.compute`. Cut `FlowFields` by **~99%** (`39.19 -> 0.47 ms/tick` locally; `49.24 -> 0.49 ms/tick` on 4-vCPU CI).
  - **Zero-Allocation Spatial Traversal & Direct Movement Batching (PR #37):** Added unboxed `IArray[IArray[Int]]` buckets, lazy cell allocation in `SpatialGrid.build`, and zero-allocation `SpatialGrid.foreachInRadius` (`RadiusVisitor` SAM); eliminated temporary `Vec2` allocations in `distanceSquaredTo`; rewrote `findNearestEnemy` (lazy `vitals` lookup) and `computeSeparation` (overlap-first filter + single `sqrt`); removed intermediate `IntMap`s in `MovementPhase.mergeShards` / `BatchUpdateMovement`.
  - **Monotonic Target-Deadline Loop Pacing (PR #39):** Replaced relative per-tick sleeping in `SimulationEngine` with monotonic target-deadline scheduling (`stepUntilDeadline`) and `2 * tickDuration` stall resync, eliminating cumulative 20 Hz clock drift from OS sleep overshoot.
  - **Cumulative Phase 8 SC2-Scale Benchmark Result (`160×160`, 580 initial entities, bit-identical `StateHash = 3788890565265136432`):**
    - **Local (32 cores, Java 25):** `SequentialStepper` `45.12 -> 3.08 ms/tick` (**14.6x faster**); `ParallelStepper` `6.19 -> 1.66 ms/tick` (**3.7x faster**, **3.3%** of 50 ms budget).
    - **GitHub CI (4 vCPU, Java 25):** `SequentialStepper` `42.27 -> ~4–5 ms/tick` (**~9x faster**); `ParallelStepper` `22.04 -> ~3.2–4.1 ms/tick` (**~5.5x faster**, **~8%** of 50 ms budget).

### Completed Roadmap: Phase 9 — Core Hot-Path Micro-Optimizations & `EntityBase.spec` Flyweight (PRs #41–#49)

- [x] **Movement & `Fixed.isqrtLong` Speedups (`core`, PRs #41–#44)**
  - Eliminated redundant `Fixed.sqrt` / division calls in `MovementPhase.stepToward` (reusing `desiredDir` when `sepForce.isZero` and guarding `toTargetDistSq.sqrt` behind `toTargetDistSq >= maxStep.squared`) and precomputed `OverlapNudgeUnit` (PR #41).
  - Replaced the ~25–30 iteration branching digit-by-digit loop in `Fixed.isqrtLong` with 4 unrolled `java.lang.Long.numberOfLeadingZeros`-seeded pure-integer Newton-Raphson steps + unsigned overflow-safe adjustment (`51.30 -> 6.05 ns/call`, **8.5× faster**, 100% bit-identical `StateHash`, PRs #42–#44).
- [x] **Deduplicated `AttackMove` Scans & Cooldown Fast-Path (`core`, `engine`, `bench`, PRs #45–#46)**
  - Added ephemeral zero-boxing `AcquiredTargets` (`IArray[Int]` pairs, O(log N) binary search, lock-free across parallel combat shards) handing off `AttackMove` enemy scans from `MovementPhase` to `CombatPhase` in both `Simulation.step` and `ParallelStepper.step`. Cut `Combat` by **~75%** (`0.826 -> 0.210 ms/tick`) and `Sequential avg` by **~20%** (`2.88 -> 2.31 ms/tick`, PR #45).
  - Added 1-line cooldown fast-path in `CombatPhase.runUnitShard` skipping `resolveTarget` when `nextCooldown > 0`, avoiding 92–97% of `SpatialGrid` scans for cooling-down idle/defensive units (PR #46).
- [x] **`EntityBase.spec` Flyweight & Shared Unboxed `UnitSpec.sightMask` (`core`, `ai`, `renderer`, PRs #48–#49)**
  - Replaced `EntityBase.kind: UnitKindId` with direct immutable flyweight `EntityBase.spec: UnitSpec` (`def kind: UnitKindId = spec.kind`, `UnitSpec.Resource` for neutral resource nodes), eliminating ~25+ per-tick `rules.specOf` `Option` lookups across `core`, `ai`, and `renderer` at zero extra object size under Compressed OOPs (`Sequential p50` **-2.4%**, `Combat` **-5.7%**, PR #48).
  - Added unboxed, shared circular row-span `sightMask: IArray[Int]` directly onto `UnitSpec` (interned across equal `sightRange` specs in `GameRules.fromSpecs`, custom value-based `equals`/`hashCode` guarded by `productArity` test in `VisionGridSuite`) and rewrote `VisionGrid.update` to stamp rows via `java.util.Arrays.fill` (`VisionGrid` **-65.2%**, `0.345 -> 0.120 ms/tick`, PR #49).
- [x] **Cumulative Phase 9 SC2-Scale Benchmark Result (`160×160`, 580 initial entities, `StateHash = 469744669577161888`, 32 passing test suites):**
  - **Local (32 cores, Java 25):** `SequentialStepper` avg `45.12 -> 2.07 ms/tick` (**21.8× faster** vs. Phase 8 baseline; `p50 = 1.66 ms/tick`); `ParallelStepper` avg `6.19 -> 1.39 ms/tick` (**2.8%** of 50 ms budget; best `1.32 ms/tick`).

### Completed Roadmap: Phase 10 — Tactical Orders, High-Ground FoW, `.bsrep` Persistent Replays & Warm-JIT Bench (PRs #51–#58)

- [x] **Tactical Unit Orders (`HoldPosition` & `Patrol`) (`core`, `protocol`, `renderer`, PR #51)**
  - Added `UnitOrder.HoldPosition` (fire on enemies in weapon range without chasing) and `UnitOrder.Patrol(target, returnPoint)` (cycle between origin and destination while auto-engaging visible threats), `OrderQueue.replaceHead`, same-tick `pendingOrders` chaining in `CommandPhase.run`, rally patrol resolution in `Reducer.spawnEntity`, `StateHash` / `BinaryCodec` support, and `H` / `P` hotkeys + patrol route visuals in `renderer`.
- [x] **High-Ground Vision Occlusion & FoW Combat Visibility (`core`, `renderer`, PR #55)**
  - Added `Tile.openAt` / `wallAt` / `rampAt`, precomputed `StaticMap.elevations` / `maxElevation` / `hasElevation` / `elevationAt`, and `UnitSpec.visionElevationBonus` (`0` ground, `+1` Colossus-class, `Air` ignores elevation; included in `StateHash.rulesHash`).
  - Updated `VisionGrid.update` to enforce uphill occlusion while preserving the `java.util.Arrays.fill` fast path when `!hasElevation || Air || unitElev + bonus >= maxElevation`, enforced `VisionGrid.isPositionVisible` in `CombatPhase` and `MovementPhase`, elevated P1/P2 main-base plateaus (`elevation = 1`) in `Skirmish80x56`, and added high-ground shading in `SpriteRenderer` / `MapTextureCache`.
- [x] **`MovementPhase` Refactor, Precomputed `UnitSpec` Constants & Warm-JIT Benchmarking (`core`, `engine`, `bench`, `.github/`, PRs #52–#54, #56–#57)**
  - Extracted `MovementPhase.ShardRunner` (`-121` net lines), deferred separation/step calculations until a unit moves, removed redundant `combined.isZero`/`dir.isZero` checks, centralized `Tick.TicksPerSecond` / `Tick.TicksPerSecondFixed` in `Ids.scala`, and precomputed `isBuilding`, `maxStepPerTick`, `maxStepPerTickSq`, and `attackReach` on `UnitSpec`.
  - Added a 2-round untimed C2 JIT warmup pass in `SimulationBenchmark` before measuring steppers and per-phase breakdown, and excluded the pre-cache `e06d238` outlier / auto-scaled Y-axes on the Chart.js dashboard.
  - **Steady-State Warm-JIT Benchmark Result (`160×160`, 580 entities, bit-identical `StateHash = 469744669577161888`):**
    - **Local (32 cores, Java 25):** `SequentialStepper` `~1.84–1.86 ms/tick`; `ParallelStepper` `~0.85–0.87 ms/tick` (**1.7%** of 50 ms budget, **2.15×** parallel speedup).
    - **GitHub CI (4 vCPU, Java 25):** `ParallelStepper` dropped from `2.89 -> ~1.77–1.95 ms/tick` (**~3.5–3.9%** of 50 ms budget).
- [x] **Persistent Binary Replay Files (`.bsrep`), Headless Verifier & Inspector (`protocol`, `engine`, `server`, `app`, PR #58)**
  - Added versioned binary `ReplayFile` / `ReplayCodec` (`"BSRP"` magic, format v1, `.bsrep` extension, ascending-tick deterministic encoding, bounds-checked `ByteReader` decoding) in `modules/protocol`.
  - Added `ReplayStorage` (`save`, `load`, `defaultFileName`), `ReplayVerifier.verifyFile` (`@switch`-tagged `ReplayVerificationResult`), and `ReplayFormatter.format` in `modules/engine`.
  - Made `.bsrep` persistence **opt-in** (`--replay-dir <dir>`, disabled by default) on both `RelayServer` (on match archive) and `app` client (on match end), and added headless `--verify <file.bsrep>` and `--inspect <file.bsrep>` CLI modes in `modules/app`.
- [x] **Single-`GameState`-Per-Phase `Reducer`, Cached Harvester Dropoffs & Core Cleanup (`core`, `ai`, PRs #62–#64)**
  - Refactored `Reducer.applyDeltas` with a local-only `StateAccumulator` and `(deltas.length: @switch)` empty/single-delta fast paths so each phase allocates **at most one `GameState`** (<= 8 per tick regardless of unit/worker count), eliminated per-delta tuple/event-vector allocations, hoisted rectangle bounds checks in `canPlaceFootprint` / unified `setFootprint`, and added `ReducerSuite` with a `GameState.productArity` guard (PR #63).
  - Removed redundant raw literal aliases in `Fixed.scala` and `Ids.scala` (PR #64).
  - Combined `dropoffVersion` caching on `GameState` + `HarvesterState` (`O(1)` steady-state harvest cycles) with a derived per-player `EntityId`-only `dropoffs: IntMap[Vector[EntityId]]` index (`O(player_dropoffs)` on cache misses, filtered in `FogView`, no default args on `GameState`/`HarvesterState`), cutting `Economy` by **-22.1%** (`0.0208 -> 0.0162 ms/tick`, **34 passing test suites**, bit-identical `StateHash = 469744669577161888`, PR #62).

### Completed Roadmap: Phase 11 — Shared `ui` Module, LWJGL 3 Client (5a/5b) & Victory/Movement Fixes (PRs #66–#77)

- [x] **Shared Presentation-Agnostic `modules/ui` (`ui`, `renderer`, `core`, PRs #68, #69)**
  - Extracted `Camera`, `Interpolation`, `WorldPicking`, `CommandCard`, `Minimap`, `ControlGroups`, `SpriteKind`, and `UiKey` out of the JavaFX client into `modules/ui` so both renderers share one input/selection/command model. `SpriteKind` maps strictly by `UnitKinds` (0-based contiguous IDs) with fail-fast validation.
  - Renamed ADT tag constants from `TagFoo` to `FooTag` across the codebase (PR #69).
- [x] **Track 5a — LWJGL 3 GPU Battlefield Renderer (`renderer-gl`, `app`, PRs #70, #71)**
  - `GLFW` window (VSync toggle `V`, borderless fullscreen `F11`, cursor confinement `L` for edge-scrolling), selectable via `--renderer fx|gl`.
  - OpenGL 3.3 Core pipeline in `GlBattlefieldRenderer`: procedural terrain shader over an `RGBA8` tile texture (elevation shading, ramps, cliff shadows, AA grid), a single `glDrawElementsInstanced` call per batch for all units/buildings/resources/bars/order lines/VFX drawn as analytic SDF shapes in `sprite.frag`, and a smoothed multi-tap Fog of War shader over an `R8` `VisionGrid` texture uploaded only when the tick advances.
  - Zero-GC `InstanceBatch` (12 floats/instance), `BattlefieldPacker`, pure `EdgeScroll`, `GlKeys` → `UiKey`, and GLSL sources loaded from classpath resources; shared `HeadingCache` (dead-entity pruning) in `ui`.
  - Fixed box-selection priority (units before buildings), mixed-selection Attack-Move hotkeys, and the GL crosshair cursor (PR #71).
- [x] **Track 5b — NanoVG RTS HUD & Interactive GPU Minimap (`renderer-gl`, `ui`, PR #73)**
  - `GlHudRenderer` (NanoVG GL3, antialiased + stencil strokes): resource/supply/status top bar, command card with hotkeys/costs/disabled notes, toasts, control-group pills, network status overlays, and Victory/Defeat banner.
  - GPU minimap reusing the terrain and fog textures with a minimap projection plus instanced blips and a camera-viewport outline (`MinimapPacker`); click/drag to jump the camera, minimap-targeted move/Attack-Move/Patrol.
  - Control groups (`Ctrl+1..9` assign, `Shift+1..9` add, double-tap to center), worker building-placement ghost preview with per-tile validity, and a bottom-center `SelectionPanel` (multi-unit wireframe with click / Shift-remove / Ctrl-same-kind, single-unit detail with training/construction progress, neutral resource inspector).
- [x] **Elimination Victory & `PlayerState.buildingCount` (`core`, PRs #72, #75)**
  - Fixed elimination victory to trigger once all of an opponent's buildings are destroyed (PR #72).
  - Track per-player `buildingCount` incrementally in `Reducer` (masked in `FogView`) for zero-allocation `O(players)` victory checks at the end of `Reducer`; fail fast on negative supply/building counts; prevent same-tick resource overspend; `IntMap` + empty-command fast path in `CommandPhase` (PR #75).
- [x] **Movement Robustness & Core Cleanups (`core`, `engine`, PRs #66, #76, #77)**
  - Replaced the perpendicular corner nudge with a tangent `wallSlide` (project the blocked step onto the contact tangent of the deepest-penetrated tile) so units round convex corners, stop against flat walls, and settle in concave corners without jitter; enforce `UnitSpec.MaxGroundUnitRadius = 0.75` for moving ground units (PR #77).
  - `Vector.patch` for out-of-order dropoff insertion (PR #66) and `Vector.tabulate` instead of `Range.map(...).toVector` (PR #76).

---

## 10. Next Roadmap & Future Directions (Post-Phase 11)

> **Presentation Layer Direction:** The **LWJGL 3** client (`modules/renderer-gl`) is the only visual client. It consumes `SignallingRef[IO, RenderFrame]` and submits to `CommandSource[IO]`. The provisional JavaFX client (`modules/renderer`) has been removed. Shared UI logic belongs in `modules/ui`. Continue keeping `core`, `protocol`, `engine`, `server`, and `ai` 100% presentation-agnostic.

### Track 3 — Smarter `SkirmishBot` Macro & Micro AI (`modules/ai`)
- Expand `SkirmishBot.decide` (operating strictly on fog-filtered `FogView.forPlayer` snapshots) beyond basic mineral mining and Marine waves:
  - **Supply management:** Proactively construct `Supply Depot`s via `PlaceBuilding` when `supplyUsed + margin >= supplyCap`.
  - **Tech & production progression:** Construct additional `Barracks` and `Factory` structures, assign workers to harvest `Gas` geysers, and train mixed armies (`Marine`, `Scout`, `Artillery Tank`).
  - **Base expansion & tactical micro:** Take natural mineral/gas expansions, scout enemy bases, focus-fire low-HP targets in range, and rally defenders intelligently.

### Track 4 — Advanced Core RTS Gameplay Mechanics (`modules/core`)
- **Active abilities & timed buffs (`ActiveBuff`):** Add `abilitySpecs`, `CommandPayload.CastAbility`, and `buffs: IntMap[Vector[ActiveBuff]]` to `GameRules` / `GameState` (e.g., Marine Stimpack speed/cooldown buff, Tank Siege Mode range/splash toggle, shields/armor, cloaking/detection).
- **Persistent ground/area effects (`ActiveZone`):** First-class timed AoE zone component (`zones: IntMap[ActiveZone]`) for spells like Psionic Storm, Force Fields, and EMP pulses (distinct from units/projectiles).
- **Armor, damage types & upgrades (`UpgradeSpec`):** Unit tags (`Light`, `Armored`, `Biological`, `Mechanical`), flat armor, bonus-damage weapon modifiers, and researchable Attack/Armor upgrades for SC2-style unit counters.
- **Production polish:** Per-building rally points exist (`WorldDelta.SetRallyPoint`, Shift-queued move / attack-move / patrol / attack / gather rally orders applied to spawned units).
  - [x] Workers rallied to a mineral patch start harvesting automatically, including Shift-queued rallies such as `MoveTo -> Gather`: workers keep the queued `Gather`, and `EconomyPhase.stepQueuedGathers` attaches a `HarvesterState` once it reaches the queue head (dropping it if the patch is gone).
  - [x] `CommandPayload.CancelProduction(buildingId, queueIndex)` (wire tag 7) removes a queue slot via `WorldDelta.RemoveProductionItem` and emits `GameEvent.ProductionCancelled` with a full refund, whether the unit is queued or already training (SC2 semantics). Same-tick commands see each other's queue edits and refunds. Both clients expose it as an ESC **Cancel** card button (last slot).
  - [x] `CommandPayload.CancelConstruction(buildingId)` (wire tag 8) cancels a building under construction at a **20% cost**: an **80%** refund of its minerals/gas (rounded down, regardless of progress) via `CommandPhase.constructionRefund`. It removes the building through `WorldDelta.DestroyEntity` (freeing the footprint; the tiles can be built on from the next tick) and emits `GameEvent.ConstructionCancelled`. The builder needs no release because construction never occupies the worker. Cancelling a player's last building counts as elimination. The client exposes it as an ESC **Cancel** card button showing the refund.
  - Remaining: repair/healing.
- **Economy depth:**
  - [x] **Worker saturation (SC2 rules):** Extracting takes 40 ticks (2 s, 5 minerals per trip) for minerals and 23 ticks (1.15 s, 4 gas per trip) for gas, and one worker extracts from a resource node at a time (`EconomyPhase.NodeOccupancy`). Building harvest/dropoff reach is measured from the footprint walls (`1/4`-tile margin), so 2 workers per mineral patch and 3 workers per gas geyser are optimal. A freed node goes to the worker that has waited longest (`HarvestStage.Waiting`), then to the lowest `EntityId`. A worker that reaches a busy mineral patch waits to take over if the extracting worker is more than halfway through. Otherwise it leaves for the nearest free patch within 10 tiles, or waits if there is none, so players can gain income by pairing workers by hand. Workers on gas always wait. When a node runs out, its workers move to a free mineral patch nearby, else to the nearest patch anywhere on the map, and only go idle when no patch is left. Cargo survives every order. A worker ordered to gather the resource it already carries walks to the node, delivers the cargo, then returns to that node under the same rules. One carrying the other resource starts extracting right away and loses the old cargo when it finishes. In `Skirmish80x56` the starting workers head for the middle patch of their mineral line and fan out from there.
  - [x] `CommandPayload.ReturnCargo(entityIds)` (wire tag 9, hotkey `C` and a card button while a selected worker is loaded): loaded workers deliver first, then go on to the node they were heading for. A worker that was not harvesting takes the node of the delivered kind nearest to its base. Cursor confinement moved from `C` to `L`.
  - [x] **Refinery (SC2 rules):** Gas can only be harvested through a completed Refinery (75 minerals, 3x3 tiles, `UnitSpec.isRefinery`) of the worker's owner (`GameState.isHarvestableBy`). It goes exactly on a geyser; `Reducer` aligns geysers with the tile grid, and `ResourceNode.refineryId` records the refinery standing on one, finished or not. No other building may overlap a mineral patch or the 3x3 tiles of a geyser (`Placement.canPlace`). When a refinery is destroyed or cancelled its geyser is free again, and its workers move on to minerals, as they do when the geyser runs out. `FogView` shows `refineryId` only for refineries the bot sees or remembers. A unit caught inside a newly placed building can walk out of it.
  - [x] Workers put up buildings (SC2 rules). `PlaceBuilding` takes the full price at once and gives the worker a `Build` order (with `queued`, after its other orders). The building starts when the worker arrives and the spot is still free. `Reducer` refunds a `Build` order in full whenever it leaves a worker's queue without starting (redirected, killed, spot taken), so raw `Build` orders are rejected. A site that is taken, or that no way leads to, is refused before anything is paid. This only considers what the player knows (`PlayerKnowledge`: the terrain, visible buildings, and enemy buildings in the fog of war as last seen), so a refusal never reveals a building that was never seen, or whether a remembered one still stands. A worker that discovers the obstacle later drops the order with a full refund. `UnitSpec.constructionStyle` decides what happens next, without asking for a race: with `BuilderStays` (Terran, all current buildings) the building only progresses while its worker is there under a `Construct` order, ignoring ordinary orders until `HaltConstruction`; a halted or killed builder leaves the building paused until another worker resumes it. With `BuilderLeaves` (Protoss) the worker is free at once and the building finishes by itself. A finished refinery's builder starts harvesting from it unless it has queued orders.
- **Optional uphill combat modifiers:** Configurable miss chance or damage reduction for low-ground units firing up at spotted high-ground targets (building on Phase 10 high-ground FoW occlusion).
- [x] **SC2-scale 1v1 default map (`Skirmish160x160`):** Added `"skirmish-160x160"` ("Twin Plateaus") as `ScenarioRegistry.Default` with exact 180° rotational symmetry, SW/NE high-ground mains with 6-tile ramps, 10 base locations (80 minerals, 20 geysers, ≥ 3-tile base clearance), two central high-ground watchplateaus, shared `StandardUnits.Specs`, and shared `Scenario.buildMatchState` setup. `Skirmish80x56` remains registered via `--scenario skirmish-80x56`.
- **External data-driven map & scenario format:** Load maps/scenarios from external files rather than hardcoding Scala objects like `Skirmish160x160` and `Skirmish80x56`, enabling easy map authoring and multi-map pools.
- **Asymmetric 2nd faction & neutral map objectives:** Distinct economy/production mechanics and capturable watchtowers/Vision shrines.
- [x] **Explicit `MatchOutcome` (`Ongoing` / `Won` / `Draw`):** `GameState.outcome` replaces `winner: Option[PlayerId]`, so simultaneous last-building destruction ends cleanly in an explicit `Draw`. `WorldDelta.SetMatchOutcome` / `GameEvent.MatchEnded` replace `SetWinner` / `MatchWon`; `StateHash` encodes `Ongoing` / `Won(p)` exactly like the former `None` / `Some(p)`, and both clients render a shared `ui.MatchBanner` (Victory / Defeat / Draw).

### Track 5 — LWJGL 3 Presentation Layer & Audio (`modules/renderer-gl`)
- Build a modern, GPU-instanced **LWJGL 3** client, developed side-by-side with JavaFX until it reached parity and replaced it:
  - [x] **5a — LWJGL 3 Spike & GPU Battlefield** (PRs #70, #71; see Phase 11).
  - [x] **5b — RTS HUD & Controls (`NanoVG`)** (PR #73; see Phase 11). Still open from the original 5b scope: **in-game multiplayer lobby UI** (create/join room, ready-up) instead of CLI flags.
  - [x] **5a/5b review hardening** (PR #79): fog-filtered combat VFX and attack lines in both clients, cancellable GL window with mirror-stream failure propagation, `Dispatcher.sequential` command ordering, multiplayer fog-toggle lock, uniform `HollowRect` strokes, and a triple-buffered fenced instance ring buffer.
  - [x] **OpenGL 4.6 Core migration:** 4.6 Core context (clear failure otherwise), `GL46C` bindings and `#version 460 core` shaders with explicit uniform locations / sampler bindings, Direct State Access for all buffers, textures and the VAO (`glProgramUniform*`, `glBindTextureUnit`), a persistently and coherently mapped `InstanceRingBuffer` (`glNamedBufferStorage`, mapped once, fences mandatory) feeding `glDrawElementsInstancedBaseInstance`, and opt-in synchronous `KHR_debug` output via `--gl-debug`.
  - [x] **JavaFX client removed:** Deleted `modules/renderer` and the OpenJFX dependencies, along with `RendererKind` and the `--renderer fx|gl` flag. The LWJGL 3 client is the only client, and `--gl-debug` no longer requires `--renderer gl`. An optional follow-up is renaming `renderer-gl` / `bluesky.renderergl` to `renderer`.
  - [x] **Full screen by default:** The client starts in borderless full screen on the primary monitor. `--window` starts it in a window instead, and `F11` switches between the two. `runAll` passes `--window` to both clients, so that they do not cover each other.
  - **5c — Visual `.bsrep` Replay Viewer:** Play back any `.bsrep` replay visually with play/pause, `0.5×` / `1×` / `2×` / `4×` speed controls, observer vs. per-player Fog of War toggle, and timeline scrubbing backed by periodic `GameState` checkpoints.
  - **5d — Audio (`OpenAL`):**
    - [x] **Voices:** An announcer (alarms, notices, reasons for refused actions, match result) and unit responses, in English and Greek (`--voice en|el|off`, `M` mutes). `ui.VoiceDirector` decides what is said, from `GameEvent`s, state changes and the player's input; `ui.AnnouncerQueue` decides when, so that lines do not overlap; `SoundPlayer` in `renderer-gl` plays them. The sound files are generated from text by `tools/voices` (see its `README.md`) and committed.
    - [ ] **Sound effects and music:** `ui.SoundEffect` lists the effects, which `tools/sounds` mixes from CC0 recordings. So far there is only one, for placing a building. For the rest see `ToFix.md`. World sounds (weapon fire, explosions, machines) are spatial and fog-filtered.

### Track 6 — Multiplayer Polish, Observers & Runtime Tuning (`modules/server`, `modules/protocol`, `modules/engine`)
- **Match controls & post-game stats:** First-class lockstep `Pause`/`Resume` and `Surrender` (`GG`) commands, plus deterministic match summary stats (minerals/gas mined, units trained/lost, APM).
- **Live Observer / Spectator mode:** Read-only spectators joining a `RelayServer` room to receive live `TurnBundle`s (with optional delay) without participating in lockstep turn barriers.
- **Automated desync forensics:** On `DesyncDetected`, dump per-subsystem `StateHash` breakdowns (`entities`, `vitals`, `orders`, `combat`, `economy`, `resources`) to pinpoint the exact tick and subsystem that diverged.
- **JVM GC / frame-pacing tuning & optional UDP:** Benchmark Generational ZGC / Shenandoah vs. G1GC once the LWJGL 3 renderer is active for stutter-free 144 FPS frame pacing; optional redundant-UDP transport behind `modules/protocol` if lower packet-loss recovery latency is needed over lossy Wi-Fi.

### Track 7 — SC2-Style 3D Presentation (`modules/renderer-gl`, `modules/ui`)

**Goal:** Replace today's flat top-down presentation with a real-time 3D battlefield viewed through a tilted perspective camera (the "2.5D" RTS look of StarCraft 2 / Age of Empires IV): height-mapped terrain with cliffs and ramps, lit and shadowed animated 3D models, decals, and particle VFX.

**Why this needs no change to `core`:** The simulation is already a 2D game: `Vec2(Fixed, Fixed)` positions, circular `radius`, `MovementLayer` and discrete `StaticMap.elevations`. SC2 itself works the same way: its 3D is presentation only. Track 7 is therefore confined to `renderer-gl` (GPU code, assets) and `ui` (pure camera / picking math). `core`, `protocol`, `engine`, `server` and `ai` stay unchanged, and determinism, lockstep, replays and `StateHash` are unaffected.

**What is 2D today (and what Track 7 replaces):**
- `ui.Camera` is an orthographic pan/zoom (`originX`, `originY`, `pixelsPerTile`) with a linear `worldToScreen` / `screenToWorld`.
- `terrain.vert` / `sprite.vert` emit `z = 0`, and `GlBattlefieldRenderer` disables depth testing.
- Terrain is one map-sized quad. Elevation is only shading, and units are analytic SDF shapes in `sprite.frag`.
- `WorldPicking.selectSingleAt` / `selectInBox` and the minimap viewport outline assume screen-to-world is a scale plus an offset.

**Invariants for every Track 7 phase:**
- **Render-only geometry:** Terrain heights, model transforms, animation time and particles are derived in the renderer from interpolated snapshots, `StaticMap` and `GameEvent`s. They never feed back into the simulation, and `Float` / `Double` math stays out of `core`.
- **Unchanged command surface:** Picking still resolves to continuous world tile coordinates (`Double` → `WorldPicking.doubleToFixed`), so `CommandCard`, control groups and `PlayerCommand` emission are untouched.
- **`ui` stays LWJGL-free:** Camera matrices, frustum / ground-footprint math and ray picking live in `ui` as pure, unit-tested `Double` math. Only GPU upload and drawing live in `renderer-gl`.
- **The HUD stays screen-space:** The NanoVG HUD, command card, selection panel and the minimap's top-down projection keep working as they do today.
- **Always playable:** Every phase ships a playable client. Placeholder geometry is acceptable until art arrives.

**Art & asset strategy (no hand-made art required):**
- **Style:** Stylized low-poly with flat or soft shading, strong team colors, and lighting and post-processing doing the heavy lifting (rim light, shadows, SSAO, bloom). Simple geometry then reads as deliberate rather than cheap.
- **Procedurally generated models (primary source):** Python scripts run by headless **Blender** (free and open source; models made with it are ours to ship) build models from primitives (bevelled boxes, cylinders, extrusions, crystal clusters). They cover buildings, mechanical units (tanks, artillery, walkers, drones), resource nodes and props, with a shared palette, consistent proportions, a team-color mask and named rigid parts (`turret`, `barrel`, `leg_L`…). Each script exports glTF (`.glb`) and renders a preview PNG for review: `blender --background --python tools/assets/<model>.py`.
- **Reproducible without Blender in the build:** Scripts live under `tools/assets/`, the generated `.glb` files are committed under `renderer-gl` resources, and each script pins the Blender version it was written for (currently 5.3.1). `sbt` and CI never invoke Blender.
- **Machine-heavy first faction:** Mechanical units animate by moving rigid parts (turret yaw, barrel recoil, leg swing, hover bob), which needs no skeleton or animator. This plays to the procedural pipeline's strengths.
- **CC0 packs for organic units:** Infantry and workers start from CC0 rigged, pre-animated low-poly packs (for example Quaternius and Kenney), optionally with Mixamo animations for humanoids. They are swapped for bespoke models later if desired.
- **Shader-only assets:** Terrain textures, minerals and gas glow, fog of war and particle effects are generated in shaders or code, with no texture art.
- **`ASSETS.md` license manifest:** Records every third-party asset's source, author and license. Assets with unclear or non-commercial licenses are never committed.
- **Optional later step:** Once gameplay is fun, commission a freelance artist for a few hero units and buildings, reusing the same import pipeline.

#### 7a — Perspective Camera, Depth & Ray Picking (`ui`, `renderer-gl`)
- [x] Replace `ui.Camera` with an RTS camera rig: a ground focus point, a fixed yaw, a configurable pitch (default ~56°), a vertical FOV, and zoom by dolly distance with optional pitch easing at close range. The rig produces view, projection and view-projection matrices (a small pure `Mat4` / `Vec3` in `ui`).
- [x] Ray picking: unproject the cursor to a world ray and intersect the ground plane at the terrain height (the flat plane until 7b, then the heightfield). `selectSingleAt`, `findEnemyAt` and `findResourceAt` use the picked ground point. Air units are picked by projected screen distance at their flight altitude.
- [x] Box-select: project each candidate entity's interpolated world position to screen space and test it against the drag rectangle, as SC2 does. Today's world-space AABB is wrong under perspective.
- [x] Camera clamping, WASD / edge-scroll / middle-drag panning and cursor-anchored zoom operate on the ground plane. The visible ground footprint (the frustum's intersection with the ground) is a trapezoid. It drives the map clamp and the minimap viewport outline.
- [x] Depth buffer, added together with the 3D models in 7c. Only the model pass uses it; ground markings and screen-space overlays rely on draw order.
- [x] Tests: matrix round-trips (`project ∘ unproject`), ray / plane and ray / heightfield picking, footprint clamping at every zoom level, and box-select under perspective.

#### 7b — Heightfield Terrain, Cliffs & Projected Fog of War (`renderer-gl`, `ui`)
- [x] `TerrainMesh`: a render-only vertex grid generated once per map from `StaticMap.elevations` and ramp tiles (`4×4` sub-cells per tile). Elevation levels become a constant cliff height (`1.5` tiles). Cliffs and shores follow smoothed distances to their border (`ui.DistanceField`) instead of the square tiles, all within `Blocked` tiles, so walkable ground stays exactly flat. Each vertex carries its distance to the closest cliff, water, ramp border and main base, plus AO and `GroundCover` (vegetation and paving). The index buffer is split into chunks, and only those near the view are drawn.
- [x] A shared pure `TerrainHeight.heightAt(x, y)` sampler (in `modules/ui`) is the single source of truth for ray-heightfield picking, unit / building / resource placement height, air flight floor (`airFloorAt`), ground markings (`ground_sprite.vert` sampling an `R32F` GPU height texture), and camera clamping/zooming.
- [x] Terrain shading (`terrain3d.frag`): linear PBR sun + hemisphere ambient per theme (`sunlight.glsl`, shared with the decoration, units and buildings), real 3D terrain-to-ground shadow casting (`terrain3d_shadow`), procedural materials with one color palette per `MapTheme` (turf / ash / snow, soil with pebbles, flagstones, armored base floors and walls, border stones along plateau rims, chiselled rock faces, beaches and lava crust) whose surface slopes come from the patterns themselves (`noise.glsl`), and an on-demand build grid while placing buildings.
- [x] Fog of War moved into the terrain and model shaders (`applyFog` in `fog_sample.glsl`) over the same `R8` `VisionGrid` texture (uploaded only when the tick advances). Shroud desaturates and darkens; unexplored is black.

#### 7c — Asset Pipeline & Static 3D Models (`renderer-gl`)
- [x] glTF 2.0 loading with a small dedicated loader (`ModelMesh`, `Json`) into a single shared vertex / index buffer. Materials are baked into the vertices, and one named part per model (`turret`, `radar`) can turn around its pivot; 7d extends this to more parts. `ModelLibrary` maps `SpriteKind` and `ResourceKind` to a model and fails at startup on missing assets; `ui.BodyHeight` holds flight altitude and body heights.
- [x] Instanced drawing grouped by mesh: interpolated position, height, `HeadingCache` facing and team color per instance, through the persistently mapped `InstanceRingBuffer`. Rotations are sent as cosine and sine, computed once per instance on the CPU, so no vertex shader does trigonometry. One `glDrawElementsInstancedBaseVertexBaseInstance` call per model and pass (at most 12); a single `glMultiDrawElementsIndirect` is only worth it with many more models.
- [x] Building construction progress (the model grows from the ground up with a glowing edge) and resource nodes as models.
- [ ] In-flight projectiles as models (still screen-space glows).
- [x] A style-test spike first: one generated tank and one base structure, rendered as Blender previews and then loaded in-game, to approve the art direction before generating the full roster.
- [x] Procedural Blender model scripts under `tools/assets/` for every current unit, building and resource node; the generated `.glb` files live under `renderer-gl` resources.
- [x] Map decoration: `tools/assets/doodads.py` generates trees, plants, rocks, cliff pieces, base wall parts and landmarks. The pure `DoodadLayout` places them once per map from `StaticMap`, `MapTheme` and landmarks: anything that looks solid only on `Blocked` land, and only low clutter (grass, flowers, pebbles) on walkable ground. `GlDoodadRenderer` streams the ones near the view as instances, with wind, snow and shadows.
- [ ] CC0 packs for infantry if skeletal animation needs them. `ASSETS.md` records every third-party asset's license (see the art & asset strategy above).

#### 7d — Rigid-Part & Skeletal Animation (`renderer-gl`)
- [ ] **Rigid-part animation first:** per-instance transforms for named model parts (turret yaw toward the current target, barrel recoil on `WeaponFired`, walker leg cycles scaled by speed, hover bob, rotating radar dishes and production-building details). This covers the machine-heavy first faction with no skeletons.
- [ ] **Skeletal animation for CC0 character packs:** skinned meshes with GPU skinning (a bone-palette SSBO and per-instance animation state), used mainly for infantry and workers.
- [ ] A renderer-side animation state machine (`Idle`, `Walk`, `Attack`, `Build` / `Gather`, `Death`) driven by interpolated velocity, current orders and `GameEvent`s (`WeaponFired`, `UnitDied`, `BuildingCompleted`). Animation time is wall-clock render time and never enters `core`.
- [ ] A renderer-owned remnant list so dying units play their death animation and leave short-lived corpses or wreckage after the entity has left `GameState`.

#### 7e — Lighting, Shadows & Materials (`renderer-gl`)
- [x] A single-cascade shadow map fitted to the camera's ground footprint (the RTS camera rarely needs more cascades), with PCF filtering.
- [x] Metallic-roughness PBR-lite materials with a team-color mask, tonemapped in the model shader.
- [ ] HDR render target, SSAO, bloom, and MSAA (or FXAA / SMAA).
- [ ] Quality presets (shadow resolution, SSAO, MSAA, render scale) exposed as CLI flags first, then in a settings menu.

#### 7f — Decals, VFX & In-World Overlays (`renderer-gl`)
- [ ] Projected decals for selection rings, the move / attack-move / patrol order markers, the building placement ghost with per-tile validity (already computed in `ui`), and scorch marks.
- [ ] GPU particles for muzzle flashes, impacts, AoE splash, explosions, projectile trails and dust, all driven by `GameEvent`s and fog-filtered as today's combat VFX are.
- [x] Health / progress bars as screen-space billboards anchored to projected model tops.

#### 7g — Performance Budget & Polish (`renderer-gl`)
- [ ] Frustum culling (on the CPU over the interpolated snapshot, or GPU-driven), mesh LODs by camera distance, and GPU timer queries in a `--gl-debug` overlay.
- [ ] Target: a steady 144 FPS at 1440p with 600+ animated units on a mid-range discrete GPU, measured with a renderer benchmark scene built on the existing `bench` `StressScenario`.

**Open decisions:**
- **Custom renderer vs. engine:** Recommended: keep building on the existing OpenGL 4.6 / LWJGL stack (DSA, persistent-mapped rings, instancing and NanoVG are already in place). Revisit adopting a JVM engine (jMonkeyEngine, libGDX 3D) for rendering only if 7d / 7e cost more than expected. The simulation, networking and `ui` layers would carry over either way.
- **Art direction sign-off:** The 7c style-test spike (a generated tank and base structure) decides whether the procedural low-poly look is the direction before the full roster is generated. Bespoke commissioned art remains optional and can replace individual models later through the same pipeline.
