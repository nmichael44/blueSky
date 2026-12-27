# To Fix

Known problems that are not fixed yet, and things that are still missing. Remove an entry when its fix is merged.

## Add sound effects and music to the game

**Missing:** The game speaks (see "Voices" below), but its only other sound is the one for placing a building. This is the list of everything that should make one, modeled on StarCraft 2 (SC2) and Age of Empires 2 (AoE2).

**Done as voice lines:** the alarms; economy and production, except for the empty production queue; all refused actions; unit responses for selecting, ordering and repeated clicks; match start and result; network problems. These can still get a plain sound under the voice.

### How SC2 and AoE2 do it

- **Two kinds of sound.** World sounds (shots, deaths, machines) come from a place on the map and are only heard near the camera. Interface sounds and alarms are for one player and are equally loud wherever the camera is. SC2 marks every sound as 3D or 2D for this.
- **Separate groups.** SC2 sorts sounds into groups such as Alert, UI, Voice, Ready, Combat, Death, Build, Gather, Movement and Music.
- **Variants.** Most SC2 sounds have several recordings, played in shuffled order, so that repeats do not get annoying. Only the lines for clicking the same unit over and over play in a fixed order.
- **Alarms tell you what is wrong.** AoE2 plays a horn when military units are attacked and a louder bell when villagers or buildings are. SC2 has separate alerts for units and buildings, and a spoken one for workers.
- **One alarm per battle.** In AoE2 a battle covers the 20x20 tiles around the first hit. It gives one alarm, and ends after 10 seconds without fighting there. Fighting elsewhere is a new battle with its own alarm. Only being hit counts, not hitting others.
- **Alerts for finished and used-up things.** SC2's list includes: worker trained, unit trained, building complete, research complete, upgrade complete, minerals exhausted, gas exhausted, unit under attack, building under attack, training error, and general error.
- **Alarms must be loud enough.** When AoE2: Definitive Edition came out, players complained that its new alarms were too subtle to notice.

Sources: [SC2 editor guide](https://s2editor-guides.readthedocs.io/New_Tutorials/04_Data_Editor/076_Sounds/), [SC2 alert list](https://github.com/Blizzard/s2client-proto/blob/master/s2clientprotocol/sc2api.proto) (`enum Alert`), [SC2 forum on alerts](https://us.forums.blizzard.com/en/sc2/t/what-kind-of-alerts-are-in-this-game/5340), [AoE2 alarm rules](https://github.com/SFTtech/openage/blob/master/doc/reverse_engineering/game_mechanics/attacking_alarm.md), [AoE2 forum on subtle alarms](https://forums.ageofempires.com/t/new-event-sounds-too-subtle/61439).

### The list

**Priority:** 1 = first version, 2 = soon after, 3 = polish.

**Signal** is how the client finds out:

- *Event*: the named `GameEvent` already exists. `GlClient.isClientEvent` lets only some of them through today.
- *Client*: the client knows by itself, from the input or from `GameState`.
- *Missing*: something has to be added first, see "Needed in the code" below.

#### Alarms (own player only, heard everywhere)

| When | Sound | Priority | Signal |
| :--- | :--- | :--- | :--- |
| Own army unit is hit by an enemy | Horn | 1 | Event: `EntityDamaged` |
| Own worker is hit by an enemy | Urgent bell, louder than the horn | 1 | Event: `EntityDamaged` |
| Own building is hit by an enemy | Same bell, or a deeper one | 1 | Event: `EntityDamaged` |
| Own building is destroyed | Heavy alarm, on top of the explosion | 2 | Event: `EntityDestroyed` |
| A paid building cannot go up: the worker finds the spot taken, for example by a building hidden in the fog of war, or finds no way to it | Special failure sound, clearly different from the error click | 1 | Event: `PlacementBlocked`, `SiteUnreachable`, not `refused` |
| A building is paused because its worker was killed | Failure sound | 2 | Client: `ConstructionState.builderId` becomes empty without a halt order |

#### Economy and production (own player only, heard everywhere)

| When | Sound | Priority | Signal |
| :--- | :--- | :--- | :--- |
| Building complete | Chime, one variant per building later | 1 | Event: `BuildingCompleted` |
| Army unit trained | "Ready" sound of that unit | 1 | Event: `EntitySpawned` |
| Worker trained | Shorter and quieter, because it happens so often | 1 | Event: `EntitySpawned` |
| A finished unit cannot appear because supply is full | Warning, once per blockage | 1 | Event: `SupplyBlocked`, but it repeats every tick |
| Mineral patch used up | Soft notice, once per mineral line | 2 | Event: `ResourceDepleted` |
| Geyser used up | Soft notice | 2 | Event: `ResourceDepleted` |
| Workers go idle because no minerals are left | Notice | 3 | Client: the worker loses its `HarvesterState` without an order |
| Production queue of a building runs empty | Very soft notice, or none | 3 | Client: `GameState.producers` |

#### Refused actions (own player only)

All of these use one short, quiet error click in the first version, because the player is already looking there. SC2 also says the reason, so spoken lines can follow.

| When | Priority | Signal |
| :--- | :--- | :--- |
| Not enough minerals or gas | 1 | Client: disabled card button. Event: `InsufficientResources` |
| Not enough supply to train | 1 | Client: disabled card button |
| Required building missing | 1 | Client: disabled card button. Event: `TechPrerequisiteMissing` |
| Building placed on a bad spot, or a Refinery away from a free geyser | 1 | Client: placement check. Event: `PlacementBlocked` |
| No way to the building site | 1 | Event: `SiteUnreachable` |
| Placing a building without a worker who can build it | 1 | Client |
| Workers sent to a geyser without a Refinery | 1 | Client |
| Order given to a worker who is busy constructing | 2 | Client: `GameState.isConstructing`. `core` ignores the order without an event |
| Fog toggle in multiplayer | 3 | Client |

#### Selecting and ordering (own player only)

All of these come from the client's own input.

| When | Sound | Priority |
| :--- | :--- | :--- |
| Select a unit | Response of that unit type. In a mixed group only one unit answers | 1 |
| Select a building | Sound typical for the building: machines, radio, drill | 1 |
| Select a building under construction | Construction noise | 3 |
| Select a mineral patch or geyser | Soft crystal or gas sound | 3 |
| Click the same unit many times | Annoyed or funny lines, in a fixed order | 3 |
| Move, Patrol, Hold Position, Stop | "Yes" response | 1 |
| Attack, Attack-Move | Aggressive response, different from "yes" | 1 |
| Gather, Return Cargo | "Yes" response of the worker | 2 |
| Resume a paused building | Same sound as for placing one (`SoundEffect.ConstructionOrdered`), plus the worker's "yes" | 1 |
| Halt construction | Tools stop | 3 |
| Set a rally point | Short marker sound | 2 |
| Order added with Shift | Same as the order, but quieter | 3 |

#### Interface (own player only)

All of these come from the client's own input.

| When | Sound | Priority |
| :--- | :--- | :--- |
| Card button clicked, or its hotkey pressed | Click | 1 |
| Train a unit | Click with a hint of "queued" | 1 |
| Cancel a unit in training, or a building under construction | Cancel sound, maybe with coins for the refund | 2 |
| Enter build mode, or arm Attack-Move or Patrol | Soft "armed" click | 2 |
| Leave build mode, or disarm with ESC or right-click | Soft "back" click | 3 |
| Control group set, added to, or recalled | Short tick | 2 |
| Click on the minimap | Nothing, or a very soft tick | 3 |

#### Combat (in the world, only where the player can see)

| When | Sound | Priority | Signal |
| :--- | :--- | :--- | :--- |
| Marine fires | Rifle burst | 1 | Event: `WeaponFired` |
| Scout fires | Missile or bolt launch | 1 | Event: `WeaponFired` |
| Artillery Tank fires | Heavy cannon, heard from further away | 1 | Event: `WeaponFired` |
| Scout projectile hits | Small impact | 1 | Event: `ProjectileImpacted` without splash |
| Artillery shell hits | Explosion with rumble | 1 | Event: `ProjectileImpacted` with splash |
| Marine bullet hits | Ricochet, or a different sound for metal and people | 3 | Event: `WeaponFired`, at its target |
| Artillery shell in flight | Falling whistle | 3 | Client: `GameState.projectiles` |
| Worker or Marine dies | Short cry | 1 | Event: `EntityDestroyed` |
| Scout is shot down | Falling engine, then a crash | 1 | Event: `EntityDestroyed` |
| Tank is destroyed | Metal explosion | 1 | Event: `EntityDestroyed` |
| Building is destroyed | Large collapse, by building size | 1 | Event: `EntityDestroyed`, but see below |
| Building is badly damaged | Fire crackling, as a loop | 3 | Client: `GameState.vitals` |

#### Work and movement (in the world, only where the player can see)

| When | Sound | Priority | Signal |
| :--- | :--- | :--- | :--- |
| Building started | Foundation thud | 2 | Event: `BuildingStarted` |
| Worker constructing | Welding and hammering, as a loop. Silent while paused | 2 | Client: `GameState.underConstruction` |
| Construction cancelled | Dismantling, not an explosion | 2 | Event: `ConstructionCancelled` |
| Worker mining minerals | Drill or laser, as a loop | 2 | Client: `HarvestStage.Gathering` |
| Worker at a Refinery | Pump or hiss | 3 | Client: `HarvestStage.Gathering` |
| Artillery Tank drives | Engine and tracks, as a loop | 2 | Client: `GameState.velocities` |
| Scout flies | Engine, as a loop | 2 | Client: `GameState.velocities` |
| Marine or Worker walks | Quiet footsteps, or none | 3 | Client: `GameState.velocities` |
| Building is training a unit | Quiet machine noise | 3 | Client: `GameState.producers` |

#### Match and network (heard everywhere)

| When | Sound | Priority | Signal |
| :--- | :--- | :--- | :--- |
| Match starts | Short opening sound | 2 | Client |
| Victory, defeat, draw | One fanfare for each | 1 | Event: `MatchEnded` |
| Waiting for the other player | Soft notice, together with the overlay | 2 | Client: `NetworkStatus.WaitingForTurn` |
| Connection lost, or the games no longer match | Warning | 2 | Client: `NetworkStatus.Disconnected`, `Desynced` |
| Player joins, leaves or is ready in the lobby | Notice | 3 | Client: `NetworkStatus.InLobby`, once the lobby has a UI |

#### Background

| What | Priority |
| :--- | :--- |
| Music during the match, quiet enough for the alarms | 2 |
| Different music while fighting | 3 |
| Wind and other ambient sound that depends on the place and the zoom | 3 |

#### Later, when the game has them

Research and upgrades complete, abilities and buffs, healing and repair, shields, cloaking and detection, dangerous areas on the ground, a watchtower captured or lost, chat messages, map pings, pause and resume, surrender, replay controls, and a second faction with its own set of sounds.

#### No sound on purpose

- Every delivery of minerals or gas (`ResourcesDeposited`): with 20 workers it would never stop.
- Workers that wait for a patch or switch to another one.
- Anything an enemy does out of sight. The client gets the events of all players, so without a check the player would hear through the fog of war.

### Rules for playing them

- **Fog of war:** World sounds of enemies only play when `FogFilter` says the place is visible. A shot is heard at its own end only: a hidden enemy that shoots at a visible unit must not give its position away.
- **Distance:** World sounds get quieter away from the middle of the view and when zoomed out, and move left and right with their place on the screen.
- **Limits:** Ten Marines fire about 17 times per second. Allow only a few copies of the same sound at once, and vary pitch and volume a little.
- **Order of importance** when too much plays at once: alarms, then errors, unit responses, combat, work and movement, ambient. Lower the music while an alarm plays.
- **Alarms:** One per battle, by the AoE2 rule above. The bell still plays if only the horn has sounded for that battle. If the fight is already on screen, play the alarm quietly or not at all.
- **One sound per action:** An order to 50 units gives one response, and units finished at the same moment give one "ready" sound per type.
- **Repeated clicks:** A new response replaces the one that is still playing. The error click plays at most a few times per second.
- **At once:** Responses play on the click, not on `OrderIssued`. That event comes after the network delay, once for every unit.
- **After the match:** No more alarms once `MatchEnded` has arrived.
- **Options:** Volume for master, music, effects, voices and alarms. Everything is already mute while the window is in the background, and `M` mutes everything.

### Needed in the code

- **More sounds at once:** `SoundPlayer` only has one source each for the announcer, responses and effects. World sounds need a pool of sources, positions and limits.
- **Cancelled buildings:** `EntityDestroyed` is also emitted for them, right after `ConstructionCancelled`, and must not sound like an explosion then. `VoiceDirector` shows how to tell.
- **`CommandRejected` is not an error sound:** It is also emitted for every soldier in a mixed group that is sent to gather, although the workers obey.
- **Sound files:** Record the source, author and license of each one in `ASSETS.md`, as for models. Never use files from SC2 or AoE2.

### Voices

Done in English and Greek, see `tools/voices/README.md`. Still open:

- **Emotion:** Unit responses need more than the generators can give. Better recordings can replace the files one by one.
- **Lobby:** Players joining, leaving or getting ready, once the lobby has a UI.
- **Captions:** Alarms and notices only have a voice, so players who mute it or cannot hear miss them.

## A unit inside a building can get stuck when ordered across it

**Problem:** A unit standing inside a building's footprint, for example because the building was placed on top of it, may never get out when its target is on the far side of the building.

**Seen with:** A worker at `(21, 18)`, on the edge of a 2x2 Supply Depot centered at `(21, 19)`, was ordered to build at tile `(20, 20)`, directly south of that depot. It had not arrived after 400 ticks. Starting outside the depot, it arrives normally.

**Likely cause** (from reading `MovementPhase`, not confirmed by debugging):

- The unit's tile is blocked, so the flow field has no next tile for it and `computeMoveDirection` heads straight for the target, through the building.
- `computeSeparation` treats the building as a neighbor to keep away from. Its push grows toward the building's center, and with `SeparationWeight` (1.5) it becomes stronger than the pull toward the target, so the unit is pushed back.

**Possible fixes:**

- Ignore a building in `computeSeparation` while the unit is inside its footprint.
- Or make a unit inside a building first walk out by the nearest side, then follow the flow field as usual. `ConstructionPhase.nearestWayOut` already does this for builders at work.

**Test to add:** Units starting at several points inside a building reach targets on all four sides of it.

**Priority:** Low once "Buildings can be placed on top of units" (below) is fixed, because units then no longer end up inside a building that way. The worker in the example stood exactly on the edge of the depot, which may still happen.

## Show how many workers mine at each base and refinery

**Missing:** The player cannot see whether a base or refinery has too few or too many workers.

**Wanted:** Text above each own Command Base and Refinery with the workers assigned to it and the number that makes sense, like in SC2: `12/16` for a base, `2/3` for a refinery.

- **Assigned:** Workers with a `HarvesterState` for one of its resources, including those on their way or carrying cargo. For a refinery that is its geyser. For a base it is the mineral patches near it; `HarvesterState.dropoffId` is not enough, because it is empty until the worker first returns cargo.
- **Second number:** SC2 uses 2 workers per mineral patch that is left, and 3 per refinery. Check whether these also fit our mining times and distances.
- **Not shown:** For enemy buildings, and for buildings that are not finished. A refinery on an empty geyser shows `0/0` or nothing.
- **Suggested:** Color the text when there are too many workers. Count in `modules/ui`, where it can be tested, and draw it in `renderer-gl`.

## Ctrl+click a unit or building to select all of its kind on the screen

**Missing:** Ctrl+click in the world does the same as a plain click. It only selects by kind in the selection panel, and only among what is already selected (`SelectionPanel.filterSameKind`).

**Wanted:** As in SC2:

- **Ctrl+click** on an own unit or building selects all own ones of the same kind that are on the screen right now. Unfinished buildings are included, whether an unfinished or a finished one was clicked.
- **Ctrl+Shift+click** adds all of them to the selection, or removes them if the clicked one is already selected.

**Notes:**

- **Where:** The mouse release in `GlClient` calls `WorldPicking.selectSingleAt`. A new function next to it in `WorldPicking` can take the clicked kind and test the projected positions like `selectInBox` does. What is behind the HUD does not count as on the screen.
- **Shift+click:** In SC2 it also removes a unit that is already selected. Ours only adds, so change both together.
- **Needed to make it useful:** With several production buildings selected, `CardAction.TrainUnit` always uses the first one it finds in the selection. It should go to the finished one with the shortest queue, so that the units are spread over all of them.

Sources: [Blizzard's SC2 guide](https://news.blizzard.com/en-us/article/4552955/game-guide-special-control), [Liquipedia](https://liquipedia.net/starcraft2/Micro_(StarCraft)).

## Units are built too quickly

**Problem:** Training a unit takes only a few seconds, so armies grow too fast. The times need to be adjusted.

| Unit | Now | SC2, about |
| :--- | :--- | :--- |
| Worker | 3 s | 12 s (SCV) |
| Marine | 4 s | 18 s |
| Scout | 5 s | 30 s (Viking) |
| Artillery Tank | 7 s | 32 s (Siege Tank) |

- **Where:** The `...BuildTicks` constants in `StandardUnits`, at 20 ticks per second.
- **Check before using the SC2 numbers:** They are from memory, and only a starting point. Our costs, mining speed and map size differ, so the right times have to be found by playing.
- **Also look at:** Buildings, which take 8 s (Supply Depot) to 18 s (Command Base) and are also much faster than in SC2. If only the units get slower, the balance between the two changes.

## A Command Base can be built right next to minerals and geysers

**Problem:** A Command Base can go directly beside a mineral line or geyser. Workers then hardly have to walk, so such a base mines much faster than it should.

**Cause:** `Placement.isClearOfResources` only checks that a building does not overlap a resource.

**Wanted:** As in SC2, a Command Base has to keep a minimum distance from every mineral patch and geyser, with or without a refinery on it. Other buildings may still go close to them.

- **How far:** 3 free tiles, like SC2 as far as we know.
- **Move the geysers:** On `Skirmish80x56` the starting bases are only 2 tiles away from their geysers, so a destroyed one could not be rebuilt in the same place. Move these four geysers 1 tile further out: `spawnGeyser(5, 22)` and `(74, 22)` to y 21, `(5, 33)` and `(74, 33)` to y 34. The minerals are far enough away.
- **Where:** `Placement`, for all buildings with `isDropoff`. The distance should be part of the game rules. `PlayerKnowledge.canPlace`, which the client asks too, then follows by itself.
- **Preview:** The placement preview checks single tiles (`Placement.isTileClearOfResources`), so it would still show such a spot as free. It should show the tiles that are too close.
- **Message:** Say why, for example "Too close to resources", instead of the general "blocked" message. This also needs a voice line.
- **Used up resources:** They no longer exist, so they no longer keep a base away.
- **Tests:** One tile too close is refused and the exact distance is accepted, for minerals, geysers and refineries. Every starting base of every scenario keeps the distance.

## The two sides of `Skirmish80x56` are not exact mirror images

**Problem:** The map is meant to be fair, but the workers of the two players walk slightly different ways. With 4 workers each, a way back to the base takes player 1 15.6 ticks and player 2 15.2 ticks, and player 2 mines 1% more in 10 minutes. With 8 workers each, player 1 mines 3% more instead. Player 1's Barracks also stands one tile closer to the middle of the map.

**Cause:** Things are placed exactly on the border between two tiles, which counts as the tile to the right (`StaticMap.worldToTile`). For player 1's minerals at x 3 that is the tile on the side of the base, for player 2's at x 77 the one on the far side. The starting workers and the patches of the expansions have the same problem. A 3x3 building cannot be centered on a border at all: it moves half a tile to the right, on both sides of the map.

The simulation itself treats both sides alike. In a test with only bases, patches and workers, all in the middle of tiles, the ways took almost equally long (within 0.1 ticks) and the difference in minerals was 0.1% at most.

**Wanted:** Both sides are exact mirror images, so that no player has an advantage.

- **Minerals and units:** Place them in the middle of tiles, as `spawnGeyser` already does.
- **Barracks:** Spawn player 2's at x 63 instead of 64.
- **Balance:** Moving the patches half a tile toward the base makes mining about 8% faster with 4 workers. Moving them half a tile away should make it slower. Decide which one fits better, together with "A Command Base can be built right next to minerals and geysers".
- **Tests:** Every building, resource and unit of player 1 has a counterpart of player 2 at the mirrored position. The mining test in `ScenarioRegistrySuite` allows a difference of 5% today, which can then be much smaller.

## Show the units queued in a building

**Missing:** The player only sees the unit being trained, with a progress bar, and how many are in the queue ("Last of 4" on the Cancel button). Which units are waiting, and in what order, is not shown. Only the last one can be canceled.

**Wanted:** As in SC2, the selection panel of a production building shows an icon for each unit in the queue, in order, with the progress on the first one. Clicking an icon cancels that unit and refunds it.

- **Where:** `SelectionPanel.viewFor` only reads the first item of `ProductionQueue.items`. It has to hand all of them to `GlHudRenderer`, and needs a hit test for clicks like `hitTestSlot`.
- **Already there:** `CommandPayload.CancelProduction` takes the position in the queue, so canceling needs no change in `core`. The Cancel button and ESC can keep canceling the last one.
- **Limit of 5 units:** Like SC2, a building takes at most 5 units, including the one in training. We have no limit today. `core` has to refuse the sixth without charging for it, also when several orders arrive in the same tick. The client disables the train buttons and says why, for example "Queue full", which also needs a voice line.
- **Several buildings selected:** The panel shows no training at all then. At least the number of queued units should be on each building's icon.

## Buildings can be placed on top of units

**Problem:** A building can be started while units stand on its site. They end up inside it and can get stuck, see "A unit inside a building can get stuck when ordered across it".

**Cause:** `Placement.canPlace` checks the terrain, other buildings and resources, but not units. A worker that reaches the site starts the building at once.

**Wanted:** Much like SC2 (from memory), a building never starts on top of a ground unit. The player's own idle units make way, and enemy units block the site. Air units never matter.

### When the order is given

| On the site | Result |
| :--- | :--- |
| Own units | Accepted, they may be gone when the builder arrives |
| Enemy ground units the player can see | Refused, with a message |
| Enemy units the player cannot see | Accepted, because refusing would reveal them |

### When the builder arrives

The building starts as soon as no ground unit is on the site. Until then the builder waits.

| On the site | What it does |
| :--- | :--- |
| The builder itself | Steps out |
| Own idle units | Step out by the nearest side |
| Own units that move or patrol | Carry on, the builder waits until they have passed |
| Own units that fight or hold position | Stay where they are |
| Enemy units, seen or not | Are never pushed, and block the site |

### The time limit (new, there is none today)

If the site is still not clear about 2 seconds (40 ticks) after the builder arrived, the order is dropped with a refund and a message, for example "Units in the way". The worker goes on with its next queued order. One rule covers enemies, units holding position, long fights and busy patrol routes, and no builder waits forever.

- **Starts on arrival,** not when the order is given, so a long walk does not count.
- **Counts ticks,** not real time. The arrival tick is part of `GameState` and `StateHash`, and also has to be in whatever `protocol` sends of the state.
- **Starts over** when the worker gets another order.
- **Already there:** `Reducer` refunds `Build` orders that are dropped before the building starts, and `ConstructionPhase.noWayEvent` tells the player when a worker gives up.
- **To tune by playing:** Too short, and a passing army cancels the building. Too long, and the player learns late that the site is blocked.

### Also needed

- **Goals inside the new building:** A patrol, move, attack-move or queued waypoint may end inside the site and can then not be reached. A unit should count as arrived at the nearest free tile, so that a patrol turns around there and a move ends. How the code handles this today has not been checked.
- **Preview:** The placement preview should show tiles with visible enemy ground units as blocked.
- **Message:** "Units in the way" also needs a voice line.
- **Where:** `Placement` and `PlayerKnowledge.canPlace` for the order, `ConstructionPhase` for waiting and the time limit, `MovementPhase` for stepping out. `ConstructionPhase.nearestWayOut` already finds the nearest side. `Reducer` must check the site again when it starts the building.
- **Tests:** One for each row of the two tables. The time limit refunds exactly once, and starts over with a new order. A refusal or message never reveals an unseen enemy before the builder arrives. A patrol with an end inside a new building keeps going back and forth. The same commands give the same `StateHash`.

### Implementation notes

- **Keep the arrival tick out of `UnitOrder.Build`:** `OrderQueue.buildsMissingFrom` uses `orders.diff(next.orders)` to refund dropped builds, and `Reducer.startBuilding` checks `queue.current.contains(UnitOrder.Build(kind, anchor))`. Adding `arrivedAt` to `UnitOrder.Build` would trigger a spurious refund when the worker arrives. Store it in a separate `GameState` table (e.g., `buildWaits: IntMap[Tick]` keyed by worker ID, included in `StateHash`). `BinaryCodec` only serializes `PlayerCommand`s, so `protocol` needs no changes.
- **Check circle-vs-footprint overlap, not just tile containment:** Use the same circle-vs-AABB test as `MovementPhase.canOccupy` when checking whether ground units are on the site (preview, starting the building, and stepping out), so wide units like an Artillery Tank (`radius = 0.75`) whose center is just outside the footprint do not partially overlap the new building. Also trigger `ConstructionPhase.nearestWayOut` whenever the builder's circle overlaps the footprint, not only when its center is inside `[minX..maxX] x [minY..maxY]`.
- **Confirmed on "Goals inside the new building":** Both `MovementPhase.stepToWaypoint` and `stepPatrol` currently require `toTargetDistSq <= ArrivalThresholdSq` (`0.25` tiles), so `MoveTo`, `AttackMove`, and `Patrol` targeting any blocked tile (building or static wall) never arrive and push against the wall forever. With PR #109's footprint seeding, a blocked goal has `field.distanceAt(currentTile) == 0` on every free side tile, which gives a clean arrival check (while keeping `!field.isReachable(currentTile)` distinct so units behind a sealed wall do not falsely arrive).
- **Phase order is already safe:** `EconomyPhase` starts buildings and updates `dynamicBlocked` before `MovementPhase` runs, so a moving unit cannot step into a site on the same tick a building starts.
- **Minor residual edge cases (outside building placement):**
  - `CommandPhase.canReachSite` passes a Shift-queued previous order's target (`lastStop`) as `from` to `PlayerKnowledge.nearestSideTile`, which calls `FlowField.compute` with `building = None`. If `lastStop` is inside a 4x4 building whose East and South sides are walled off while North/West is open, lopsided ring seeding could falsely report the site as unreachable.
  - If a production building is walled in more than `MaxSpawnSearchRings = 4` tiles deep, `EconomyPhase.radialFallbackSpawn` spawns without checking `canOccupy` and could place a unit inside a neighboring building or wall.

## `FlowFieldCache` follow-up cleanups

Remaining items from the review of `FlowFieldCache.scala` (after switching `evictExcess` to `SortedVector` in PR #117):

- **Approximate LRU instead of pure FIFO:** `insertedTicks` is only written when a field is first computed, never refreshed on reuse. A long-lived hot goal (such as a Command Base that workers return to all match) keeps its tick-0 timestamp and is evicted first the moment no worker happens to be en route on a cache-miss tick. Inside `putAll` when `computed.nonEmpty` (we are already rebuilding `updatedTicks`), refreshing the tick for active keys present in `updatedFields` keeps hot goals cached while preserving zero allocations on hit-only ticks.
- **Document soft `MaxEntries` bound (and shrink after oversubscription):** `evictExcess` intentionally never evicts `activeGoalKeys` because `MovementPhase.finishRoutes` reads every current `plan.goals` entry back out of the returned cache. Document in the Scaladoc that `size` can temporarily exceed `MaxEntries` when more than 64 distinct goals are active on one tick. Also decide whether `putAll` should still evict when `computed.isEmpty && fields.size > MaxEntries` (otherwise excess inactive entries stay retained until a future miss tick).
- **Use `Tick` instead of raw `Long`:** Change `currentTick: Long` and `insertedTicks: IntMap[Long]` to `Tick` (using `Tick.Zero` instead of `DefaultTick = 0L`), removing `.value` unwrapping in `MovementPhase.finishRoutes`.
- **Enforce `fields`/`insertedTicks` invariant:** Consider making the primary constructor private (with `FlowFieldCache.Empty` and `forBlocked` as the public entry points) so callers cannot construct or `.copy` out-of-sync `fields` and `insertedTicks` maps.
- **Make key packing symmetric:** `get(goalKey: Int)` and `activeGoalKeys: SortedVector[Int]` take pre-packed keys, while `putAll` also takes `map: StaticMap` solely to call `map.indexOf(field.goal.x, field.goal.y)` (which `MovementPhase` already computes multiple times per goal). Either pass `computed: Vector[(Int, FlowField)]` (decoupling `FlowFieldCache` from `StaticMap`) or key uniformly by `TileCoord` + `StaticMap`.
- **Additional unit tests in `FlowFieldSuite`:**
  - Deterministic `(tick, key)` tie-breaking when multiple inactive entries share the same tick (lower `goalKey` evicted first).
  - Overwriting an existing `goalKey` (e.g., replaced building footprint on the same tile) replaces the `FlowField` and updates its tick without increasing `size`.
  - Oversubscribed active goals (`> MaxEntries` active on one tick): all active goals stay retrievable on that tick and excess entries are evicted once inactive.

## Health bars get wider but not thicker on large screens

**Problem:** Health and progress bars look like thin lines at 4K. Since PR #120 the view shows the same part of the map at every resolution, so a tile at the default zoom is about 61 pixels wide at 1080p and 122 at 4K. The width of the bars follows, but their thickness stays the same.

**Cause:** `BattlefieldPacker.packBar` takes the width from `pixelsPerTile`, but the thickness (`BarHalfHeightPx`), the distance between two bars (`BarSpacingPx`) and the 1 pixel border are fixed.

**Wanted:** Bars have the same proportions at 1080p, 1440p and 4K.

- **Suggested:** Scale all three by the height of the window, with 1080p as 1, and never below 1 so that bars stay readable in a small window. Do not scale them by `pixelsPerTile`, or they also get thicker when zooming in.
- **Test to add:** In `InstanceBatchAndPackerSuite`, the same unit at the same `distance` has a bar twice as wide and twice as thick at 3840x2160 as at 1920x1080.

## The scaling of the minimap markers is not tested

**Missing:** Since PR #120 `MinimapPacker.pack` enlarges the markers and the camera outline together with the minimap (`uiScale`). `MinimapPackerSuite` only uses a window of 1280x820, where `uiScale` is 1, so no test would notice if the scaling broke.

**Tests to add:**

- **Large window:** At 3840x2160 the markers of units and resources, and the thickness of the camera outline, are larger than at 1280x820 by the longer side of the minimap divided by `Minimap.ReferenceExtent` (about 2.4 times).
- **Small window:** When the minimap is smaller than `Minimap.ReferenceExtent`, the markers keep their normal size.
- **Buildings:** A building is drawn at the size of its footprint, but never smaller than the scaled minimum (`MinBuildingHalfPx`).

`InstanceBatch.rawFloatAt` gives access to the packed sizes.

## The client keeps rendering while it is minimized

**Problem:** The loop in `GlClient.runGlLoop` draws every frame as usual while the window is minimized. This wastes CPU and GPU time, and nobody sees the result.

**Wanted:** While minimized, the client skips the camera, the drawing and `glfwSwapBuffers`, and waits with `glfwWaitEventsTimeout` instead of `glfwPollEvents`.

- **How to tell:** Ask for `GLFW_ICONIFIED`. Do not compare the sizes with 0: `viewportSize()` and `framebufferSize()` never return less than 1.
- **Keep the game going:** The simulation and the network run in their own fibers and must not be affected.
- **Keep handling events:** Drain `vfxEvents` and still call `voices.onEvent`, `onState` and `onNetwork`. Events must not just be thrown away: without `MatchEnded`, `VoiceDirector` would go on making announcements after the end of the match.
- **Keep the sound queue going:** Still call `SoundPlayer.update(muted = true)`, so that nothing old is said when the window comes back.
- **Short timeout:** About 50 ms, so that `stopRequested` and new events are still handled quickly.
- **Check by hand:** Minimize and restore, both in a window and in full screen. The zoom and position of the camera stay the same (`Camera.clampedToMap` takes care of this since PR #120), and a match that ends while minimized shows its result afterwards.

## The bot does not defend its Barracks, army and ramp on `Skirmish160x160`

**Problem:** On the 160x160 map (PR #122, the new default) a player can walk up the ramp of the bot's main base and destroy its Barracks and army bit by bit. The bot gives no order to defend them.

**Cause:** `SkirmishBot.decide` only reacts to enemies within `BaseDefenseRadiusTiles` (12) of its Command Base, which was enough for the small map:

| Distance from the Command Base | `Skirmish80x56` | `Skirmish160x160` |
| :--- | :--- | :--- |
| Barracks | about 8 tiles | 12.7 tiles |
| Marines at the start | about 6 to 10 tiles | 15 to 18 tiles |
| Middle of the ramp | about 14 tiles | about 25 tiles |

Idle units never walk toward an enemy, they only shoot at what is already in range. So without an order only the units closest to the fight take part. Attack waves are also turned off in `Main` for testing (`attackWaveSize = Int.MaxValue`), so the bot never fights in any other way.

**Wanted:** The bot sends its idle army against visible enemies near any of its buildings, not only near a Command Base. This also covers expansions and other maps.

- **How far:** About 16 tiles around each building. The middle of the ramp is 12.7 tiles away from the Barracks, so 12 is just too little.
- **Several threats:** Decide which one comes first, for example the one nearest to a building.
- **Afterwards:** The army stays where the fight ended. Check whether it should return to the base.
- **Where:** `baseThreatOpt` in `SkirmishBot.decide`.
- **Tests:** An enemy next to the Barracks, but more than 12 tiles away from the Command Base, makes the idle army attack it. An enemy far away from all buildings does not. `SkirmishBotSuite` has no test for defending yet.

## The bot never trains workers on `Skirmish160x160`

**Problem:** The bot's income never grows on the 160x160 map. It only trains workers while it has fewer than `BotConfig.DefaultTargetWorkers` (6), but starts with 8 there. On `Skirmish80x56` it starts with 4.

**Wanted:** The number of workers fits the base. SC2 uses 2 per mineral patch, which would be 16 for the 8 patches of a base on this map, and 10 for the 5 patches on the small one.

- **Suggested:** Count the mineral patches near the bot's own Command Bases instead of using a fixed number.
- **Supply:** The bot starts with 32 of 40 supply and never builds Supply Depots. With 8 more workers it would be at 40 and could not train any soldiers. So it also has to learn to build depots (see Track 3 in `architecture.md`), or keep some supply for the army until then.
- **Test to add:** With 8 workers and 8 patches the bot trains another worker, and it stops at the wanted number.

## Joining a room on another map fails with a confusing message

**Problem:** A player who joins with only the room code is refused when the host did not pick the default map. All they see is `Rules hash mismatch: expected ..., got ...` with two long numbers.

**Seen when:** The host starts with `--create --scenario skirmish-80x56`, and the other player with `--join <CODE>`, exactly as the host's own message tells them to. This could not happen while there was only one map (before PR #122).

**Cause:** `Main.runNetworkedJoin` takes the map from the joining player's own `--scenario`, or else the default one, and sends its `rulesHash` in `ClientMessage.Hello`, before the room is known. `RoomManager.joinRoomState` then compares it with the one of the room.

**Quick fix:**

- The host's message in `Main.runNetworkedHost` shows the whole command, with `--scenario` if the map is not the default one.
- The error of the server names the map of the room (`Room.scenarioId`), so that the player knows what to add.

**Better:** The joining player needs no `--scenario` at all. The server tells the client the map of the room, the client looks it up in `ScenarioRegistry` and only then sends its `rulesHash`. The check itself has to stay, because it finds players with different versions of the game. A map that the client does not know needs its own message.

**Tests to add:** Joining a room on a map that is not the default one works, or for the quick fix, the error names the map. A client with really different rules is still refused.

## Test and verify rallying a Command Base to a geyser / Refinery

**Status:** Rallying a Command Base to an already-completed Refinery works (just like rallying to a mineral patch), so this needs verification rather than being confirmed broken overall. The edge cases to test and decide on are rallying onto a **bare geyser** or an **under-construction Refinery**.

**What to check in the code:**
- On right-click in `GlClient`, `WorldPicking.findGatherTargetAtScreen` filters with `state.isHarvestableBy(player, geyserId)`, which is `true` for a completed Refinery but `false` for bare geysers and unfinished Refineries (producing a plain `UnitOrder.MoveTo` rally instead of `UnitOrder.Gather(geyserId)`).
- If `UnitOrder.Gather(geyserId)` is ever stored on an unfinished Refinery, `Reducer.spawnEntity` puts the newly trained worker into `harvesters`, and `EconomyPhase.stepHarvesters` redirects it to minerals on the next tick while `!state.isHarvestableBy`.

**Wanted:**
- Verify end-to-end (in-game and with tests) that rallying a Command Base to a completed Refinery sends trained workers straight into gas mining.
- Decide and test the desired behavior when rallying onto an own under-construction Refinery (or bare geyser): e.g., store `UnitOrder.Gather(geyserId)` and wait for the Refinery to complete instead of standing idle at a `MoveTo` point.

**Where:** `WorldPicking.findGatherTargetAtScreen`, `GlClient` right-click handling for buildings, `EconomyPhase.stepHarvesters`, and `Reducer.spawnEntity`.

**Tests to add:**
- Rallying a Command Base to a completed Refinery sends newly trained workers to mine gas automatically.
- Rallying a Command Base to an under-construction Refinery (and to a bare geyser) behaves as decided once specified.

## Ground units pass through bare gas geysers and can stand inside them

**Problem:** Workers and other ground units walk straight through a gas geyser without a Refinery as if it were open ground, and can stop and sit right in the middle of it.

**Cause:** `Reducer` (`SpawnResource`) spawns geysers with `UnitSpec.Resource` (`footprintTiles = 0`, `isBuilding = false`), so bare geysers do not mark their 3×3 tiles in `dynamicBlocked`, and `MovementPhase` (`canOccupy`, `FlowField`, separation) only avoids impassable terrain, `dynamicBlocked`, and other mobile units. A geyser only becomes solid once a Refinery (`footprintTiles = 3`) is started on it, and turns walkable again if that Refinery is cancelled or destroyed.

**Wanted:** Bare gas geysers block ground movement and pathfinding across their 3×3 footprint (matching the Refinery that goes on them), while still allowing a Refinery to be placed on a free geyser and keeping the geyser impassable if a Refinery is cancelled or destroyed. (Note: check whether mineral patches should also block walking through them, or only geysers.)

- **Watch out for:** `Placement.canPlace` currently calls `Reducer.canPlaceFootprint(dynamicBlocked, ...)`, which rejects tiles already in `dynamicBlocked`; `Reducer.destroyEntity` / `clearFootprint` also clears all 3×3 tiles when a Refinery is removed. Whichever representation is used (marking geyser tiles in `dynamicBlocked` with refinery placement/removal handling, or a dedicated resource-blocked mask), keep `PlayerKnowledge.blockedTiles`, `FlowField`, `MovementPhase.canOccupy`, `Placement.canPlace`, and `ConstructionPhase` (building a Refinery from outside its 3×3 walls) consistent.

**Where:** `Reducer` (`SpawnResource`, `startBuilding`, `destroyEntity`), `Placement.canPlace`, `PlayerKnowledge.blockedTiles`, and `MovementPhase`.

**Tests to add:**
- Ground units path around a bare geyser and cannot walk through or stop inside its 3×3 footprint.
- A Refinery can still be placed and built on a bare geyser, and destroying or cancelling the Refinery keeps the geyser impassable.

## Marines slide with rigid legs while moving

**Problem:** When Marines move, their legs stay frozen in their static braced stance. This looks unnatural — especially when walking horizontally or vertically across tiles, where they appear to glide or fly instead of running.

**Cause:** `tools/assets/marine.py` exports a single static pose (`marine.glb`), and the 3D model pipeline (`ModelMesh`, `GlModelRenderer`, `model.vert`) currently only supports a single vertical-axis `yawWeight` (used for turning the Command Base radar or a tank turret) — there is no walk-cycle or limb animation when a unit has non-zero velocity.

**Wanted:** Animate Marine legs (and a subtle stride bob / torso sway) while moving, returning smoothly to the braced stance when stopped:

- **Lightweight option (fits the existing instanced renderer):** Tag left-leg and right-leg vertices in `tools/assets/marine.py` (with hip pivot from `HIP` / `KNEE`), pass per-instance walk phase & speed in `ModelBatches` (zero when idle, advancing with distance travelled or `timeSeconds` while moving, offset by entity id so squads do not march in lockstep), and swing the legs in `model.vert` with a small vertical stride bob.
- **Full option:** Add skeletal skinning (`JOINTS_0` / `WEIGHTS_0`) to `marine.py`, `ModelMesh`, and `GlModelRenderer`, using the joint positions already defined in `tools/assets/marine.py` (`HIP`, `KNEE`, `ANKLE`, `TOE`, `SHOULDER`, `ELBOW`, `HAND`, `HEAD`), which would also support future infantry models and firing/death animations.

**Where:** `tools/assets/marine.py`, `ModelMesh`, `ModelBatches`, `BattlefieldPacker.packUnits`, `GlModelRenderer`, and `modules/renderer-gl/src/main/resources/shaders/model.vert`.

**Tests to add:**
- `ModelLoadingSuite`: verifies the exported `marine.glb` carries the expected animation/part weights (or skinning data) and parses cleanly.
- `InstanceBatchAndPackerSuite`: verifies moving Marines pack a non-zero walk amplitude/phase while stationary Marines pack zero.

## Workers stay outside the Refinery while extracting gas, and carried gas is barely visible

**Problem:**
1. While extracting gas, a worker stands visibly outside the Refinery instead of entering it and reappearing when it finishes extracting (like SC2).
2. While carrying gas back to the Command Base, the miniature gas model on the worker's rear tray is too small and barely visible compared to carried minerals.

**Cause:**
1. `EconomyPhase` leaves the worker at its arrival spot outside the Refinery wall during `HarvestStage.Gathering`, and `BattlefieldPacker.packUnits`, `CombatPhase`, `MovementPhase`, and `WorldPicking` treat it identically to any worker on the ground.
2. `BattlefieldPacker` draws carried gas with `GasCargoScale = 0.17f` (smaller than `MineralCargoScale = 0.24f`), reusing the `gas_geyser` model at `CargoHeight = 0.24f`, which blends into the worker's rear tray.

**Wanted:**
1. **Worker enters Refinery during gas extraction:**
   - When a worker claims a Refinery (`HarvestStage.Gathering` on a `ResourceKind.Gas` node), hide it inside the Refinery until extraction finishes, then have it reappear at the Refinery edge facing the dropoff ready to return cargo (and immediately eject it if the Refinery is destroyed or cancelled, or if the player cancels/redirects it — or keep it inside until done, matching SC2).
   - While inside: skip rendering (`BattlefieldPacker`), selection picking (`WorldPicking`), unit separation (`MovementPhase`), and enemy targeting/splash (`CombatPhase`), while keeping it counted in `WorkerSaturation` (`3/3`) and supply.
2. **More visible carried gas:**
   - Enlarge `GasCargoScale` in `BattlefieldPacker` (and raise `CargoHeight` slightly if needed, or add a distinct glowing green gas-canister mesh in `tools/assets`) so carried gas is immediately recognizable at normal zoom.

**Where:** `BattlefieldPacker` (`packUnits`, `packCargo`, `GasCargoScale`), `EconomyPhase`, `MovementPhase`, `CombatPhase`, and `WorldPicking`.

**Tests to add:**
- `InstanceBatchAndPackerSuite`: a worker in `HarvestStage.Gathering` on gas is omitted from packed unit models, and reappears in `HarvestStage.ReturningToDropoff` with cargo.
- `EconomySuite` / `CombatAndVisionSuite`: a worker inside a Refinery cannot be targeted while extracting, reappears when done or if the Refinery is destroyed, and still counts toward `WorkerSaturation`.

## Constructing workers cannot Shift-queue buildings (Command Card hides build buttons)

**Problem:** While a worker is busy constructing a building, the player cannot Shift-queue another building (or see normal worker commands on the Command Card). Pressing `T` halts construction instead, and the build hotkeys (`Q`/`W`/`E`/`R`/`T`) disappear completely.

**How SC2 does it (Terran SCV):**
- An SCV constructing a building keeps its full normal Command Card (Move, Patrol, Hold, Attack, Gather, Build Basic/Advanced) plus **Halt** on its own dedicated slot — Halt never replaces the Build buttons.
- Non-Shift orders are ignored while constructing (only Halt interrupts it), whereas **any Shift-queued order** is appended after the current construction:
  - `Shift + Right-click` on minerals / a completed Refinery queues returning to harvest as soon as the building finishes.
  - Entering Build mode and placing with `Shift + LMB` queues constructing a 2nd/3rd building in sequence (and chaining `Shift + Right-click` minerals after the last building).
  - `Shift + Right-click` ground / `A` / `P` / `H` queues Move, Attack-Move, Patrol, or Hold Position after construction.
  - `Shift + Right-click` another paused building queues resuming it after the current one finishes.
- Queued order lines and translucent building ghosts show the full chain starting from the building under construction.

**Cause in BlueSky:**
- `CommandPhase` and `CommandCard.builderFor(..., queued = true)` already support Shift-queued `MoveTo`, `Gather`, `AttackMove`, `Patrol`, `HoldPosition`, `Construct`, and `PlaceBuilding` on a constructing worker (and `ConstructionPhase.releaseBuilder` pops `Construct` and continues with the queued orders).
- However, `CommandCard.buttonsFor` replaces the entire Worker Command Card with a single `Halt [T]` button whenever all selected workers satisfy `state.isConstructing(id)`, hiding all build buttons (`Q`/`W`/`E`/`R`/`T`) and colliding `Halt` with the 5th building hotkey (`T`).
- Additionally, `CommandPayload.ReturnCargo` has no `queued` option (so a constructing worker carrying cargo cannot Shift-queue returning cargo), and clicking to place a building without Shift while only a constructing worker is selected falls through to the misleading `"Select a Worker to build"` message instead of telling the player to hold Shift (or auto-queuing).

**Wanted:**
- Keep all Worker build buttons (`Q`/`W`/`E`/`R`/`T`) visible on the Command Card while constructing, and place **Halt** on a non-conflicting hotkey/slot (e.g., `X` or `F` / dedicated slot) so players can Shift-queue buildings right after the current construction.
- Verify in-game that `Shift + Right-click` (minerals, Refinery, ground, paused building) and `Shift + Build` all work cleanly while constructing, with clear queued order lines / building ghosts.
- If a player places a building with only constructing workers selected and forgot to hold Shift, either auto-queue it after construction or show a clear hint (instead of `"Select a Worker to build"`).
- Optionally support `queued` on `ReturnCargo` (or automatically return carried cargo if ordered with Shift).

**Where:** `CommandCard.buttonsFor` (constructing-worker branch and Halt hotkey), `GlClient` (`PlaceBuilding` handling when `builderFor` returns `None`), and optionally `CommandPayload.ReturnCargo`.

**Tests to add:**
- `CommandCardSuite`: selecting a constructing worker still shows all build buttons alongside a non-conflicting Halt button.
- `ConstructionSuite`: a constructing worker with a Shift-queued `PlaceBuilding` followed by a Shift-queued `Gather` finishes building 1, walks to and constructs building 2, then mines minerals.

## Workers play musical chairs on mineral patches while leaving a farther patch unclaimed

**Problem:** Workers can spend a very long time bouncing between a subset of mineral patches — repeatedly kicking each other off — while a completely unclaimed patch sits untouched at the other end of the same mineral line.

**Reproduced on:** `Skirmish160x160` right from tick 0 with zero extra commands (8 starting workers on 8 patches). Three workers settle on `P5..P7`, `P8` at `(14.5, 145.5)` stays at **0 workers for 2,000+ ticks (100+ s)**, and the remaining **5 workers** rotate endlessly across the 4 northern patches (`P1..P4`), making **115 patch switches** over 2,000 ticks (`P4 -> P3 -> P2 -> P1 -> P3 -> P2 -> P1...`).

**Cause:**
1. **`NodeOccupancy.nearestFreePatch` ignores workers in transit:** `NodeOccupancy` only tracks `busyTicks` (`HarvestStage.Gathering`) and `nextInLine` (`HarvestStage.Waiting`), not workers in `MovingToResource` or `ReturningToDropoff`. Because a worker spends ~24–30 ticks of every ~64–70 tick cycle walking to and from the Command Base, its patch looks "free" roughly 40% of the time. A bouncing worker therefore steals a nearby patch whose owner is dropping off instead of walking to a truly unclaimed patch further away; moments later the returning owner gets evicted and steals the next nearby patch, sustaining the loop.
2. **Same-tick switches are not reserved:** When multiple workers bounce on the same tick (e.g., during the opening split), `moveToPatch` does not update `NodeOccupancy`, so all of them switch to the exact same patch and create the initial imbalance.
3. **`PatchSwitchRadiusTiles = 10` is narrower than `Skirmish160x160`'s 8-patch crescent:** Opposite ends of `WestMineralOffsets` are `11.0–11.18` tiles apart (up to ~`12.4` tiles including the worker's offset from the patch center), so a worker bouncing at `P1` or `P2` cannot even see `P8` as a candidate.

**Wanted:**
- Track total assigned harvesters per patch in `NodeOccupancy` across all `HarvestStage`s (`MovingToResource`, `Gathering`, `Waiting`, `ReturningToDropoff`), and update counts live during the tick whenever `moveToPatch` moves a worker from one patch to another.
- Only switch to a strictly less-crowded patch (`targetAssigned <= currentAssigned - 2`, guaranteeing strict decrease of $\sum_p \text{assigned}(p)^2$ so switching always converges without cycles): prefer fewest assigned workers first (so any unclaimed `0`-assigned patch beats a `1`-assigned patch whose owner is delivering cargo), breaking ties by currently unoccupied (`!busy && !waiting`), nearest distance, then lowest `EntityId`.
- Widen `PatchSwitchRadiusTiles` from `10` to `13` or `14` so the entire 8-patch mineral crescent is reachable from every patch while staying well below the distance to neighboring expansions (~22 tiles on `Skirmish80x56`, ~42 tiles on `Skirmish160x160`) and the existing 16-tile test in `EconomySuite`.
- Check interaction with SC2 mineral-walking (below): removing unit bumping makes worker trip timings more regular, which could otherwise make musical-chairs cycles last even longer if `NodeOccupancy` is not fixed alongside it.

**Where:** `EconomyPhase` (`PatchSwitchRadiusTiles`, `NodeOccupancy`, `waitOrSwitchPatch`, `moveToPatch`).

**Tests to add:**
- `ScenarioRegistrySuite` / `EconomySuite`: on `Skirmish160x160`, all 8 opening workers settle 1-per-patch across all 8 patches quickly (no patch left unclaimed) and stop switching once settled.
- `EconomySuite`: 5 workers on 4 patches (with no 5th patch) settle into `[2, 1, 1, 1]` with zero ongoing patch-stealing; 5 workers on 4 close patches plus 1 farther unclaimed patch within the mineral line settle 1-per-patch across all 5; 16 workers on 8 patches settle cleanly to 2-per-patch.

## Harvesting workers should pass through other units while mining (SC2 mineral-walking)

**Problem:** Workers currently collide with and separate from all other ground units (including other harvesting workers) at all times. During mining this causes workers to bump and detour around each other, and `MovementPhase.idleSeparate` pushes `Gathering` and `Waiting` workers (which have `OrderQueue.Empty`) out of the way — at 16 workers on 8 patches in `Skirmish160x160`, waiting workers are pushed out of harvest reach and lose their place in line ~90 times per 2,000 ticks.

**Wanted:** Implement the SC2 "mineral-walking" behavior:
- **Only while actively harvesting** (i.e., `state.harvesters.contains(id)` — moving to a resource, extracting, waiting at a node, or returning cargo), workers ignore unit-vs-unit separation/collision so they pass smoothly through other workers and ground units (and other units do not push or get pushed by harvesting workers).
- Keep normal terrain and building collision (`resolveMove` / `canOccupy` / flow fields) so harvesting workers still path around cliffs and structures.
- Workers on non-harvest orders (`MoveTo`, `Attack`, `AttackMove`, `Patrol`, `Build`, `Construct`, `HoldPosition`, or idle) keep normal unit separation.
- Keep `Gathering` and `Waiting` workers stationary instead of running `idleSeparate` on them.
- Re-check mineral-line settling and saturation timing (`ScenarioRegistrySuite` 2-worker mineral and 3-worker gas saturation tests) together with the patch-switching fix above, since removing bumping changes arrival phasing and could otherwise prolong patch-switching cycles if done in isolation.

**Where:** `MovementPhase` (`ShardRunner.stepEntity`, `computeSeparation`, `idleSeparate`).

**Tests to add:**
- `EconomySuite` / `MovementSuite`: harvesting workers pass cleanly through blocking ground units and each other without deflecting or pushing `Gathering`/`Waiting` workers out of harvest reach.
- `MovementSuite`: idle or move-ordered workers (not in `state.harvesters`) still separate normally from other ground units.
- `ScenarioRegistrySuite`: 2-worker mineral saturation and 3-worker gas saturation tests remain green, and determinism (`StateHash` replay) holds.

## Shells still hop over rock walls at real weapon ranges

**Problem:** A shell fired across a rock wall gets pushed up sharply as it reaches the wall instead of flying over it in one smooth arc. A 6-tile shot over a two-tile wall still changes height by about 0.8 tiles within half a tile of travel (calculated from the formulas, not measured in the game). Before the arcs were added it was about 1.2.

**Cause:** `ProjectileArcCache.sampleArc` sets the arc's peak only from the distance (`ArcBoostPerTile = 0.14` per tile, at most `MaxArcBoost = 1.6`). A 6-tile shot peaks about 1.4 tiles above low ground, but wall crests reach up to about 2.0. The minimum clearance above the terrain (`MinTerrainClearance`) then takes over, so the shell follows the shape of the wall.

The test in `TerrainHeightSuite` does not notice this, because it fires an 11.5-tile shot, whose higher arc clears the wall. The longest range of a projectile weapon is 8.

**Wanted:** Choose the arc's peak from the highest terrain between the launch point and the target, so the whole arc clears it. Compute it once per shell and keep it in `LaunchOrigin`, and only again if a moving target changes the path noticeably. Keep the minimum clearance as a safety net.

**Where:** `ProjectileArcCache.sampleArc`.

**Tests to add:**
- `TerrainHeightSuite`: shots of 6 and 8 tiles over a two-tile wall, both centered on it and fired from right beside it, change height smoothly when sampled every 0.05 tiles, and the minimum clearance never has to lift them.

## Shells coming out of the fog start their arc in the wrong place

**Problem:** An enemy shell that is first seen in the middle of its flight starts a new, low arc from the point where it left the fog, instead of continuing the arc from where it was fired.

**Cause:** `BattlefieldPacker.packCombatVfx` calls `ProjectileArcCache.sampleArc` only for shells that are visible (`FogFilter.isPointVisible`), and that call is also what records the launch point. So the first visible position is taken for the launch point.

**Wanted:** Record the launch point of every shell in `frame.current.projectiles` before the visibility check, and keep drawing only the visible ones.

**Where:** `BattlefieldPacker.packCombatVfx` and `ProjectileArcCache` (a separate method for recording the launch point).

**Tests to add:**
- `InstanceBatchAndPackerSuite`: a shell fired in the fog and seen later is drawn at the same height as one that was visible all the way.

## Default arguments can hide a forgotten terrain height or arc cache

**Problem:** Two parameters have defaults that compile without a warning but give wrong results when a caller forgets them. All callers in the game pass them correctly today, so nothing is broken yet.

- **`Minimap.jumpCameraTo(maxGroundHeight = 0.0)`:** without it, clicking the minimap cannot bring the camera far enough north on high ground, so the HUD bar can cover buildings there. This bug was already fixed once in #128.
- **`BattlefieldPacker.pack(projectileArcs = new ProjectileArcCache())`:** without it, every frame gets an empty cache, so every shell starts its arc again on each frame.

**Wanted:** Remove both defaults, so the compiler finds every caller that leaves them out, and pass the values explicitly in the tests.

**Where:** `Minimap.jumpCameraTo`, `BattlefieldPacker.pack`, and their callers in `MinimapSuite` and `InstanceBatchAndPackerSuite`.

**Tests to add:** None, the compiler checks it.

## Artillery Tanks get stuck for good in gaps they do not fit through

**Problem:** On the maps added in #130, a tank can stop forever on an ordinary move order, because its route leads through a gap that is too narrow for it. The order never finishes, so orders queued behind it never run. Marines are not affected.

Measured with a single unit in simulation:

- **Ordinary moves:** in 150 random trips per map, one tank got stuck on Obsidian Caldera and one on Frostpeak Fjord. None did on Emerald Atoll, `Skirmish160x160` or `Skirmish80x56`.
- **Clicks on walls and water:** on the three new maps, 20 of 472 sampled orders had not finished after 250 ticks, although the way was only 5 to 9 tiles long. Three of them were run for longer, and all three tanks were stuck for good.

**To reproduce:** Give a single tank one of these move orders (tile coordinates):

| Map | From | To | Stuck at |
|---|---|---|---|
| Obsidian Caldera | (25,158) | (126,18) | (37,151) |
| Frostpeak Fjord | (17,64) | (154,121) | (145,156) |
| Emerald Atoll | (61,14) | (56,10), water | (57,13) |
| Obsidian Caldera | (145,1) | (155,1), lava | (149,5) |
| Frostpeak Fjord | (138,10) | (152,5), water | (141,13) |

**Cause:** `FlowField` ignores the size of the unit: every walkable tile counts as passable, but a tank is 1.5 tiles wide (radius 3/4). `MovementPhase.canOccupy` does check the radius, so the tank stops where its route no longer fits. `adjustedTileCenter` only moves the waypoint away from walls, it does not choose another way. The new maps have two kinds of gaps that are too narrow, which the two older maps do not have:

- **One-tile gaps and notches:** 12 tiles on Emerald Atoll, 26 on Obsidian Caldera and 10 on Frostpeak Fjord have a blocked tile on two opposite sides.
- **Diagonal passages between stepped edges:** the corners of two blocked tiles can be only √2 ≈ 1.41 tiles apart, even though no tile there is a one-tile gap. The tank on Obsidian Caldera at (37,151) is stuck between two such corners.

**Wanted:** Give wide units (`radius > 0.5`) flow fields that only use places where they fit, and that also end only at such places. Units of about the same size can share a field, so the cache key needs the size class as well as the goal. This also covers narrow gaps between buildings. Widening or filling the gaps in `OrganicMapHelper.buildSymmetricMap` would be simpler, but only fixes the maps.

**Where:** `FlowField.computeWithMask` and `enqueueSeeds`, `MovementPhase.collectGoals` and `planRoutes`, `FlowFieldCache`.

**Tests to add:**
- `MovementSuite`: the five orders above finish. A tank takes the longer way around when the shortest one is too narrow, while a marine still takes the shortest.
- `ScenarioRegistrySuite`: on every map, a tank finishes a fixed set of random trips between open tiles.

## Tanks ordered to the same spot at a wall or water can block each other forever

**Problem:** When several tanks are ordered onto a wall or water tile, some of them can keep pushing forever without finishing the order. Four tanks at (22,24) to (25,24) in the main base of Emerald Atoll, ordered to the rim tile (37,10), still had two unfinished orders after 2000 ticks. When another order was queued behind that one, all four finished. Groups of 12 and 30 marines also finished.

**Cause:** Since #130, an order onto a blocked tile is finished once the unit stands on a tile where its route ends (`MovementPhase.arrivedAtBlockedGoal`). On the inner side of that rim there is only one such tile, (36,11), in a corner of the wall. The first tank stops there and has no room to be pushed away, so the others cannot get onto it.

**Wanted:** Also finish the order when a unit cannot get any closer because units that have already arrived are in its way, for example when it touches an idle unit of the same player that stands at the end of the route.

**Where:** `MovementPhase.arrivedAtBlockedGoal`, `stepToWaypoint` and `stepPatrol`.

**Tests to add:**
- `MovementSuite`: the four tanks above all finish their order, and so does a group of tanks ordered into a corner of a small test map. A unit that only passes an idle unit on its way does not finish early.

## Players cannot attack their own units or buildings

**Problem:** There is no way to order an attack on something you own. Pressing `A` and clicking an own unit or building gives an attack-move to that spot instead, so the units walk there and nobody shoots. In SC2 the same clicks attack the target. Players use this to destroy a building that blocks their way, to deny a unit to the enemy, or to get rid of units they no longer want.

**Cause:** Both the client and the simulation only accept enemies as targets:

- **Client:** after `A`, `GlClient` looks for a target with `WorldPicking.findEnemyAtScreen` (`findEnemyAt` on the minimap). Both use `visibleEnemies`, which skips everything the player owns, so `issueArmedTargetOrder` falls back to `UnitOrder.AttackMove`.
- **Simulation:** `CombatPhase.resolveTarget` drops the target of a `UnitOrder.Attack` when `isHostileLivingTarget` sees that it has the same owner. `MovementPhase` does not check the owner, so with only the client fixed, units would walk up to the target and stand there without shooting.

**Wanted:**

- `A` + click on an own unit or building attacks it until it is destroyed or the player gives another order. When an enemy and an own unit are both under the cursor, the enemy is chosen.
- A right-click on an own unit or building keeps doing what it does today, so nobody attacks their own army by accident.
- Units never pick own targets by themselves: attack-move, patrol, hold position and idle units still only look for enemies.
- A unit never attacks itself. When the clicked unit is part of the selection, only the others attack it.
- Minerals and geysers still cannot be attacked.

**Where:** `WorldPicking` (a picker for attack targets that includes own entities), the `A` + click handling and `issueArmedTargetOrder` in `GlClient`, `CombatPhase.resolveTarget` (only the `AttackTag` case; the attack-move and patrol case uses the same check and must stay as it is), and `Simulation` for refusing an order to attack oneself.

**Tests to add:**
- `CombatAndVisionSuite`: a unit ordered to attack an own unit or building destroys it. Without that order, own units next to each other never shoot at each other, also on attack-move, patrol and hold position. An order to attack oneself does nothing.
- `WorldPickingSuite`: the new picker finds own units and buildings, prefers enemies, and ignores resources.

## The placement preview looks almost the same on valid and invalid locations

**Problem:** While choosing where to put a building, the player can hardly see whether the location is valid. They only find out from the refusal after clicking.

**Cause:** `BattlefieldPacker.packPlacementPreview` does color the tiles of the site green or red, but the see-through building (`packGhost`, 80% opaque) stands on top and covers most of them. The building itself always looks the same, in the normal colors of the player.

**Wanted:** The difference is obvious at a glance, before clicking:

- **Building:** On an invalid location the whole preview building turns red. On a valid one it keeps its normal look, or gets a light green tint.
- **Tiles:** The tile colors stay visible around and through the building, for example with a border around the site and a more transparent building. Red tiles show which part of the site is the problem.
- **Not only color:** Add a sign that does not depend on telling red from green, for example a cross over the site or a "not allowed" cursor.
- **Same rule as the click:** The look of the building follows `PlayerKnowledge.canPlace`, which the click uses too, so the preview never promises something that is then refused. It must not reveal buildings hidden in the fog of war.
- **Planned buildings:** The previews of buildings that are already ordered (`packPlannedBuildings`) also use `packGhost` and keep their normal look.

**Where:** `BattlefieldPacker.packPlacementPreview` and `packGhost`, and `model.vert` / `model.frag` for the tint. The model instance record in `ModelBatches` still has an unused value that can carry it. For the cursor, `syncCursorShape` in `GlClient`.

**Related:** "A Command Base can be built right next to minerals and geysers" and "Buildings can be placed on top of units" add more reasons why a location is invalid. The preview has to show those too.

**Tests to add:**
- `InstanceBatchAndPackerSuite`: the preview building is marked invalid on blocked ground, on resources, partly outside the map, and for a Refinery away from a geyser. It is not marked on a valid location, on a building hidden in the fog of war, or for planned buildings.

## Top HUD banner text (minerals, gas, supply, status, hints) is too small

**Problem:** All text on the top HUD banner — especially the minerals, gas, and supply counters that need to be read at a glance during a match — is too small, and becomes even harder to read on higher-resolution displays (1440p / 4K).

**Cause:** `GlHudRenderer.drawTopBar` uses fixed pixel sizes regardless of window height: `HudBarHeight = 40.0`, `15.5f` for the player tag, resources (`MIN`, `GAS`, `SUP`), status, and network badge, and `12.5f` for the right-aligned hotkey hints.

**Wanted:** Increase the font sizes across the top banner (with minerals, gas, and supply prominent and easy to scan at a glance), grow or scale the bar height to fit comfortably (scaling with viewport height / DPI on 1440p and 4K, with a readable minimum in smaller windows), and make sure `Viewport.topInsetPx` stays in sync with the bar height so the camera clamp, saturation-badge scissor, and picking stay aligned. Also check that the right-aligned hints do not collide with the status text at narrower widths once the font is larger.

**Where:** `GlHudRenderer` (`HudBarHeight`, `drawTopBar`) and `GlClient` (where `HudBarHeight` is passed into `Viewport.topInsetPx`).

## The camera is not fully zoomed out when a match starts

**Problem:** A match starts partly zoomed in, so the player has to zoom out first every time to see as much of the base as possible.

**Cause:** `cameraForPlayer` in `Main` creates the first camera with `Camera.DefaultDistance` (28 tiles), while zooming out goes up to `Camera.MaxDistance` (40).

**Wanted:** Every match, in single player and over the network, starts zoomed out as far as the player can zoom out themselves, looking at their own base.

**Where:** `cameraForPlayer` in `Main`, which both kinds of match use: start with `Camera.MaxDistance`. `Camera.clampedToMap` already reduces it on maps that are too small for it. Keep `Camera.DefaultDistance`, which many tests use, or rename it if nothing in the game uses it any more.

**Tests to add:** For every scenario and both players, the first camera is at the largest distance that `Camera.clampedToMap` allows, and the player's Command Base is in view below the HUD bar. `cameraForPlayer` is private in `Main`, so it has to move to a place where tests can reach it.
