# To Fix

Known problems that are not fixed yet, and things that are still missing. Remove an entry when its fix is merged.

## Add sound to the game

**Missing:** The game has no sound at all. This is the list of everything that should make one, modeled on StarCraft 2 (SC2) and Age of Empires 2 (AoE2).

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
| Own army unit is hit by an enemy | Horn | 1 | Missing: damage event |
| Own worker is hit by an enemy | Urgent bell, louder than the horn | 1 | Missing: damage event |
| Own building is hit by an enemy | Same bell, or a deeper one | 1 | Missing: damage event |
| Own building is destroyed | Heavy alarm, on top of the explosion | 2 | Event: `EntityDestroyed`, but see below |
| A paid building cannot go up: the worker finds the spot taken, for example by a building hidden in the fog of war, or finds no way to it | Special failure sound, clearly different from the error click | 1 | Event: `PlacementBlocked`, `SiteUnreachable`, but see below |
| A building is paused because its worker was killed | Failure sound | 2 | Client: `ConstructionState.builderId` becomes empty without a halt order |

#### Economy and production (own player only, heard everywhere)

| When | Sound | Priority | Signal |
| :--- | :--- | :--- | :--- |
| Building complete | Chime, one variant per building later | 1 | Event: `BuildingCompleted` |
| Army unit trained | "Ready" sound of that unit | 1 | Event: `EntitySpawned` |
| Worker trained | Shorter and quieter, because it happens so often | 1 | Event: `EntitySpawned` |
| A finished unit cannot appear because supply is full | Warning, once per blockage | 1 | Event: `SupplyBlocked`, but it repeats every tick |
| Mineral patch used up | Soft notice, once per mineral line | 2 | Missing: depletion event |
| Geyser used up | Soft notice | 2 | Missing: depletion event |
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
| Place a building, or resume a paused one | Placement thud plus the worker's "yes" | 1 |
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
| Worker or Marine dies | Short cry | 1 | Event: `EntityDestroyed`, but see below |
| Scout is shot down | Falling engine, then a crash | 1 | Event: `EntityDestroyed`, but see below |
| Tank is destroyed | Metal explosion | 1 | Event: `EntityDestroyed`, but see below |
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
- **Options:** Volume for master, music, effects, voices and alarms, and a switch to mute everything while the window is in the background.

### Needed in the code

- **A sound library:** `lwjgl-openal` is not in `build.sbt` yet, nor is anything to load sound files.
- **Damage event:** Damage emits no event. `WeaponFired` is not enough: projectiles hit later, and splash also hits units that were not the target. The event needs the victim and the player who attacked, because the splash of a player's own tanks also hurts their own units and must not raise an alarm.
- **Depletion event:** `Reducer` removes an empty mineral patch or geyser without an event.
- **Refused or failed later:** `PlacementBlocked` and `SiteUnreachable` are emitted both when a command is refused and when a worker fails later. The client has to tell them apart to choose between the error click and the failure sound.
- **What was destroyed:** `EntityDestroyed` does not say which kind of unit it was, and the entity is already gone from the current state. It is also emitted for a cancelled building, together with `ConstructionCancelled`, and must not sound like an explosion then.
- **`SupplyBlocked` repeats:** It is emitted on every tick while a unit waits for supply, 20 times per second. Play it once, and again only after the blockage was gone for a while.
- **`CommandRejected` is not an error sound:** It is also emitted for every soldier in a mixed group that is sent to gather, although the workers obey.
- **Not only events:** Architecture track 5d says audio is driven purely by `GameEvent`s. Clicks, selections, most refused actions and all loops come from the client instead.
- **Sound files:** Record the source, author and license of each one in `ASSETS.md`, as for models. Never use files from SC2 or AoE2.

### Voices: use Kokoro

We want to make the spoken lines ("Our workers are under attack") with [Kokoro](https://huggingface.co/hexgrad/Kokoro-82M), a free text-to-speech model that runs offline on a normal PC.

- **Only a tool:** Generate the sound files once and ship those. Neither Kokoro nor Python becomes part of the game.
- **Good for:** The calm announcer: alarms, notices and the reasons for refused actions. Unit responses need more emotion than it can give, so they may need something else.
- **Order:** Suggested: plain sounds first, then voices on top of them, because the list of events is the same.
- **Still to do:** Choose a voice, decide whether to add a radio effect, and confirm the license (Apache 2.0, as far as we know) before shipping.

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

## A unit pushed by a neighbor can step too far

**Problem:** A ground unit that is pushed by a neighbor can occasionally move farther in one tick than its speed allows.

**Seen with:** Seed `-4202897048686762` in `PathingPropertySuite`: a unit with a step of 0.2 tiles per tick moved 0.211 tiles.

**Likely cause** (from reading the code, not confirmed by debugging): `MovementPhase` adds the push of the neighbors to the direction toward the goal and calls `Vec2.normalized`. When the two almost cancel out, the sum is very short. Its squared length then has only a few significant bits left in `Fixed`, so the computed length is too small and the result is longer than 1. For a sum shorter than about 1/256 the squared length can even become 0, and the unit does not move at all.

**Possible fix:** Scale short vectors up in `Vec2.normalized` before computing the length, which does not change their direction. This changes the movement of units slightly, so tests with exact positions may need new values.

**Test to add:** `Vec2.normalized` returns a length close to 1 for very short vectors in all directions. Then lower the limit in the `PathingPropertySuite` test "no unit ever walks into a wall or building, or jumps", which allows 1.5 times the normal step because of this problem.
