# To Fix

Known problems that are not fixed yet, and things that are still missing. Remove an entry when its fix is merged.

## Play a sound when a building cannot go up

**Missing:** The game has no sound yet. When a worker cannot put up a building after the command was accepted, the player only gets a short message on screen, which is easy to miss while looking elsewhere.

**Wanted:** A special sound for these failures, for the player who owns the worker:

- The worker arrives and the spot is taken, for example by a building that was hidden in the fog of war (`GameEvent.PlacementBlocked`).
- The worker finds out on the way that nothing leads to the site (`GameEvent.SiteUnreachable`).

Both events already reach the client, which shows their messages in `GlClient.drainVfxEvents`.

A command that is refused right away (no money, spot taken, no way to the site) gets a different sound: a short, quiet error click, because the player is already looking there. The same two events are emitted in that case, so the client first needs a way to tell a refused command from a later failure.

## Remember enemy buildings that were seen before

**Problem:** An enemy building that goes back into the fog of war is forgotten. It disappears from the screen, and `PlayerKnowledge` treats its ground as free, so a player can order a building on top of one they have already seen. The worker only finds out when it gets there.

**Wanted:** Each player remembers the enemy buildings they have seen, as they last saw them:

- A building command on top of a remembered building is refused, and the placement preview shows its tiles in red.
- Remembered buildings also count as obstacles when checking whether a worker can reach a site.
- They stay on screen in the fog, looking the way they did when last seen.
- The memory is only corrected by seeing the place again. If the building was destroyed in the meantime, the player still sees it and cannot build there until then. Refusing the command must not depend on whether it still stands, or it would reveal that.
- Buildings that were never seen stay unknown: the command is accepted, as today.

**Where:** The memory has to be part of `GameState` (updated along with the fog of war, and covered by `StateHash`), because commands are judged in `core` and must replay identically. `PlayerKnowledge.blockedTiles` would then use it, and the bot's `FogView` should get the same memory.

**Tests to add:** A remembered building refuses the command, one destroyed out of sight still does until its place is seen again, and one that was never seen does not.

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
