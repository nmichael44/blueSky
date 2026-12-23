# To Fix

Known problems that are not fixed yet, and things that are still missing. Remove an entry when its fix is merged.

## Play a sound when a building cannot go up

**Missing:** The game has no sound yet. When a worker cannot put up a building after the command was accepted, the player only gets a short message on screen, which is easy to miss while looking elsewhere.

**Wanted:** A special sound for these failures, for the player who owns the worker:

- The worker arrives and the spot is taken, for example by a building that was hidden in the fog of war (`GameEvent.PlacementBlocked`).
- The worker finds out on the way that nothing leads to the site (`GameEvent.SiteUnreachable`).

Both events already reach the client, which shows their messages in `GlClient.drainVfxEvents`.

A command that is refused right away (no money, spot taken, no way to the site) gets a different sound: a short, quiet error click, because the player is already looking there. The same two events are emitted in that case, so the client first needs a way to tell a refused command from a later failure.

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
