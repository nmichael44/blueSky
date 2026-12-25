# Engineering Guardrails & Architecture — BlueSky RTS

> **Start of Session:** Always read `documentation/architecture.md` before designing or implementing new subsystems so every change aligns with BlueSky's core architecture, invariants, and phased roadmap.

## Project Structure & Module Boundaries
- **Multi-Module Layout:** `core`, `protocol`, `engine`, `server`, `ai`, `renderer`, `app`.
- **Strict Purity in `core`:** `modules/core` must remain **100% pure Scala 3** with **zero** `cats-effect` / `IO`, graphics, networking, wall-clock time, or `scala.util.Random` dependencies.
- **Deterministic Math & Ordering:**
  - Use `Fixed` (`opaque type Fixed = Long`, 48.16 fixed-point) for all simulation coordinates, velocities, ranges, and physics—never `Float` or `Double` in `core`.
  - Use `scala.collection.immutable.IntMap` for entity component tables to guarantee deterministic ascending `EntityId` iteration order (never rely on `HashMap` iteration order in simulation logic).
  - All randomness in `core` must flow through `DeterministicRng` stored in `GameState`.
- **Referentially Transparent Local Mutation:** All `GameState` fields and public APIs must be immutable. Local mutable `Array`s are permitted *only* inside self-contained hot pure functions (e.g., spatial grid construction, flow-field BFS, Fog of War updates) and must never escape—always freeze to `IArray` or an immutable value before returning.
- **Multi-Core Parallelism (Coarse Fibers + Deterministic Fork-Join):** Never model individual units as long-lived fibers ("1 fiber per unit"). Instead, exploit multi-core CPUs with Cats Effect 3 at two levels:
  1. **Coarse-grained fibers** for subsystems (Simulation Loop, Renderer, AI Bot Thinkers, Audio/VFX, Network/Replay I/O).
  2. **Intra-tick deterministic fork-join (`Parallel[F]` / `parTraverse`)**: Design heavy `core` phases (flow fields, movement/steering, combat/targeting, per-player Fog of War) as pure shardable functions over immutable `GameState`, orchestrate their parallel execution across CPU cores in `engine` via Cats Effect 3, and join results in strict deterministic order (`EntityId` / `PlayerId` / `TileCoord`) before applying `Reducer`.
- **Hybrid ECS & Phase/Delta Reducer:** Model universal entity fields in `entities: IntMap[EntityBase]` and optional capabilities in separate `IntMap`s. Phases read the frozen start-of-phase `GameState` and emit `WorldDelta` / `GameEvent` values; only the pure `Reducer` applies state transitions.

## Tech Stack & Scala 3 Standards
- **Language:** Scala 3. Always use modern Scala 3 syntax (`given`/`using`, `opaque type`, `enum`, clean indentation syntax).
- **Effect System:** Pure functional programming via **Cats Effect 3** and **fs2** in `engine`, `ai`, `renderer`, and `app`. Wrap side effects in `F[_]` (tagless final style where appropriate). Never use raw `try/catch` or `scala.concurrent.Future` for effect orchestration.
- **Prefer Eta-Expansion (Point-Free Style):** Avoid wrapping function or method calls in redundant lambda parameters (e.g., `n => f(n)`) when passing them to higher-order functions (`map`, `flatMap`, `traverseVoid`, `filter`). Pass the function/method reference directly (e.g., prefer `traverseVoid(temporal.sleep)` over `traverseVoid(d => temporal.sleep(d))`).
- **Avoid Braces (Scala 3 Indentation):** Use Scala 3 indentation syntax and avoid braces `{}` whenever possible (using `:` instead). Only use fewer-braces/colon (`:`) syntax for multi-line statement blocks or multi-line lambda arguments; for a single-identifier reference or simple single-line expression, use standard parentheses on the same line (e.g., `whenA(cond)(logTickLag)`).
- **Scala 3 Block Endings:** Always append the standard Scala 3 `end` marker to all block definitions, including classes, objects, traits, enums, and functions/methods (`def`s):
  ```scala
  private def myFunction(x: Int): F[Unit] =
    // ...
  end myFunction
  ```
- **Implicit & Context Bound Constraints:** Do not pass implicit parameters (like `Clock[F]` or `Applicative[F]`) using explicit `using` clauses in constructors/methods when a named context bound works. Prefer named type constraints on `F[_]`:
  ```scala
  private final class SimulationEngine[F[_]: { Temporal as temporal, Console as console }]
  ```
- **No Magic Constants (`private inline val`):** Extract domain-meaningful, configurable, or non-obvious literals (e.g., `TicksPerSecond = 20`, `FractionalBits = 16`, `MaxCacheEntries = 64`, `NoTarget = -1`, physics weights, protocol tags, buffer limits) into descriptive constants at the top of the enclosing object or class—using `private inline val` (without a widened type ascription, as Scala 3 requires a literal singleton type) for compile-time primitive/String constants so the compiler inlines them directly into bytecode, and `private val` with an explicit type ascription for non-constant expressions (e.g., `BigInt`, `FiniteDuration`). **Do not** wrap self-evident math, indexing, or control-flow literals (`0`, `1`, `0L`, `1L`, `2`, etc.) in meaningless aliases like `ZeroInt`, `OneLong`, `ShiftOne`, or `SingleTable`—use the literal directly when the number itself is clearer than a name.
- **Explicit Type Ascriptions:** Always use explicit type ascriptions for all class, trait, and object members (both public and private constants, variables, and helper definitions), except `inline val` compile-time constants where Scala 3 requires omitting the widened type (e.g., `private inline val FractionalBits = 16`).
- **Avoid Unnecessary Default Arguments:** Prefer explicit parameters over default arguments on core model case classes (such as `GameState` and `HarvesterState`) so the compiler catches omitted fields at construction sites.
- **Prefer `val` Over `def` for Reusable Effect Values (`F[A]`):** Because Cats Effect `F[A]` values are referentially transparent descriptions of effects, define parameterless, reusable effect actions as `val` rather than `def` (e.g., `private val sleepOneTick: F[Unit] = temporal.sleep(TickDuration)`).
- **Max Line Length (120 Characters):** Keep all Scala source lines at or under **120 characters** for clean readability and GitHub side-by-side PR diffs.
- **O(1) `@switch` Dispatch on Enums (`val tag: Int`):** Because Scala compiles pattern matches on parameterized ADTs to linear `if`/`else` chains, give all `enum`s an explicit `val tag: Int` parameter backed by 0-based companion `inline val <CaseName>Tag` constants (using the `Tag` suffix so the discriminating case name comes first, e.g., `MoveToTag` rather than `TagMoveTo`), and dispatch via `(value.tag: @switch) match` followed by `.asInstanceOf[...]` so the compiler emits an O(1) JVM `tableswitch` jump table.

## Testing Guidelines
- **Testing Stack:** Use `munit`, `munit-cats-effect` (`CatsEffectSuite`), `cats-effect-testkit` (`TestControl` for virtual-time loop tests), and `munit-scalacheck` (property-based tests for `Fixed` math, RNG, and replay determinism).
- **Determinism Invariants:** Any new simulation phase or mechanic should include tests verifying that identical initial state + command sequences produce bit-identical final `GameState` and `GameEvent` streams.

## Workflow Rules
- **No Premature Commits:** Never run `git commit` or `git push` without asking for explicit user approval first.
- **Branch Naming:** Use descriptive prefixed branches from `main` (e.g., `feat/...`, `fix/...`, `refactor/...`, `docs/...`, `chore/...`, `perf/...`, `test/...`).
- **PR Commits & GitHub Merging:**
  - **Safe PR Descriptions in PowerShell:** Always pass PR bodies to `gh pr create` / `gh pr edit` via a single-quoted PowerShell here-string piped to `--body-file -` (e.g., `@' ... '@ | gh pr create ... --body-file -`)—never pass Markdown backticks inside double-quoted PowerShell strings, because PowerShell treats `` ` `` as its escape character (corrupting backticks and truncating on `` `0 ``).
  - **Do Not Squash/Amend PR Commits Locally:** Keep incremental commits on Pull Request branches (do not `git commit --amend`, `git reset --soft`, or force-push to squash commits during review) so incremental review diffs remain easy to follow on GitHub.
  - **GitHub Merging:** Always use **"Squash and Merge"** on GitHub when merging a Pull Request—GitHub automatically squashes all branch commits into a single clean, linear commit on `main`.
  - **Rules on `main`:** The rulesets `ProtectMain` and `main: CI must pass` (GitHub → Settings → Rules → Rulesets) only allow changes to `main` through a Pull Request whose CI has passed, and forbid force-pushing to `main` or deleting it. To merge as soon as CI passes, use auto-merge (`gh pr merge <number> --squash --auto`), but only once the review is done, because commits pushed later are merged too.
  - **Renaming the CI Job:** The ruleset `main: CI must pass` requires a check named exactly `Compile & Test (Java 25 / sbt)`, which is the job's `name` in `.github/workflows/ci.yml`. When that name changes (e.g., for a new Java version), the ruleset must be changed too, otherwise no Pull Request can be merged.
