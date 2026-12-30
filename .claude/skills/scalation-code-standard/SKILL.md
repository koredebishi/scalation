---
name: scalation-code-standard
description: Coding standard for this ScalaTion traffic-simulation repo. Use BEFORE writing, cloning or editing any Scala code here, and again BEFORE reporting code as done or reviewing code. Covers reuse-first, data lifetime and runtime (fixed / per-bin / per-event values, mutable state ownership, hot paths), ownership, style, proof, and further rules ranked critical / high / medium.
---

# ScalaTion code standard

Run this checklist twice: before writing code (plan against it) and before saying "done" (check
every new or changed function against it). In a review, report each breach as file:line, rule, severity, fix.
CLAUDE.md rules (approval, scope, no runs) still apply on top of this.

## 1. Reuse first
- Search the whole repo for an existing ScalaTion class before adding any structure, helper or report.
  Say what was found, what it provides, why it fits or not. No new structure without approval.
- Reuse order: use as is -> compose -> small extension -> correct the existing one -> new class.
- **Cloning is new code.** A copied model or function must be judged on its merits before it is copied;
  its flaws become yours. Prefer one generalised version over two near-copies.

## 2. Data lifetime and runtime
Sort every value by how long it stays true:

| Kind | Examples | Rule |
|---|---|---|
| Fixed for the run | PeMS files, segment lengths, junction names, lane layout, merge segments | Build once, at model construction, by one owner. Read-only afterwards. |
| Changes per bin | demand rate, off-ramp count FR(k), exit quota | Load the whole series once; index by row (`getCurrentRow`). Never reload or rebuild per bin. |
| Changes per event | leader, gap, speed, link density, lane lists, quota counter | Read from its owner at the event, every time. Never cache a copy: a copy goes stale. |

Mutable objects:
- Shared loaded data is read-only. `MatrixD` / `VectorD` have in-place operations; nobody may mutate a
  shared matrix. A transformation (e.g. `* 0.44704`) makes a new value.
- Mutable runtime state has exactly one owner, and only the owner changes it (e.g. a bin's exit counter
  belongs to the off-ramp junction, not the car or the model).
- Reset follows the lifecycle: per-run state resets where its owner resets (fini / new replication).
- ScalaTion actors take turns under the director: no locks inside the model, but no state change outside
  an actor's turn.

Hot path (`act`, `drive*`, `move`, lane-change checks, every junction crossing):
- Fixed and per-bin values come from structures built at construction, not searches or rebuilds
  (e.g. a set built once, not `name.startsWith (...)` per car).
- Per-event values come from the owner's live state.
- Allocation the model needs (a new car, a scheduled event) is fine; temporary collections built per car
  or per segment for something that does not change are not.
- No file I/O inside a computation, a loop, or a function that looks like a formula.

## 3. Ownership
- Behaviour lives where the state or event lives (CLAUDE.md rule 3). `Model` directs; it does not store.
- Simulation state stays in components; report text and CSV formatting stay out of them.
- One source of truth: derive, don't copy.

## 4. Style
- Named intermediate values; break 3+ hop chains into short named vals.
- One statement per line. No `return` inside `match`. No sentinel values or hacks.
- No duplicated code: extend before copying.
- ScalaTion first, Scala next, never Java (`java.io`, `java.nio`, `asScala`).
- No unverified citations in code comments.
- Comments say what the code does now; temporary test edits are marked `TEST` and listed for revert.

## 5. Proof (state it when reporting a change)
- For each new or changed function: where its data comes from, who owns it, how many times it runs
  (once / per bin / per event / per car-segment).
- What is derived rather than stored.
- What was reused, and what was not and why.
- Unverified until Korede runs it; give the command.

## 6. Further rules, by importance

### Critical: a breach can make results wrong
- **Fail loudly; never fix data silently.** Check config at construction with `require` (segment
  lengths, lane counts, file rows = `nt`, column layout matches lane count). No hidden guards (a cap at
  1.0, a 0 when the divisor is 0): if a guard is needed, count how often it fires and report the count.
- **Units at every boundary.** Convert once, at load (mph -> m/s; veh/15 min; veh/km). State the unit of
  every value that crosses a boundary. No conversion constant (`0.44704`) repeated across files.
- **Reproducibility.** Each random source has its own stream; replications are independent; the run
  summary records the seed or stream so a run can be repeated exactly.
- **Deterministic order.** In simulation paths, never iterate a `HashMap` / `HashSet` where the order can
  change which car moves first; use ordered structures there.
- **Track temporary edits.** Every `TEST` edit is listed and reverted before its results are used.
  Results from a run with a `TEST` edit are labelled as such.

### High: runtime cost or hidden assumptions
- **No magic numbers in shared classes.** Every behavioural constant is named, documented, marked
  ASSUMPTION where it is one, and settable from config (e.g. a bare `0.1` in `Route` forced a Route edit
  just to test a rule).
- **Know the cost of a list scan.** A function that walks a lane's list per event (`gapsClear`,
  `densityAhead`, `mergeLeaderAt`) states its cost; never scan the whole lane where a local search would do.
- **Named, reusable regression tests.** Synthetic `nStop` ~ 100 runs with a conservation check
  (generated = completed + still on the road), not a full-day run used as a test.

### Medium: hygiene
- **Debug lines cost in hot paths.** `debugf`'s message is a plain `String` (`Util.scala:161`), so
  `debug ("m", s"...")` builds the string even when off; keep such calls out of per-car / per-event code.
- **Preserve file format on edit.** Keep line endings and encoding; no reformatting outside the change.
