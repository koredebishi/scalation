# Cost figure plan for PADS 2027 (2026-12-10)

Decision: show the cost of micro / mixed / meso the way Natrajan 1997 (MRE) splits it, laid out
the way Helms 2018 presents it, with both parts measured in our runs.

## Alignment

| | Natrajan 1997 (MRE), Fig. 9 | Helms 2018, Figs. 6-7 + Table 1 | Ours |
|---|---|---|---|
| Configurations | FA, FD, MRE | 4 settings of one hybrid algorithm | Micro, Mixed, Meso |
| Model work | Simulation cost | Simulation steps (log scale) | Agenda activations (log scale) |
| Boundary work | Consistency maintenance cost | Steps with vs without a complex reaction | Handoffs micro->meso + meso->micro |
| Total | Simulation + consistency | none | Activations, handoffs shown as their share |
| Real time | none (unit costs) | Runtime s, mean (sd) | Time per replication, mean, sd, 95% |
| Accuracy next to cost | none | Yes: results do not differ | Yes: fitness / NRMSE (ours differ) |
| How obtained | Counted, unit cost per operation | Measured | Measured, 10 reps, common random numbers |

## What we take
- Natrajan: split total cost into model work and boundary (handoff) work.
- Helms: accuracy first, then runtime, then counts on a log scale.
- Ours adds: both measured, plus wall-clock time, because unit costs differ
  (Donald Doyle: about 4.6 us per micro activation vs 7.4 us per meso activation).

## Third paper: Siguenza-Torres, ..., Cai et al., SIGSIM-PADS 2025 (Autonomic CityMoS)
- Distributed micro traffic simulator that changes its number of compute nodes at runtime.
- Same split again: Fig. 11 bars = "Pure Simulation" + "Adaptation Overhead" (CPU seconds).
- Their migrations (vehicle crosses a partition boundary) = our handoffs (vehicle crosses a resolution boundary).
- Their lesson (Sec. 6.5, Fig. 12): the simple cost model failed after the traffic pattern changed at 15:00
  because it did not count migrations directly; the partition-aware model did and predicted well.
  Supports counting handoffs directly instead of folding them into total activations.
- Not to copy: their online fitted cost models (used to choose node count). We need measured counts and time only.
- Positioning: they cut micro cost with more machines; we cut the work itself inside one engine.
  Present their route fairly, as a valid alternative (could be combined). Cai's group is active at PADS / TOMACS.
- Only this Cai paper is added. The T-ITS 2025 trajectory reconstruction paper is not needed (data fitting).

| | Model work | Boundary work |
|---|---|---|
| Natrajan 1997 | Simulation cost | Consistency cost |
| Siguenza-Torres/Cai 2025, Fig. 11 | Pure simulation (CPU s) | Adaptation overhead |
| Ours | Agenda activations | Handoffs |

## Figure idea (after the rerun)
- Stacked bars like their Fig. 11: one panel per corridor, bars micro / mixed / meso,
  bottom = activations, top = handoffs, total printed on top.
- Expected: no handoff part for micro and meso; a thin sliver for mixed (~2.5% on Donald Doyle, estimate).
  The thin sliver is the finding: the boundary costs little, the saving comes from fewer activations.
- Plain axis with totals printed (stacked bars on a log axis read badly).
- Time cannot be split this way (handoffs are not timed separately): show time as a second bar chart or numbers.
- Pipeline: Scala -> CSV -> Python -> figure.

## Cautions
- Helms' "simulation step" is one pass of their whole hybrid algorithm; our activation is one vehicle
  run by the scheduler. Cite Helms for the evaluation design, never compare the step counts.
- Our three corridors differ in layout, ramps, demand and meso share: "cost across three real
  corridors", not "cost as size grows".

## Status
- Activations and time per replication: measured (10 reps, pads_reps summaries).
- Handoff counters: code added in Pathway, the three _withMeso models and ReplicationRun;
  not compiled or run yet. After the rerun, mixed fitness must equal 8.0494 / 11.9519 / 22.8639.
- Expected Donald Doyle mixed handoffs (estimate, not a run): about 58,700 micro->meso and
  114,600 meso->micro per replication.
