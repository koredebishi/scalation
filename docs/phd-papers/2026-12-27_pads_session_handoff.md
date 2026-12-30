# PADS 2027 session handoff, 2026-12-27

Paper: `docs/PADS-Fire-AI/PADS-2027/sigconf.tex` (acmart sigconf, anonymous). Only one copy in the repo.
Korede also edits in Overleaf. The local file was overwritten by older copies twice on 12-27, so check the
file before acting (the current one has the RQs at the start of Results).

## Outline (applied 12-27, headings only, text unchanged)
1. Introduction (Korede's rough draft of P1-P4 and the four contribution bullets)
2. Related Work: 2.1 Microscopic and mesoscopic traffic simulation; 2.2 Hybrid traffic simulation;
   2.3 Process-interaction simulation (key lists only). Korede renames "Background and Related Work" to
   "Related Work" in Overleaf.
3. Methodology: One agenda, two resolutions; Microscopic dynamics; Mesoscopic dynamics; Resolution handoffs;
   Measurement. "Problem formulation" heading removed, its two paragraphs open the section.
4. Simulation Setup: Networks and data; Configurations and metrics
5. Results: Computational cost; Station-level accuracy; Lane-level accuracy (new, pad only); Temporal dynamics;
   Flow-density relationships
6. Discussion; 7. Limitations and Future Directions; 8. Conclusion. Appendix: lane tables, Eaton.

Sections 3-5 hold writing pads: one line per paragraph, "Tables: ... Figures: ... Citations: ...".

## Contributions (no numbers, PADS style; checked against two PADS papers)
1. One process-interaction engine, one event agenda, the vehicle keeps its identity across resolutions.
2. Meso link speed and discharge from the equilibrium of the same IDM, so one calibration serves both.
3. Computational evaluation: activations, wall-clock runtime and speedup of Mixed and Meso against Micro.
4. Validation against PeMS at 14 stations, station and lane level reported separately (MAE, NRMSE).
Numbers belong in the abstract and Results. From `tab:cost`: Mixed cuts activations by 49-61% and runtime by 44-58%,
speedup 1.8-2.4x. Meso cuts activations by 90-95% and runtime by 87-93%, speedup 7.4-14.7x.

## Research questions (Korede's, at the start of Results)
RQ1 computational cost; RQ2 accuracy against PeMS at station and lane level, with the paired test on network
NRMSE; RQ3 temporal dynamics and flow-density. RQ3 must allow "not reproduced" (Redwood Creek S5).

## Paired test (common random numbers) in the tables, done 12-27
- `figures/pads_paper_tables.py`: `mark_paired()` adds a dagger to Mixed and Meso network NRMSE cells when
  |model - micro| > 95% half-width from `log/simulation/pads_reps/<corridor>/comparison.txt`
  (= the "differs" verdict of `ReplicationRun.writeComparison`).
- Generator run once on 12-27 (Korede asked). 8 daggers: all six speed network cells, Pasadena flow Mixed and Meso.
  No other number changed. `figures/table.tex` and `appendixTable.tex` mirrors now match `sigconf.tex` captions.
- Caption sentence in `tab:pems-flow` and `tab:pems-speed` is marked DRAFT (Claude) and points to `sec:metrics`.
  Configurations and metrics P2 is still a lorem placeholder and must explain the paired test.
- Paired values (speed NRMSE, percentage points): Mixed -0.89/-0.33/-0.30, Meso +0.22/-0.68/-0.69
  (DD/RW/Pasadena). Flow: no difference on US-101; Pasadena +0.13 (Mixed), +0.16 (Meso).

## Skill score (reported in run files, not in the paper)
- `SimulationReport.scala:424-453`: skill = 1 - MSE_sim / MSE_naive over bins 2..n; naive = previous observed
  PeMS bin. Computed correctly on matching bins.
- Station speed skill is negative at most stations (as low as -14.6 at Redwood Creek S5), flow skill 0.57-0.89
  on US-101 (Pasadena S4 -1.2). Cause: the naive forecast sees the observed previous bin; speed series are
  smooth, so a steady speed bias (e.g. DD S4 sim 21.8 vs PeMS 24.4 m/s) gives a large ratio.
- Skill is a forecasting benchmark, not an open-loop validation measure. The paper uses MAE and NRMSE.

## Open items
- Pasadena held-out days 2024-12-10 and 2024-12-17: PeMS data present, `pads_reps/i210w/<day>/` empty.
  `I210WConfig.scala:228-229` marks 12-03 as the calibration day.
- Duplicate `\label{eq:nrmse}` in `sigconf.tex` (already in Korede's restored version).
- Redwood Creek length (3.53 km in `tab:workloads`) may be the sum of guessed GPS gaps; needs PeMS metadata.
- Handoffs (42 words) and Measurement (28 words) are thin for contributions 1 and 4.
- Methodology opening line still says "states the problem".
- `\nocite` of 8 keys before the bibliography is temporary.
- Reference extracts (abstract + conclusion per cited key) are in the vault:
  `C:\Users\kored\OneDrive\Desktop\Candidacy-Exam-Text\dessertation\ref_extracts.md`.
- Writing order agreed: Results -> Setup -> Handoffs/Measurement -> Related Work -> Discussion/Limitations/
  Conclusion -> Abstract -> trim Introduction.

## Rules repeated by Korede
All prose is Korede's; anything Claude writes in the paper is marked DRAFT. Station and lane metrics never mixed.
No new files in the paper folder without approval. Read the current `sigconf.tex` before any edit.
