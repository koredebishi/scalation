"""Fundamental diagram: Donald Doyle PeMS lane data vs simulated lane data, IDM equilibrium curve on all panels.

PeMS file layout (one row per 15-min bin): time, then (flow veh/15min, speed mph) for lanes 1-4,
then the station total.
Simulated: <model>_mean_validation_data.csv (ReplicationResults.write, mean over the replications):
S{s}L{l}_Flow (veh/15min), S{s}L{l}_Speed (m/s).
Density is derived the same way for both: k = q / v (measured symmetrically).
IDM parameters are the model defaults in Vehicle.def_prop (Vehicle.scala:169-177).
usage: python fd_plot.py <pems_dir> <sim_csv> <model_label> <out_png>
"""
import sys, csv
import numpy as np
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt

pems_dir, sim_csv, model, out = sys.argv[1:5]
files = ["1-401112ML.csv", "2-401104ML.csv", "3-400712ML.csv", "4-400450ML.csv", "5-407463ML.csv"]
MPH = 1.609344

def keep (flow15, spd_kmh, k, q, v):
    flow = flow15 * 4                                           # veh/h/lane
    if flow > 0 and spd_kmh > 0:
        q.append (flow); v.append (spd_kmh); k.append (flow / spd_kmh)

def load_pems ():
    k, q, v = [], [], []
    for f in files:
        for row in csv.reader (open (f"{pems_dir}/{f}")):
            vals = [float (x) for x in row[1:]]
            for lane in range (4):                              # lanes only, not the station total
                keep (vals[2 * lane], vals[2 * lane + 1] * MPH, k, q, v)
    return map (np.array, (k, q, v))

def load_sim ():
    k, q, v = [], [], []
    rows = list (csv.DictReader (open (sim_csv)))
    for r in rows:
        for s in range (1, 6):
            for l in range (1, 5):
                keep (float (r[f"S{s}L{l}_Flow"]), float (r[f"S{s}L{l}_Speed"]) * 3.6, k, q, v)
    return map (np.array, (k, q, v))

data = {"PeMS (measured, one day)": load_pems (),
        f"Simulated {model} (mean of 10 replications)": load_sim ()}

# IDM equilibrium: gap s_e(v) = (s0 + v T) / sqrt(1 - (v/v0)^delta); k = 1 / (s_e + len)
s0, T, delta, L, v0 = 2.0, 1.0, 4.0, 4.0, 33.528               # m, s, -, m, m/s
vs = np.linspace (0.01, v0 * 0.9999, 2000)
se = (s0 + vs * T) / np.sqrt (1 - (vs / v0) ** delta)
kI = 1000.0 / (se + L); vI = vs * 3.6; qI = kI * vI
i = qI.argmax ()

BLUE, AQUA, ORANGE, INK, INK2, GRID = "#257de0", "#00b894", "#f47230", "#1f1f1f", "#6b6b6b", "#e6e6e6"
plt.rcParams.update ({"font.size": 10, "axes.edgecolor": INK2, "axes.labelcolor": INK,
                      "xtick.color": INK2, "ytick.color": INK2})
fig, axes = plt.subplots (2, 2, figsize=(12, 9.2))
XMAX, QMAX, VMAX = 60, 3000, 135                                # same limits on every panel

for (label, (k, q, v)), color, (a1, a2) in zip (data.items (), (BLUE, AQUA), axes):
    for ax in (a1, a2):
        ax.grid (color=GRID, lw=0.8); ax.set_axisbelow (True)
        for s in ("top", "right"): ax.spines[s].set_visible (False)
        ax.set_xlim (0, XMAX); ax.set_xlabel ("density k (veh/km/lane)")
    a1.scatter (k, q, s=14, color=color, alpha=0.55, edgecolor="white", lw=0.4,
                label=f"{label}, n = {len (k)}")
    a1.plot (kI, qI, color=ORANGE, lw=2, label="IDM equilibrium (T=1 s, s0=2 m, v0=121 km/h)")
    a1.axhline (q.max (), color=color, lw=1, ls="--")
    a1.text (XMAX * 0.98, q.max () + 40, f"max flow {q.max ():.0f}", ha="right", color=INK, fontsize=9)
    a1.set_ylim (0, QMAX); a1.set_ylabel ("flow q (veh/h/lane)")
    a1.set_title (f"{label}: flow vs density", loc="left", color=INK, fontsize=10)
    a1.legend (frameon=False, loc="upper left", fontsize=9)

    a2.scatter (k, v, s=14, color=color, alpha=0.55, edgecolor="white", lw=0.4, label=label)
    a2.plot (kI, vI, color=ORANGE, lw=2, label="IDM equilibrium")
    a2.set_ylim (0, VMAX); a2.set_ylabel ("speed v (km/h)")
    a2.set_title (f"{label}: speed vs density", loc="left", color=INK, fontsize=10)
    a2.legend (frameon=False, loc="lower left", fontsize=9)
    print (f"{label}: n {len (k)}  max flow {q.max ():.0f}  max k {k.max ():.1f}  "
           f"min speed {v.min ():.1f}  max speed {v.max ():.1f}")

fig.suptitle ("Fundamental diagram, US-101 Donald Doyle, 5 sensors x 4 lanes, 15-min bins, 06:00-18:00",
              x=0.01, ha="left", color=INK, fontsize=11)
fig.text (0.01, 0.005, "Density derived as k = q / v for both rows. Simulated points are means over 10 replications "
          "(smoother than one measured day).\nIDM curve: steady state on a uniform road, car length 4 m. "
          f"IDM capacity {qI[i]:.0f} veh/h/lane.", color=INK2, fontsize=8)
fig.tight_layout (rect=(0, 0.035, 1, 0.97))
fig.savefig (out, dpi=150)
