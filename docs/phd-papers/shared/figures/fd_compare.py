"""Flow-density for PeMS vs micro / mixed / meso on the three PADS corridors.

PeMS layouts: Donald Doyle = lane pairs then station total; Redwood and Pasadena = station total then
lane pairs (detected below: total-first when the first value equals the sum of the lane flows).
Simulated: <model>_mean_validation_data.csv, S{s}L{l}_Flow (veh/15min), S{s}L{l}_Speed (m/s).
Density derived the same way for every source: k = q / v.
usage: python fd_compare.py <repo_root> <out_dir>
"""
import sys, csv, os
import numpy as np
import matplotlib
matplotlib.use ("Agg")
import matplotlib.pyplot as plt

root, out_dir = sys.argv[1:3]
MPH = 1.609344
CORRIDORS = [
    ("US-101 Donald Doyle", "data/Mainline_VDS_Donald_Doyle", "log/simulation/pads_reps/donalddoyle", 4, 5,
     ["1-401112ML.csv", "2-401104ML.csv", "3-400712ML.csv", "4-400450ML.csv", "5-407463ML.csv"]),
    ("US-101 Redwood Creek", "data/Mainline_VDS_Redwood_Creek_US101-N", "log/simulation/pads_reps/redwood", 5, 5,
     ["1-404531ML.csv", "2-404532ML.csv", "3-401834ML.csv", "4-401833ML.csv", "5-401929ML.csv"]),
    ("I-210 W Pasadena (2024-12-03)", "data/Mainline_VDS_I210W_Pasadena_15min/2024-12-03",
     "log/simulation/pads_reps/i210w/2024-12-03", 5, 4,
     ["1-717649ML.csv", "2-717644ML.csv", "3-717642ML.csv", "4-717637ML.csv"])]
MODELS = [("micro", "#257de0"), ("mixed", "#f47230"), ("meso", "#00b894")]
GRAY, INK, INK2, GRID = "#b4b4b4", "#1f1f1f", "#6b6b6b", "#e6e6e6"

def add (flow15, kmh, k, q):
    if flow15 > 0 and kmh > 0:
        q.append (flow15 * 4); k.append (flow15 * 4 / kmh)

PEMS_SENSOR = {}                                                # data dir -> sensor number (1-based) of each PeMS point

def load_pems (d, files, nl):
    k, q, sens = [], [], []
    for si, f in enumerate (files, 1):
        for row in csv.reader (open (os.path.join (root, d, f))):
            vals = [float (x) if x.strip () else 0.0 for x in row[1:]]
            lanes_after = vals[2::2]
            total_first = abs (vals[0] - sum (lanes_after)) <= 2
            start = 2 if total_first else 0
            for l in range (nl):
                n0 = len (k)
                add (vals[start + 2 * l], vals[start + 2 * l + 1] * MPH, k, q)
                if len (k) > n0: sens.append (si)
    PEMS_SENSOR[d] = np.array (sens)
    return np.array (k), np.array (q)

def load_sim (d, model, ns, nl):
    k, q = [], []
    for r in csv.DictReader (open (os.path.join (root, d, f"{model}_mean_validation_data.csv"))):
        for s in range (1, ns + 1):
            for l in range (1, nl + 1):
                add (float (r[f"S{s}L{l}_Flow"]), float (r[f"S{s}L{l}_Speed"]) * 3.6, k, q)
    return np.array (k), np.array (q)

def binned (k, q, w=2.0, nmin=5):
    edges = np.arange (0, k.max () + w, w); xs, ys = [], []
    for a, b in zip (edges[:-1], edges[1:]):
        m = (k >= a) & (k < b)
        if m.sum () >= nmin: xs.append ((a + b) / 2); ys.append (np.median (q[m]))
    return np.array (xs), np.array (ys)

def style (ax, xmax, qmax):
    ax.grid (color=GRID, lw=0.8); ax.set_axisbelow (True)
    for s in ("top", "right"): ax.spines[s].set_visible (False)
    ax.set_xlim (0, xmax); ax.set_ylim (0, qmax)

plt.rcParams.update ({"font.size": 10, "axes.edgecolor": INK2, "axes.labelcolor": INK,
                      "xtick.color": INK2, "ytick.color": INK2})
loaded = []
for name, pd, sd, nl, ns, files in CORRIDORS:
    pems = load_pems (pd, files, nl)
    sims = {m: load_sim (sd, m, ns, nl) for m, _ in MODELS}
    loaded.append ((name, pems, sims))
    print (name, "PeMS n", len (pems[0]), "max q %.0f max k %.1f" % (pems[1].max (), pems[0].max ()),
           " | " + "  ".join (f"{m}: n {len (s[0])} max q {s[1].max ():.0f} max k {s[0].max ():.1f}"
                              for m, s in sims.items ()))
XMAX = max (max (p[0].max (), *[s[0].max () for s in sims.values ()]) for _, p, sims in loaded) * 1.05
QMAX = max (max (p[1].max (), *[s[1].max () for s in sims.values ()]) for _, p, sims in loaded) * 1.15

# Figure 1 (paper candidate): one panel per corridor, PeMS points + binned median line per model
fig, axes = plt.subplots (1, 3, figsize=(15, 4.8), sharey=True)
for ax, (name, (pk, pq), sims) in zip (axes, loaded):
    style (ax, XMAX, QMAX)
    ax.scatter (pk, pq, s=10, color=GRAY, alpha=0.5, edgecolor="none", label="PeMS (points)")
    px, py = binned (pk, pq)
    ax.plot (px, py, color=INK, lw=2, ls="--", label="PeMS median")
    for m, c in MODELS:
        x, y = binned (*sims[m]); ax.plot (x, y, color=c, lw=2, marker="o", ms=4, label=m)
    ax.set_title (name, loc="left", color=INK); ax.set_xlabel ("density k (veh/km/lane)")
axes[0].set_ylabel ("flow q (veh/h/lane)")
axes[0].legend (frameon=False, loc="upper left", fontsize=9)
fig.suptitle ("Flow vs density by resolution: median flow in 2 veh/km density bins (bins with >= 5 points)",
              x=0.01, ha="left", color=INK, fontsize=11)
fig.text (0.01, 0.01, "Lane-level 15-min bins, 06:00-18:00, all sensors. Density k = q / v for every source. "
          "Simulated = mean over 10 replications per bin.", color=INK2, fontsize=8)
fig.tight_layout (rect=(0, 0.04, 1, 0.94)); fig.savefig (os.path.join (out_dir, "fd_resolution_lines.png"), dpi=150)

# Figure 2 (checking): 3 corridors x 4 sources, points
fig, axes = plt.subplots (3, 4, figsize=(16, 11), sharex=True, sharey=True)
for row, (name, pems, sims) in zip (axes, loaded):
    srcs = [("PeMS", INK2, pems)] + [(m, c, sims[m]) for m, c in MODELS]
    for ax, (lab, c, (k, q)) in zip (row, srcs):
        style (ax, XMAX, QMAX)
        ax.scatter (k, q, s=8, color=c, alpha=0.5, edgecolor="none")
        ax.set_title (f"{name}: {lab}", loc="left", color=INK, fontsize=9)
        ax.text (0.97, 0.95, f"max flow {q.max ():.0f}", transform=ax.transAxes, ha="right", va="top",
                 color=INK, fontsize=8)
for ax in axes[-1]: ax.set_xlabel ("density k (veh/km/lane)")
for ax in axes[:, 0]: ax.set_ylabel ("flow q (veh/h/lane)")
fig.suptitle ("Flow vs density, PeMS vs micro / mixed / meso, lane-level 15-min bins", x=0.01, ha="left",
              color=INK, fontsize=11)
fig.tight_layout (rect=(0, 0, 1, 0.97)); fig.savefig (os.path.join (out_dir, "fd_resolution_grid.png"), dpi=130)

# Figure 3 (paper): grid with column headers once, corridor labels on the left, Redwood S5 marked
ROWS = ["Donald Doyle\n(US-101)", "Redwood Creek\n(US-101)", "Pasadena\n(I-210 W)"]
COLS = [("PeMS", INK2)] + [(m.capitalize (), c) for m, c in MODELS]
plt.rcParams.update ({"font.size": 8})
fig, axes = plt.subplots (3, 4, figsize=(7.0, 4.9), sharex=True, sharey=True)    # ACM full text width ~7 in
for r, (row, (name, pems, sims), corr) in enumerate (zip (axes, loaded, CORRIDORS)):
    srcs = [pems] + [sims[m] for m, _ in MODELS]
    for c, (ax, (k, q), (lab, col)) in enumerate (zip (row, srcs, COLS)):
        style (ax, 72, 2500)
        if c == 0 and r == 1:                                    # Redwood PeMS: S5 drawn apart
            s5 = PEMS_SENSOR[corr[1]] == corr[4]
            ax.scatter (k[~s5], q[~s5], s=3, color=col, alpha=0.45, edgecolor="none")
            ax.scatter (k[s5], q[s5], s=5, marker="x", color=INK, lw=0.45, alpha=0.7, label="S5 (last sensor)")
            ax.legend (frameon=False, loc="lower right", fontsize=7, handletextpad=0.2, markerscale=2)
        else:
            ax.scatter (k, q, s=3, color=col, alpha=0.45, edgecolor="none")
        ax.text (0.03, 0.95, f"max {q.max ():.0f}", transform=ax.transAxes, va="top", color=INK, fontsize=7)
        ax.tick_params (length=2, pad=1)
        if r == 0: ax.set_title (lab, color=INK, fontsize=9)
        if c == 0: ax.set_ylabel (ROWS[r], color=INK, fontsize=8)
fig.supxlabel ("density k (veh/km/lane)", fontsize=8, color=INK)
fig.supylabel ("flow q (veh/h/lane)", fontsize=8, color=INK, x=0.005)
fig.tight_layout (pad=0.4, h_pad=0.5, w_pad=0.3, rect=(0.015, 0, 1, 1))
fig.savefig (os.path.join (out_dir, "fd_resolution_grid_paper.png"), dpi=300)
fig.savefig (os.path.join (out_dir, "fd_resolution_grid_paper.pdf"))
