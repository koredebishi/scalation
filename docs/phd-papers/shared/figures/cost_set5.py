# Cost figure set, round 5: round 4 + small gray value labels on every point / bar.
# 10 replications; error bars = 95% t-interval.
# Usage: python cost_set5.py <pads_reps_dir> <out_dir>
import sys, os, csv, math
import matplotlib.pyplot as plt
from matplotlib.lines import Line2D

root, outd = sys.argv[1], sys.argv[2]; os.makedirs (outd, exist_ok=True)
CORR = [("Donald Doyle", "donalddoyle", "#257de0", "o"), ("Redwood", "redwood", "#f47230", "s"),
        ("Pasadena", "i210w/2024-12-03", "#00b894", "^")]
RES  = [("micro", "#257de0", "o"), ("mixed", "#f47230", "s"), ("meso", "#00b894", "^")]
M    = [r for r, _, _ in RES]
INK, INK2, GRID = "#1f1f1f", "#6b6b6b", "#e6e6e6"
T = 2.262
plt.rcParams.update ({"font.size": 8, "axes.edgecolor": INK2, "axes.labelcolor": INK,
                      "xtick.color": INK2, "ytick.color": INK2})

R = {(d, m): list (csv.DictReader (open (f"{root}/{d}/{m}_per_rep.csv"))) for _, d, _, _ in CORR for m in M}
def col (d, m, c, s=1.0): return [float (r[c]) * s for r in R[(d, m)]]
def mci (x):
    n = len (x); mu = sum (x) / n; sd = math.sqrt (sum ((v - mu) ** 2 for v in x) / (n - 1))
    return mu, T * sd / math.sqrt (n)
def style (ax, title=None):
    if title: ax.set_title (title, loc="left", fontsize=8.5, color=INK)
    ax.grid (axis="y", color=GRID, lw=0.6); ax.set_axisbelow (True)
    for s in ("top", "right"): ax.spines[s].set_visible (False)
def xres (ax):
    ax.set_xticks (range (3)); ax.set_xticklabels (M); ax.set_xlim (-0.3, 2.3)
def save (fig, name):
    fig.savefig (f"{outd}/{name}.png", dpi=300, bbox_inches="tight"); fig.savefig (f"{outd}/{name}.pdf", bbox_inches="tight")
    plt.close (fig)
def legend (fig, handles, labels, y=1.06):
    fig.legend (handles, labels, loc="upper center", ncol=len (labels), frameon=False,
                bbox_to_anchor=(0.5, y), fontsize=8, handlelength=1.6)
LBL = dict (fontsize=7, color=INK2)
def labels_at (ax, x, items, gap, dx=0.1, fmt="{:.1f}", floor=None):
    """Label each y value beside x, pushed upward so labels sit at least gap (data units) apart."""
    pos = []
    for y in sorted (items):
        p = max (y, floor) if floor is not None and not pos else y
        if pos and p - pos[-1] < gap: p = pos[-1] + gap
        pos.append (p)
        ax.text (x + dx, p, fmt.format (y), va="center", ha="left" if dx >= 0 else "right", **LBL)
CORR_H = [Line2D ([], [], color=c, marker=mk, ms=4.5, lw=1.4) for _, _, c, mk in CORR]
CORR_L = [n for n, _, _, _ in CORR]
RES_H  = [Line2D ([], [], color=c, marker=mk, ms=6, lw=0) for _, c, mk in RES]

# 1. Fitness: one panel per corridor, own y-range
fig, axes = plt.subplots (1, 3, figsize=(7, 2.0))
for ax, (n, d, _, _) in zip (axes, CORR):
    mu = [mci (col (d, m, "fitness")) for m in M]
    ax.errorbar (range (3), [a for a, _ in mu], yerr=[h for _, h in mu], color=INK2, lw=1, capsize=1.5, zorder=1)
    for i, (_, rc, rmk) in enumerate (RES):
        ax.scatter (i, mu[i][0], color=rc, marker=rmk, s=30, zorder=3, edgecolor="white", lw=0.4)
        ax.text (i + 0.12, mu[i][0], f"{mu[i][0]:.2f}", va="center", ha="left", **LBL)
    lo = min (a for a, _ in mu); hi = max (a for a, _ in mu); pad = max (0.25, (hi - lo) * 0.3)
    ax.set_ylim (lo - pad, hi + pad); xres (ax); ax.set_xlim (-0.3, 2.6); style (ax, n)
axes[0].set_ylabel ("fitness")
fig.tight_layout (w_pad=1.5); save (fig, "1_fitness")

# 2. Events processed
fig, ax = plt.subplots (figsize=(3.33, 2.2))
EV = {}
for (n, d, c, mk) in CORR:
    EV[n] = [mci (col (d, m, "agenda_activations", 1e-6))[0] for m in M]
    ax.plot (range (3), EV[n], color=c, marker=mk, ms=4.5, lw=1.6)
for i in range (3): labels_at (ax, i, [EV[n][i] for n in EV], gap=3.2)
xres (ax); ax.set_xlim (-0.2, 2.45); ax.set_ylim (bottom=0); ax.set_ylabel ("events (millions)"); style (ax)
legend (fig, CORR_H, CORR_L, 1.08); fig.tight_layout (); save (fig, "2_events")

# 3. Wall-clock time and speedup
fig, (a1, a2) = plt.subplots (1, 2, figsize=(3.33, 2.2))
TM, SP = {}, {}
for (n, d, c, mk) in CORR:
    tm = [mci (col (d, m, "computation_ms", 1e-3)) for m in M]
    sp = [mci ([a / b for a, b in zip (col (d, "micro", "computation_ms"), col (d, m, "computation_ms"))]) for m in M]
    TM[n] = [a for a, _ in tm]; SP[n] = [a for a, _ in sp]
    for ax, v in [(a1, tm), (a2, sp)]:
        ax.errorbar (range (3), [a for a, _ in v], yerr=[h for _, h in v], color=c, marker=mk, ms=4, lw=1.4, capsize=1.5)
for i in range (3): labels_at (a1, i, [TM[n][i] for n in TM], gap=13, fmt="{:.0f}")
labels_at (a2, 1, [SP[n][1] for n in SP], gap=1.6, fmt="{:.1f}", dx=-0.1, floor=4.0)
labels_at (a2, 2, [SP[n][2] for n in SP], gap=1.6, fmt="{:.1f}")
for ax, t in [(a1, "(a) Time (s)"), (a2, "(b) Speedup (x)")]:
    xres (ax); ax.set_xlim (-0.3, 2.75); ax.set_ylim (bottom=0); style (ax, t)
fig.legend (CORR_H, CORR_L, loc="upper center", ncol=2, frameon=False, bbox_to_anchor=(0.5, 1.15), fontsize=8); fig.tight_layout (w_pad=0.8); save (fig, "3_time_speedup")

# 5. Handoffs in the mixed model, as % of its events
fig, ax = plt.subplots (figsize=(3.33, 2.0)); W = 0.36
for i, (n, d, _, _) in enumerate (CORR):
    ev = mci (col (d, "mixed", "agenda_activations"))[0]
    up = 100 * mci (col (d, "mixed", "handoffs_micro_to_meso"))[0] / ev
    dn = 100 * mci (col (d, "mixed", "handoffs_meso_to_micro"))[0] / ev
    ax.bar (i - W / 2, up, W * 0.92, color="#257de0")
    ax.bar (i + W / 2, dn, W * 0.92, color="#f47230")
    for x, v in ((i - W / 2, up), (i + W / 2, dn)):
        ax.text (x, v + 0.04, f"{v:.1f}", ha="center", va="bottom", **LBL)
ax.set_xticks (range (3)); ax.set_xticklabels (CORR_L); ax.set_ylabel ("% of events"); ax.set_ylim (0, 2.4); style (ax)
legend (fig, [plt.Rectangle ((0, 0), 1, 1, color=c) for c in ("#257de0", "#f47230")],
        ["micro to meso", "meso to micro"], 1.1)
fig.tight_layout (); save (fig, "5_handoffs")

# 6. Trade-off: fitness against time, one panel per corridor
fig, axes = plt.subplots (1, 3, figsize=(7, 2.2))
for ax, (n, d, _, _) in zip (axes, CORR):
    pts = [(mci (col (d, m, "computation_ms", 1e-3)), mci (col (d, m, "fitness"))) for m in M]
    ax.plot ([p[0][0] for p in pts], [p[1][0] for p in pts], color=GRID, lw=1.2, zorder=1)
    for (rn, rc, rmk), ((tx, th), (fy, fh)) in zip (RES, pts):
        ax.errorbar (tx, fy, xerr=th, yerr=fh, color=rc, marker=rmk, ms=6, capsize=2, lw=0.9,
                     mec="white", mew=0.4, zorder=3)
        side = -1 if rn == "micro" else 1
        ax.annotate (f"{fy:.2f}, {tx:.0f} s", (tx, fy), textcoords="offset points", xytext=(8 * side, 0),
                     ha="right" if side < 0 else "left", va="center", **LBL)
    ys = [p[1][0] for p in pts]; pad = max (0.25, (max (ys) - min (ys)) * 0.3)
    ax.set_ylim (min (ys) - pad, max (ys) + pad); ax.set_xlim (-0.08 * max (p[0][0] for p in pts), max (p[0][0] for p in pts) * 1.18)
    style (ax, n); ax.grid (axis="x", color=GRID, lw=0.6)
axes[0].set_ylabel ("fitness"); axes[1].set_xlabel ("time per run (s)")
legend (fig, RES_H, M, 1.08); fig.tight_layout (); save (fig, "6_tradeoff")
print ("done")
