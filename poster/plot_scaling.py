"""Poster variant of exp/plots/scalability.py: the upper panel only
(instructions to install vs. tree size), with its own x-axis labels.
Writes poster/fig-poster-scaling.pdf.
"""
import csv, pathlib
import matplotlib
matplotlib.use("pdf")
import matplotlib.pyplot as plt

HERE = pathlib.Path(__file__).resolve().parent
SRC = HERE.parent / "exp" / "data" / "scalability" / "add.csv"
OUT = HERE / "fig-poster-scaling.pdf"

RUNS = [
    ("reset", "stop the world", "#D55E00", "-", "s", 3),
    ("prefill", "whole-tree prefill", "#0072B2", (0, (3.5, 1.8)), "^", 2),
    ("rio", "Rio", "#009E73", "-", "o", 4),
]
plt.rcParams.update({
    "font.size": 7, "axes.labelsize": 7, "legend.fontsize": 6.5,
    "xtick.labelsize": 6.5, "ytick.labelsize": 6.5,
    "axes.linewidth": 0.6, "font.family": "serif",
})
series = {}
with SRC.open() as fh:
    for row in csv.DictReader(fh):
        series.setdefault(row["run"], []).append(
            (int(row["flows"]), int(row["main_install_instructions"])))

fig, ax = plt.subplots(figsize=(3.33, 1.6), constrained_layout=True)
for run, label, color, style, marker, z in RUNS:
    xs, ys = zip(*sorted(series[run]))
    ax.plot(xs, ys, label=label, color=color, linestyle=style,
            marker=marker, markersize=2.6, linewidth=1.1, zorder=z)
ax.grid(axis="y", linewidth=0.3, alpha=0.4)
for side in ("top", "right"):
    ax.spines[side].set_visible(False)
ax.set_xscale("log", base=2)
ax.set_xticks([4, 8, 16, 32, 64])
ax.get_xaxis().set_major_formatter(matplotlib.ticker.ScalarFormatter())
ax.minorticks_off()
ax.set_ylim(-60, 1200)
ax.set_yticks([0, 500, 1000])
ax.set_ylabel("instructions\nto install")
ax.set_xlabel("flows in the tree before the request")
ax.legend(loc="upper left", frameon=False, handlelength=2.0,
          borderpad=0.15, labelspacing=0.25)
fig.savefig(OUT)
print("wrote", OUT)
