# Figure 2 of the forest change article: forest gained, lost and net change a year
# by region and for the lower 48 states, with FAO's published U.S. net change for reference.
# Input: ../regions3.csv (thousand acres a year and standard errors). Usage:
#   python3 fig2_gain_loss_net.py [out.png]
# FAO values: Global Forest Resources Assessment 2025, forest extent and change chapter:
#   United States net change +437,000 ha a year (2000-2015) and -120,000 ha a year (2015-2025).
import os
import sys

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd

HERE = os.path.dirname(os.path.abspath(__file__))
OUT = sys.argv[1] if len(sys.argv) > 1 else "forest-gained-lost-net-by-region.png"
HA_TO_AC = 2.4710538
FAO = [(437000 * HA_TO_AC / 1e6, "2000\u20132015"), (-120000 * HA_TO_AC / 1e6, "2015\u20132025")]

plt.rcParams.update({"font.size": 15, "axes.labelsize": 17, "xtick.labelsize": 15, "ytick.labelsize": 14,
                     "legend.fontsize": 15, "font.family": "DejaVu Sans"})
r = pd.read_csv(os.path.join(HERE, "..", "regions3.csv"))
regs = ["South", "North", "West", "CONUS"]
names = ["South", "North", "West", "Lower 48 states"]
spec = [("gain", "Gained", "#01665E"), ("loss", "Lost", "#8C510A"), ("net", "Net change", "#2B3A55")]
RED = "#B2182B"
xc = np.array([0, 1.15, 2.3, 3.7])
w = 0.26

fig, ax = plt.subplots(figsize=(10, 6))
fig.subplots_adjust(left=0.105, right=0.985, top=0.9, bottom=0.17)
for j, (v, lab, col) in enumerate(spec):
    d = r[r["var"] == v].set_index("region").loc[regs]
    y = d.thousand_ac.values / 1000 * (-1 if v == "loss" else 1)
    e = 1.96 * d.se.values / 1000
    x = xc + (j - 1) * (w + 0.02)
    ax.bar(x, y, w, color=col, label=lab, zorder=3)
    ax.errorbar(x, y, yerr=e, fmt="none", ecolor="black", elinewidth=1.4, capsize=6, capthick=1.4, zorder=4)
    if v == "net":
        for xi, yi, ei in zip(x, y, e):
            s = f"{'+' if yi > 0 else chr(8722)}{abs(round(yi * 1000)):,.0f},000"
            if yi > 0:
                ax.text(xi, yi + ei + 0.07, s, ha="center", va="bottom", color=col, fontsize=14, fontweight="bold", zorder=6)
            else:
                ax.text(xi - w / 2 + 0.02, yi - ei - 0.07, s, ha="left", va="top", color=col, fontsize=14, fontweight="bold", zorder=6)
x0, x1 = xc[3] + 0.46, xc[3] + 0.92
for val, yrs in FAO:
    ax.plot([x0, x1], [val, val], color=RED, lw=2.6, ls=(0, (4, 2)), zorder=5)
    ax.text(x1 + 0.05, val + (0 if val > 0 else 0.12), f"FAO, all U.S.\n{yrs}\n{'+' if val > 0 else chr(8722)}{abs(val):.1f} million",
            color=RED, fontsize=12, va="center" if val > 0 else "top", ha="left", linespacing=1.25)
ax.annotate("", xy=((x0 + x1) / 2, FAO[1][0] + 0.04), xytext=((x0 + x1) / 2, FAO[0][0] - 0.04),
            arrowprops=dict(arrowstyle="->", color=RED, lw=1.6), zorder=5)
ax.axvline(3.0, color="#BDBDBD", lw=1.2, zorder=1)
ax.axhline(0, color="black", lw=1.2, zorder=5)
for s in ax.spines.values():
    s.set_visible(False)
ax.set_xticks(xc)
ax.set_xticklabels(names, fontweight="bold")
ax.tick_params(axis="x", length=0, pad=8)
ax.tick_params(axis="y", length=0)
yt = [-3, -2, -1, 0, 1, 2]
ax.set_yticks(yt)
ax.set_yticklabels([(chr(8722) if t < 0 else "+" if t > 0 else "") + str(abs(t)) for t in yt])
ax.set_ylim(-3.15, 2.5)
ax.set_xlim(-0.55, 5.75)
ax.yaxis.grid(True, color="#EBEBEB", lw=1.2, zorder=0)
ax.set_axisbelow(True)
ax.set_ylabel("Million acres a year")
ax.legend(loc="upper center", bbox_to_anchor=(0.42, 1.13), ncol=3, frameon=False, handlelength=1.2,
          handleheight=1.2, columnspacing=1.6)
fig.text(0.02, 0.022, "Black lines show approximate 95% intervals. Red dashes show FAO's published net change for the whole U.S.\n"
         "Authors' analysis of U.S. Forest Service FIA data, not yet peer reviewed.", fontsize=11, color="#595959",
         ha="left", linespacing=1.4)
fig.savefig(OUT, dpi=300)
