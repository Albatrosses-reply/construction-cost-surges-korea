"""Figures for the cap-timing event-time analysis.
Inputs: out/cap_event_bins.csv, out/cap_event_rawbins.csv, out/cap_shift.csv
Outputs: figures/Figure_5.pdf|png (layout A), figures/cap_event_B.pdf|png and cap_event_C.pdf|png (robustness, not reported),
         figures/Figure_A1.pdf|png (shifted revision calendars)
"""
import os
import numpy as np
import pandas as pd
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib import font_manager

HERE = os.path.dirname(os.path.abspath(__file__))
OUT = os.path.join(HERE, "out"); FIG = os.path.join(HERE, "figures")
NAVY, GRAY, LGRAY = "#1f3864", "#7f7f7f", "#d9d9d9"
avail = {f.name for f in font_manager.fontManager.ttflist}
serif = [f for f in ["Times New Roman", "STIXGeneral", "DejaVu Serif"] if f in avail]
plt.rcParams.update({"font.family": "serif", "font.serif": serif, "mathtext.fontset": "stix", "font.size": 9,
                     "axes.labelsize": 9, "legend.fontsize": 8, "xtick.labelsize": 8, "ytick.labelsize": 8,
                     "axes.spines.top": False, "axes.spines.right": False, "savefig.facecolor": "white"})

bins = pd.read_csv(os.path.join(OUT, "cap_event_bins.csv"))
raw = pd.read_csv(os.path.join(OUT, "cap_event_rawbins.csv"))
WIDTH = {"A": 15, "B": 15, "C": 7}

for L in ["A", "B", "C"]:
    w = WIDTH[L]
    b = bins[(bins.layout == L) & (bins["sample"] == "all") & (bins.outcome == "announcements")]
    r = b[b.date_set == "revision"].sort_values("bin"); p = b[b.date_set == "placebo"].sort_values("bin")
    fig, (a1, a2) = plt.subplots(2, 1, figsize=(6.5, 5.6), sharex=True, gridspec_kw=dict(height_ratios=[1.35, 1], hspace=0.10))
    off = w * 0.12
    a1.fill_between(r.mid_day, r.ci_lo.fillna(0), r.ci_hi.fillna(0), color=LGRAY, lw=0, label="95% CI, revision dates")
    a1.plot(r.mid_day, r.b, color=NAVY, marker="o", ms=4, lw=1.4, label="Revision dates")
    pe = p[~p.ref]
    a1.errorbar(pe.mid_day + off, pe.b, yerr=1.96 * pe.se, fmt="none", ecolor=GRAY, elinewidth=0.7, capsize=2)
    a1.plot(p.mid_day + off, p.b, color=GRAY, ls="--", marker="s", ms=3, lw=1.0, label="Placebo dates (1 June, 1 December)")
    a1.axhline(0, color="black", lw=0.6); a1.axvline(0, color="black", lw=0.6, ls=":")
    a1.set_ylabel("Capped $\\times$ bin coefficient (PPML)")
    a1.legend(loc="lower left", frameon=False, bbox_to_anchor=(0.0, 1.01), ncol=3, borderaxespad=0, handlelength=1.8, columnspacing=1.2)
    a1.text(-0.1, 1.08, "(a)", transform=a1.transAxes, fontsize=10, va="top")
    # panel (b): raw counts per bin over the 13 revision dates
    q = raw[(raw.layout == L) & (raw.date_set == "revision")]
    c = q[q.cap == 1].sort_values("bin"); u = q[q.cap == 0].sort_values("bin")
    mid = c.bin * w + (w - 1) / 2
    bw = w * 0.38
    a2.bar(mid - bw / 2, c.n, width=bw, color=NAVY, label="Capped (left axis)")
    a3 = a2.twinx(); a3.spines["right"].set_visible(True); a3.spines["top"].set_visible(False)
    a3.bar(mid + bw / 2, u.n, width=bw, color=LGRAY, edgecolor=GRAY, lw=0.5, label="Uncapped (right axis)")
    a2.set_ylim(0, c.n.max() * 1.4); a3.set_ylim(0, u.n.max() * 1.4)
    a2.set_ylabel("Capped announcements"); a3.set_ylabel("Uncapped announcements")
    a2.axvline(0, color="black", lw=0.6, ls=":")
    h1, l1 = a2.get_legend_handles_labels(); h2, l2 = a3.get_legend_handles_labels()
    leg = a2.legend(h1 + h2, l1 + l2, loc="upper left", frameon=True, ncol=2, edgecolor="none", facecolor="white", framealpha=1)
    leg.set_zorder(5); a2.set_zorder(a3.get_zorder() + 1); a2.patch.set_visible(False)
    a2.text(-0.1, 1.0, "(b)", transform=a2.transAxes, fontsize=10, va="top")
    edges = np.arange(c.bin.min() * w, (c.bin.max() + 1) * w + 1, w)
    a2.set_xticks(edges if len(edges) <= 9 else edges[::2])
    a2.set_xlabel(f"Days relative to the revision date ({w}-day bins, plotted at bin midpoints)")
    for ext in ["pdf", "png"]:
        fig.savefig(os.path.join(FIG, ("Figure_5" if L == "A" else f"cap_event_{L}") + f".{ext}"), dpi=300, bbox_inches="tight")
    plt.close(fig)

sh = pd.read_csv(os.path.join(OUT, "cap_shift.csv"))
fig, ax = plt.subplots(figsize=(6.5, 2.8))
ax.fill_between(sh.s, sh.ci_lo, sh.ci_hi, color=LGRAY, lw=0, label="95% CI")
ax.plot(sh.s, sh.b, color=GRAY, marker="o", ms=2.5, lw=1.0, label="Shifted calendar")
s0 = sh[sh.s == 0]
ax.plot(s0.s, s0.b, color=NAVY, marker="o", ms=6, ls="none", label="Actual revision dates ($s=0$)")
ax.axhline(0, color="black", lw=0.6)
ax.set_xlabel("Common shift $s$ of the 13 revision dates (days)")
ax.set_ylabel("Post $\\times$ capped (PPML)")
ax.set_xticks(range(-90, 91, 15))
ax.legend(loc="lower right", frameon=False)
for ext in ["pdf", "png"]:
    fig.savefig(os.path.join(FIG, f"Figure_A1.{ext}"), dpi=300, bbox_inches="tight")
plt.close(fig)
print("figures done", serif)
