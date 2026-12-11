"""Presale announcements in event time around the revisions of the basic construction cost (Figure 5, Figure A.1, Table A.3).

Step 0  the pooled 2x2 PPML of n19_cap_timing.R (Table 9) is re-estimated with pyfixest; the script stops if it differs
Step 1  event-time PPML, layouts A (15-day bins, [-45,44]), B (15-day bins, [-60,59]), C (7-day bins, [-42,41]);
        revision and placebo dates; announcements and units; joint Wald tests; robustness for A
Step 2  shifted-date curve for the pooled Post x capped coefficient (Figure A.1)
Layout A is the one reported in the paper (Figure 5, Table A.3); layouts B and C are robustness checks.
Outputs: out/cap_event_bins.csv, out/cap_event_tests.csv, out/cap_shift.csv, out/cap_event_summary.json, out/cap_event_rawbins.csv
"""
import sys, os, json, warnings
HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
warnings.filterwarnings("ignore")
import numpy as np
import pandas as pd
from scipy import stats
import cap_common as cc

OUT = os.path.join(HERE, "out")
SSC = cc.SSC
ah, real, xo, fake = cc.load()
summary = dict(sample_n=len(ah), first_date=str(ah.date.min().date()), last_date=str(ah.date.max().date()),
               real_dates=[str(d.date()) for d in real], extraordinary_dates=[str(d.date()) for d in xo],
               placebo_dates=[str(d.date()) for d in fake],
               ssc="pyfixest ssc(k_adj=True, k_fixef='nonnested', G_adj=True, G_df='min'); CRV1 by revision date")

# ---------------- Step 0 ----------------
cr = cc.cells(ah, real, 45); cf = cc.cells(ah, fake, 45)
gate = {}
published = {"rev_n": (0.633, 0.233), "plc_n": (-0.265, 0.191), "rev_u": (0.659, 0.282), "plc_u": (-0.217, 0.257)}
for key, d, y in [("rev_n", cr, "n"), ("plc_n", cf, "n"), ("rev_u", cr, "u"), ("plc_u", cf, "u")]:
    r = cc.est22(d, y, SSC)
    r["match_3dp"] = bool(round(r["b"], 3) == published[key][0] and round(r["se"], 3) == published[key][1])
    gate[key] = r
cnt = cr.groupby(["cap", "bin"]).n.sum()
gate["counts"] = dict(capped_pre=int(cnt[(1, 0)]), capped_post=int(cnt[(1, 1)]), uncapped_pre=int(cnt[(0, 0)]), uncapped_post=int(cnt[(0, 1)]))
gate["counts_match"] = gate["counts"] == dict(capped_pre=54, capped_post=115, uncapped_pre=373, uncapped_post=422)
gate["pass"] = all(gate[k]["match_3dp"] for k in published) and gate["counts_match"]
summary["gate"] = gate
print("GATE", gate["pass"], {k: (round(gate[k]["b"], 6), round(gate[k]["se"], 6)) for k in published}, gate["counts"])
if not gate["pass"]:
    raise SystemExit("the pooled estimates differ from Table 9")

# ---------------- Step 1 ----------------
LAYOUTS = {"A": dict(width=15, W=45), "B": dict(width=15, W=60), "C": dict(width=7, W=42)}
bins_rows, test_rows, raw_rows = [], [], []
z = stats.norm.ppf(0.975)


def run(layout, dset, outcome, d, tag=""):
    y = "n" if outcome == "announcements" else "u"
    out, info = cc.est_event(d, y, -1, SSC)
    w = LAYOUTS[layout]["width"]
    capped = d[d.cap == 1].groupby("bin")[y].sum(); unc = d[d.cap == 0].groupby("bin")[y].sum()
    for _, r in out.iterrows():
        k = int(r.bin)
        bins_rows.append(dict(layout=layout, sample=tag or "all", date_set=dset, outcome=outcome, bin=k,
                              lo_day=k * w, hi_day=k * w + w - 1, mid_day=k * w + (w - 1) / 2, ref=k == -1,
                              b=r.b, se=r.se, exp_b=np.exp(r.b), ci_lo=r.b - z * r.se if k != -1 else np.nan,
                              ci_hi=r.b + z * r.se if k != -1 else np.nan,
                              p=2 * stats.norm.sf(abs(r.b / r.se)) if k != -1 else np.nan,
                              n_cells=info["nobs"], n_events=float(capped.get(k, 0)), n_events_uncapped=float(unc.get(k, 0))))
    for part in ["pre", "post"]:
        t = info[part]
        test_rows.append(dict(layout=layout, sample=tag or "all", date_set=dset, outcome=outcome, test=part, q=t["q"],
                              rank=t.get("rank"), chi2=t["chi2"], p_chi2=t["p_chi2"], F=t["F"], p_F=t["p_F"],
                              n_cells=info["ncells"], n_obs=info["nobs"], dropped=info["dropped"],
                              clusters=info["clusters"], pr2=info["pr2"], events=info["events"]))
    return out, info


for L, par in LAYOUTS.items():
    for dset, dates in [("revision", real), ("placebo", fake)]:
        d = cc.cells(ah, dates, par["W"], par["width"])
        for outcome in ["announcements", "units"]:
            run(L, dset, outcome, d)
        g = d.groupby(["cap", "bin"]).agg(n=("n", "sum"), u=("u", "sum")).reset_index()
        g["layout"] = L; g["date_set"] = dset
        raw_rows.append(g)
        # separation diagnostics: capped bins with zero total, date x cap groups with zero total
        zc = g[(g.cap == 1) & (g.n == 0)].bin.tolist()
        zg = d.groupby("Rcap").n.sum(); zg = zg[zg == 0].index.tolist()
        summary.setdefault("separation", {})[f"{L}_{dset}"] = dict(capped_bins_zero_total=zc, zero_groups_announcements=zg)

# robustness (A): drop 2023-03-01
dA = cc.cells(ah, [r for r in real if str(r.date()) != "2023-03-01"], 45, 15)
run("A", "revision", "announcements", dA, tag="drop_2023-03-01")
run("A", "revision", "units", dA, tag="drop_2023-03-01")
x = cc.est22(cr[cr.R != "2023-03-01"], "n", SSC)
summary["robust_A_drop2023m3_pooled"] = dict(b=x["b"], se=x["se"], exp_b=float(np.exp(x["b"])), nobs=x["nobs"])
# leave-one-date-out of pooled 2x2 coefficient
loo = []
for R in cr.R.unique():
    x = cc.est22(cr[cr.R != R], "n", SSC)
    loo.append(dict(dropped=R, b=x["b"], se=x["se"]))
loo = pd.DataFrame(loo)
summary["loo_pooled"] = dict(min=float(loo.b.min()), max=float(loo.b.max()), argmin=loo.dropped[loo.b.idxmin()],
                             argmax=loo.dropped[loo.b.idxmax()], se_min=float(loo.se.min()), se_max=float(loo.se.max()),
                             min_z=float((loo.b / loo.se).min()), all=loo.to_dict("records"))

bins = pd.DataFrame(bins_rows); tests = pd.DataFrame(test_rows)
bins.to_csv(os.path.join(OUT, "cap_event_bins.csv"), index=False)
tests.to_csv(os.path.join(OUT, "cap_event_tests.csv"), index=False)
pd.concat(raw_rows).to_csv(os.path.join(OUT, "cap_event_rawbins.csv"), index=False)

# ---------------- Step 2 ----------------
sh = []
for s in range(-90, 91, 5):
    dd = [r + pd.Timedelta(days=s) for r in real]
    d = cc.cells(ah, dd, 45)
    x = cc.est22(d, "n", SSC)
    sh.append(dict(s=s, b=x["b"], se=x["se"], exp_b=np.exp(x["b"]), ci_lo=x["b"] - z * x["se"], ci_hi=x["b"] + z * x["se"],
                   nobs=x["nobs"], events=x["events"], capped=int(d[d.cap == 1].n.sum())))
sh = pd.DataFrame(sh)
sh.to_csv(os.path.join(OUT, "cap_shift.csv"), index=False)
far = sh[sh.s.abs() >= 45]
b0 = float(sh.loc[sh.s == 0, "b"].iloc[0])
summary["shift"] = dict(b0=b0, far_min=float(far.b.min()), far_max=float(far.b.max()),
                        far_s_at_max=int(far.s[far.b.idxmax()]), n_far=len(far), n_far_ge_b0=int((far.b >= b0).sum()),
                        all_rank_b0=int((sh.b >= b0).sum()), n_all=len(sh))
with open(os.path.join(OUT, "cap_event_summary.json"), "w", encoding="utf-8") as f:
    json.dump(summary, f, indent=2, default=lambda o: o.item() if hasattr(o, "item") else str(o))
print(tests[tests["sample"] == "all"][["layout", "date_set", "outcome", "test", "q", "rank", "p_chi2", "p_F", "n_obs", "dropped"]].to_string())
print(bins[(bins.outcome == "announcements")][["layout", "sample", "date_set", "bin", "b", "se", "exp_b", "n_events", "n_events_uncapped"]].round(3).to_string())
print(json.dumps({k: summary[k] for k in ["robust_A_drop2023m3_pooled", "shift", "separation"]}, indent=1, default=str))
print({k: v for k, v in summary["loo_pooled"].items() if k != "all"})
