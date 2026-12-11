"""Shared data construction and PPML estimation for the cap-timing event-time analysis.

Sample and dates follow n19_cap_timing.R (Table 9).
"""
import os
import numpy as np
import pandas as pd
import pyfixest as pf
from scipy import stats
from scipy.special import gammaln

DATA = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "data")
AH = os.path.join(DATA, "applyhome_announcements.csv")
REV = os.path.join(DATA, "basic_construction_cost_revisions.csv")

# small-sample convention that reproduces the fixest estimates of n19_cap_timing.R (checked in n23_cap_event.py)
SSC = pf.ssc(k_adj=True, k_fixef="nonnested", G_adj=True, G_df="min")  # reproduces fixest defaults for fepois with vcov = ~R


def load():
    ah = pd.read_csv(AH, dtype=str, keep_default_na=False)
    ah = ah.drop_duplicates("HOUSE_MANAGE_NO", keep="first")
    ah = ah[(ah.HOUSE_SECD_NM == "APT") & (ah.RENT_SECD_NM == "분양주택") & (ah.HOUSE_DTL_SECD_NM == "민영")].copy()
    ah["date"] = pd.to_datetime(ah.RCRIT_PBLANC_DE, errors="coerce")
    ah["cap"] = (ah.PARCPRC_ULS_AT == "Y").astype(int)
    ah["units"] = pd.to_numeric(ah.TOT_SUPLY_HSHLDCO, errors="coerce")
    ah = ah[ah.date.notna()].reset_index(drop=True)
    rv = pd.read_csv(REV, dtype=str)
    rv["d"] = pd.to_datetime(rv.effective_date)
    real = sorted(rv.d[(rv.type == "scheduled") & (rv.d >= "2020-03-01") & (rv.d <= "2026-03-01")])
    xo = sorted(rv.d[(rv.type == "extraordinary") & (rv.d <= ah.date.max())])
    assert len(real) == 13 and len(xo) == 3, (len(real), len(xo))
    fake = sorted(pd.to_datetime([f"{y}-06-01" for y in range(2020, 2026)] + [f"{y}-12-01" for y in range(2020, 2026)]))
    return ah, real, xo, fake


def cells(ah, dates, W, width=None):
    """Cells date x cap x bin (bin = post indicator when width is None). Zero cells included."""
    rows = []
    for R in dates:
        rel = (ah.date - R).dt.days
        w = ah[(rel >= -W) & (rel <= W - 1)].copy()
        w["rel"] = rel[w.index]
        if width is None:
            w["bin"] = (w.rel >= 0).astype(int)
            bins = [0, 1]
        else:
            w["bin"] = np.floor(w.rel / width).astype(int)
            bins = list(range(-W // width, W // width))
        g = w.groupby(["cap", "bin"]).agg(n=("rel", "size"), u=("units", "sum")).reset_index()
        full = pd.MultiIndex.from_product([[0, 1], bins], names=["cap", "bin"]).to_frame(index=False)
        full = full.merge(g, on=["cap", "bin"], how="left").fillna({"n": 0, "u": 0.0})
        full["R"] = R.strftime("%Y-%m-%d")
        rows.append(full)
    d = pd.concat(rows, ignore_index=True)
    d["n"] = d.n.astype(int)
    d["Rcap"] = d.R + "_" + d.cap.astype(str)
    return d


def pseudo_r2(y, mu):
    ll = np.sum(y * np.log(np.where(mu > 0, mu, 1)) - mu - gammaln(y + 1))
    m = y.mean()
    ll0 = np.sum(y * np.log(m) - m - gammaln(y + 1))
    return 1 - ll / ll0


def fit(fml, d, ssc):
    m = pf.fepois(fml, data=d, vcov={"CRV1": "R"}, ssc=ssc)
    return m


def coef_table(m):
    names = list(m._coefnames)
    b = pd.Series(np.asarray(m._beta_hat).ravel(), index=names)
    V = pd.DataFrame(np.asarray(m._vcov), index=names, columns=names)
    return b, V


def est22(d, y, ssc):
    m = fit(f"{y} ~ post + postcap | Rcap", d.assign(post=d.bin, postcap=d.bin * d.cap), ssc)
    b, V = coef_table(m)
    yv = np.asarray(m._Y).ravel(); mu = np.asarray(m._Y_hat_response).ravel()
    return dict(b=b["postcap"], se=np.sqrt(V.loc["postcap", "postcap"]), bp=b["post"], sep=np.sqrt(V.loc["post", "post"]),
                nobs=int(m._N), clusters=d.R.nunique(), pr2=float(m._pseudo_r2), events=float(d[y].sum()))


def bname(k):
    return f"m{-k}" if k < 0 else f"p{k}"


def est_event(d, y, ref, ssc):
    bins = sorted(d.bin.unique())
    X = d.copy()
    terms = []
    for k in bins:
        if k == ref:
            continue
        X[f"d_{bname(k)}"] = (X.bin == k).astype(int)
        X[f"c_{bname(k)}"] = X[f"d_{bname(k)}"] * X.cap
        terms += [f"d_{bname(k)}", f"c_{bname(k)}"]
    m = fit(f"{y} ~ " + " + ".join(terms) + " | Rcap", X, ssc)
    b, V = coef_table(m)
    yv = np.asarray(m._Y).ravel(); mu = np.asarray(m._Y_hat_response).ravel()
    G = d.R.nunique()
    out = []
    for k in bins:
        if k == ref:
            out.append(dict(bin=k, b=0.0, se=np.nan))
            continue
        nm = f"c_{bname(k)}"
        out.append(dict(bin=k, b=b.get(nm, np.nan), se=np.sqrt(V.loc[nm, nm]) if nm in V.index else np.nan))
    out = pd.DataFrame(out)

    def wald(ks):
        nm = [f"c_{bname(k)}" for k in ks if f"c_{bname(k)}" in b.index]
        if not nm:
            return dict(q=0, chi2=np.nan, p_chi2=np.nan, F=np.nan, p_F=np.nan)
        bb = b[nm].values; VV = V.loc[nm, nm].values
        chi2 = float(bb @ np.linalg.pinv(VV) @ bb)
        q = len(nm); rank = np.linalg.matrix_rank(VV)
        return dict(q=q, rank=int(rank), chi2=chi2, p_chi2=float(stats.chi2.sf(chi2, q)), F=chi2 / q,
                    p_F=float(stats.f.sf(chi2 / q, q, G - 1)))

    pre = [k for k in bins if k < ref]
    post = [k for k in bins if k >= 0]
    info = dict(nobs=int(m._N), ncells=len(d), clusters=G, pr2=float(m._pseudo_r2), events=float(d[y].sum()),
                dropped=len(d) - int(m._N), pre=wald(pre), post=wald(post))
    return out, info
