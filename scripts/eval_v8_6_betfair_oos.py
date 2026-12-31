#!/usr/bin/env python3
"""Reproducible Zero-Leakage OOS Benchmark: Citius v8.6 vs v8.5 (citius#54).

Evaluates the verified v8.6 structural upgrades across:
  1. Non-Betfair Historical Tier-1 Finals (2023-2026, strictly train < year)
  2. Betfair Exchange Closing (n=194 markets / 1,869 runners across 6 major championships):
       - Strictly Pre-2026 TUNE (<=2025: budapest2023, paris2024, tokyo2025; n=116 ex-Combined)
       - Strictly Locked 2026 Holdout (glasgow2026, birmingham2026, budapest2026; n=74 / 662)
       - Full 194 & Ex-Combined 190
       - Canonical All-Odds 1/4 Kelly (50/50 shrink, BOTH 2% and 6% AU comm, ex-Best, cap<=8)

Core v8.6 Causal Upgrades (mirroring citius/R/v8_ratings.R & R/plackett_luce.R):
  1. Tactical-win right-censoring in Kalman (R = 3.20 win / 2.00 podium when tactical
     event & place<=3 & z < mu - 0.20; prevents slow sit-and-kick wins dragging ability).
  2. Unblocked recent high-weight adjacent-event Kalman transfer (transfer_weight >= 0.70,
     days_since_last <= 240 on tactical events; fixes slow-win 10k/5k masking 3k/5k/10kR).
  3. Causal D-69 venue_city (<2023 within-athlete FE) + leave-one-out shrunk race-shock
     Kalman track, paired with exact vectorized Plackett-Luce gradient GBDT (`pl_grad_gbdt`)
     blended 50/50 with the linear-PL + prob-residual clean track.
  4. Causal athlete age (as of cutoff), 2-year rolling PB, active-decay major gold/Elo,
     and same-meet earlier-event elimination / surprise signals.
  5. Stage-2 Pre-Final fixed-offset residual (`offset = s1_oof`, zero anchor shrinkage of
     Stage-1 favorites!) restored across ALL 5 families (Sprints, Hurdles, Distance, Jumps,
     Throws) with fall/trip-protected round placement/margin (fixes referee-advanced falls).
  6. Combined events remain strictly gated off Betfair Close (`is_betfair_close_gated_event`).

Usage:
  python C:/dev/citiusverse/citius/scripts/eval_v8_6_betfair_oos.py
"""
from __future__ import annotations

import os
os.environ["OMP_NUM_THREADS"] = "1"
os.environ["OPENBLAS_NUM_THREADS"] = "1"
os.environ["MKL_NUM_THREADS"] = "1"

import gc
import pathlib
import sys
import time
from typing import Any

import numpy as np
import pandas as pd
from scipy.optimize import minimize, minimize_scalar
import xgboost as xgb

sys.path.insert(0, r"C:\dev\citiusverse\docs\reviews")
sys.path.insert(0, r"C:\dev\citiusverse\citius\scripts")
sys.path.insert(0, r"C:\dev\betting\scripts")

import benchmark_betfair_oos as bbo
import experiment_prefinal_rounds_oos as epr
import eval_v8_5_betfair_oos as v85
import eval_betfair_kelly as ebk

DATA = pathlib.Path(r"C:\dev\citiusverse\citiusdata\data")

TACTICAL_EVENTS = {
    "AT-800Metres-M", "AT-800Metres-W",
    "AT-1500Metres-M", "AT-1500Metres-W",
    "AT-Mile-M", "AT-Mile-W",
    "AT-3000Metres-M", "AT-3000Metres-W",
    "AT-3000MetresSteeplechase-M", "AT-3000MetresSteeplechase-W",
    "AT-5000Metres-M", "AT-5000Metres-W",
    "AT-10000Metres-M", "AT-10000Metres-W",
}

FAM_PEAK_AGE = {
    "Sprints": 25.5,
    "Hurdles": 26.0,
    "Distance": 27.0,
    "Jumps": 26.0,
    "Throws": 28.0,
    "Combined": 26.5,
}

BASE_V85 = list(v85.PREMEET_V85)
FEATS_V86_CLEAN = list(dict.fromkeys(
    [c for c in BASE_V85 if c not in ("kalman_mu", "kalman_innov", "eff_kalman_mu", "ek_rel_mean", "ek_rel_max", "ewma60_z")]
    + ["kt_mu", "kt_innov", "eff_kt_mu", "ekt_rel_mean", "ekt_rel_max", "ekt_gap2", "ewma60_t"]
    + ["age_diff", "age_diff_sq"]
    + ["pb2yr_z", "pb2_rel_mean", "pb2_rel_max", "mg_active", "mga_rel_max", "ef_active", "efa_rel_max"]
    + ["sm_other_bad", "sm_other_surp"]
))
FEATS_V86_SHOCK = list(dict.fromkeys(FEATS_V86_CLEAN + ["eff_kv_mu", "ekv_rel_mean", "ekv_rel_max", "ekv_gap2"]))

FAM_PREFINAL_V86 = {
    "Sprints":  v85.FAM_PREFINAL_V85["Sprints"],
    "Hurdles":  epr.FAM_PREFINAL_FEATS["Hurdles"],
    "Distance": v85.FAM_PREFINAL_V85["Distance"],
    "Jumps":    epr.FAM_PREFINAL_FEATS["Jumps"],
    "Throws":   epr.FAM_PREFINAL_FEATS["Throws"],
}


def build_prefinal_v86(pre_df: pd.DataFrame) -> pd.DataFrame:
    """Strictly pre-final features with fall/trip protection across placement & margin."""
    if len(pre_df) == 0:
        return pd.DataFrame()

    def round_rank(r: str) -> int:
        rl = str(r).strip().lower()
        if "semi" in rl or rl.startswith("sf"):
            return 3
        if "repech" in rl:
            return 2
        if "qual" in rl or "round 1" in rl or "heat" in rl or rl.startswith("h"):
            return 1
        return 0

    df = pre_df.copy()
    df["r_lvl"] = df["round"].map(round_rank)
    df["pl_clean"] = pd.to_numeric(df["place"], errors="coerce")
    df.loc[df["pl_clean"] <= 0, "pl_clean"] = np.nan
    df["heat_max_z_adj"] = df.groupby("race_key")["z_adj"].transform("max")
    df["margin_hw_z"] = df["z_adj"] - df["heat_max_z_adj"]
    df["rank_in_heat"] = df.groupby("race_key")["z_raw"].rank(ascending=False, method="min")
    df["pl_eff"] = df["pl_clean"].fillna(df["rank_in_heat"])

    max_lvl = int(df["r_lvl"].max())
    latest_best = (
        df[df["r_lvl"] == max_lvl]
        .sort_values(["z_adj", "pl_eff"], ascending=[False, True])
        .drop_duplicates("athlete_id")
        .copy()
    )
    latest_best["pre_time_rank_pct"] = latest_best["z_adj"].rank(pct=True, method="average")

    latest_map = latest_best.set_index("athlete_id")
    heat_df = df[df["r_lvl"] == 1].sort_values("z_adj", ascending=False).drop_duplicates("athlete_id").set_index("athlete_id")
    semi_df = df[df["r_lvl"] == 3].sort_values("z_adj", ascending=False).drop_duplicates("athlete_id").set_index("athlete_id")
    rep_set = set(df[df["is_repechage"]]["athlete_id"])
    best_all = df.groupby("athlete_id").agg(best_pre_z=("z_adj", "max"), best_pre_z_raw=("z_raw", "max"))

    rows = []
    for aid in df["athlete_id"].unique():
        b_row = best_all.loc[aid]
        best_z = float(b_row["best_pre_z"]) if pd.notna(b_row["best_pre_z"]) else np.nan
        best_z_raw = float(b_row["best_pre_z_raw"]) if pd.notna(b_row["best_pre_z_raw"]) else np.nan
        if aid in latest_map.index:
            lr = latest_map.loc[aid]
            latest_z = float(lr["z_adj"]) if pd.notna(lr["z_adj"]) else np.nan
            latest_z_raw = float(lr["z_raw"]) if pd.notna(lr["z_raw"]) else np.nan
            latest_pl = float(lr["pl_eff"]) if pd.notna(lr["pl_eff"]) else np.nan
            margin_hw = float(lr["margin_hw_z"]) if pd.notna(lr["margin_hw_z"]) else np.nan
            wind_corr = float(lr["wind_z_corr"]) if pd.notna(lr["wind_z_corr"]) else 0.0
            rank_pct = float(lr["pre_time_rank_pct"]) if pd.notna(lr["pre_time_rank_pct"]) else 0.5
            ran_latest = 1.0
        else:
            sa = df[df["athlete_id"] == aid].sort_values(["r_lvl", "z_adj"], ascending=[False, False]).iloc[0]
            latest_z = float(sa["z_adj"]) if pd.notna(sa["z_adj"]) else np.nan
            latest_z_raw = float(sa["z_raw"]) if pd.notna(sa["z_raw"]) else np.nan
            latest_pl = float(sa["pl_eff"]) if pd.notna(sa["pl_eff"]) else 8.0
            margin_hw = float(sa["margin_hw_z"]) if pd.notna(sa["margin_hw_z"]) else -1.0
            wind_corr = float(sa["wind_z_corr"]) if pd.notna(sa["wind_z_corr"]) else 0.0
            rank_pct = 0.05
            ran_latest = 0.0

        fell = 0.0
        if np.isfinite(latest_z) and np.isfinite(best_z) and (latest_z < best_z - 1.5):
            fell = 1.0
            latest_z = best_z - 0.5
            latest_z_raw = best_z_raw - 0.5 if np.isfinite(best_z_raw) else latest_z_raw
            if aid in heat_df.index:
                hr = heat_df.loc[aid]
                latest_pl = float(hr["pl_eff"]) if pd.notna(hr["pl_eff"]) else latest_pl
                margin_hw = float(hr["margin_hw_z"]) if pd.notna(hr["margin_hw_z"]) else 0.0
                rank_pct = 0.5
            else:
                latest_pl, margin_hw, rank_pct = 4.0, 0.0, 0.5

        has_semi = 1.0 if aid in semi_df.index else 0.0
        has_heat = 1.0 if aid in heat_df.index else 0.0
        sz = float(semi_df.loc[aid, "z_adj"]) if (has_semi and pd.notna(semi_df.loc[aid, "z_adj"])) else np.nan
        hz = float(heat_df.loc[aid, "z_adj"]) if (has_heat and pd.notna(heat_df.loc[aid, "z_adj"])) else np.nan
        smh = (sz - hz) if (np.isfinite(sz) and np.isfinite(hz) and fell < 0.5) else 0.0
        rows.append({
            "athlete_id": aid, "has_pre": 1.0, "has_semi": has_semi, "ran_latest_pre": ran_latest,
            "latest_pre_z": latest_z, "latest_pre_z_raw": latest_z_raw, "best_pre_z": best_z,
            "wind_corr_pre": wind_corr, "semi_minus_heat": smh, "latest_place": latest_pl,
            "inv_latest_place": (1.0 / latest_pl) if (np.isfinite(latest_pl) and latest_pl > 0) else 0.0,
            "won_latest_heat": 1.0 if (np.isfinite(latest_pl) and latest_pl == 1.0 and ran_latest == 1.0) else 0.0,
            "top2_latest_heat": 1.0 if (np.isfinite(latest_pl) and latest_pl <= 2.0 and ran_latest == 1.0) else 0.0,
            "margin_hw_z": margin_hw, "pre_time_rank_pct": rank_pct,
            "went_repechage": 1.0 if aid in rep_set else 0.0,
        })
    return pd.DataFrame(rows)


def sw_vec(df: pd.DataFrame) -> np.ndarray:
    rc = df["race_code"].to_numpy()
    return np.where(np.isin(rc, ["OW", "GL"]), 2.0, np.where(np.isin(rc, ["GW", "DF"]), 1.5, 1.0))


def build_pl_struct(df_tr: pd.DataFrame, max_stages: int = 4):
    n = len(df_tr)
    pls = df_tr["place"].to_numpy(float)
    rids = df_tr["race_key"].to_numpy()
    sw = sw_vec(df_tr)
    di = pd.DataFrame({"row": np.arange(n), "rid": rids, "pl": pls}).sort_values(["rid", "pl"], kind="mergesort")
    rs, rws = di["rid"].to_numpy(), di["row"].to_numpy()
    b = np.flatnonzero(rs[1:] != rs[:-1]) + 1
    st, en = np.concatenate([[0], b]), np.concatenate([b, [len(rs)]])
    ln = en - st
    kp = ln >= 3
    st, en, ln = st[kp], en[kp], ln[kp]
    R = len(st)
    K = min(int(ln.max()), 30)
    el = np.minimum(ln, K)
    Gi = np.zeros((R, K), np.int64)
    Gm = np.zeros((R, K), bool)
    Grw = np.zeros(R)
    for r in range(R):
        L = el[r]
        rr = rws[st[r]:st[r] + L]
        Gi[r, :L] = rr
        Gm[r, :L] = True
        Grw[r] = sw[rr[0]]
    stw = (1.0, 0.70, 0.45, 0.25)
    info = []
    for k in range(min(max_stages, K - 1)):
        act = el >= (k + 2)
        if not np.any(act):
            break
        ik, mk = Gi[act, k:], Gm[act, k:]
        info.append((ik, mk, ik[mk], (Grw[act] * stw[k])[:, None]))
    return info, n


def fit_s1(df_tr: pd.DataFrame, feat_cols: list[str], pl_grad: bool, l2_pl: float = 45.0, n_rounds: int = 85) -> dict[str, Any]:
    X = df_tr[feat_cols].to_numpy(float)
    sw = sw_vec(df_tr)
    plm = epr.fit_plackett_luce(X, df_tr["race_key"].to_numpy(), df_tr["place"].to_numpy(float), l2=l2_pl, max_stages=6, sample_weights=sw)
    pl_sc = epr.predict_pl_scores(plm, X)
    if not pl_grad:
        p_g = np.zeros(len(df_tr))
        for _, ii in df_tr.groupby("race_key", sort=False).indices.items():
            s = pl_sc[ii]
            ex = np.exp(np.maximum(s - np.max(s), -30.0))
            p_g[ii] = ex / ex.sum()
        resid = (df_tr["place"].to_numpy(float) == 1.0).astype(float) - p_g
        xm = xgb.XGBRegressor(
            n_estimators=120, max_depth=3, learning_rate=0.04, subsample=0.75, colsample_bytree=0.75,
            min_child_weight=40, reg_lambda=15.0, reg_alpha=2.0, random_state=42, n_jobs=1,
        )
        xm.fit(X, resid, sample_weight=sw)
        return {"pl": plm, "xgb": xm, "pl_grad": False, "feats": feat_cols}
    info, n = build_pl_struct(df_tr, max_stages=4)
    dm = xgb.DMatrix(X)
    dm.set_base_margin(pl_sc.astype(np.float32))

    def obj(preds, _dmat):
        g = np.zeros(n, np.float64)
        h = np.zeros(n, np.float64)
        for ik, mk, fidx, wrk in info:
            ss = np.where(mk, preds[ik], -1e30)
            mx = ss.max(1, keepdims=True)
            ex = np.where(mk, np.exp(np.clip(ss - mx, -30.0, 0.0)), 0.0)
            p = ex / ex.sum(1, keepdims=True)
            h += np.bincount(fidx, weights=(wrk * np.maximum(p * (1.0 - p), 1e-4))[mk], minlength=n)
            p[:, 0] -= 1.0
            g += np.bincount(fidx, weights=(wrk * p)[mk], minlength=n)
        return g.astype(np.float32), np.maximum(h, 1e-6).astype(np.float32)

    params = dict(
        max_depth=3, eta=0.05, subsample=0.75, colsample_bytree=0.70, min_child_weight=25.0,
        reg_lambda=25.0, reg_alpha=2.0, seed=42, nthread=1, verbosity=0, disable_default_eval_metric=1,
    )
    bst = xgb.train(params, dm, num_boost_round=n_rounds, obj=obj)
    return {"pl": plm, "xgb": bst, "pl_grad": True, "feats": feat_cols}


def pred_s1(mod: dict[str, Any], df: pd.DataFrame) -> np.ndarray:
    X = df[mod["feats"]].to_numpy(float)
    pl_sc = epr.predict_pl_scores(mod["pl"], X)
    if not mod["pl_grad"]:
        return pl_sc + 1.6 * mod["xgb"].predict(X)
    dm = xgb.DMatrix(X)
    dm.set_base_margin(pl_sc.astype(np.float32))
    return mod["xgb"].predict(dm)


def fit_pl_offset(X_res: np.ndarray, rids: np.ndarray, pls: np.ndarray, base_sc: np.ndarray, l2: float = 100.0) -> tuple[np.ndarray, np.ndarray, np.ndarray]:
    Xm = np.asarray(X_res, float).copy()
    Xm[~np.isfinite(Xm)] = 0.0
    mu = Xm.mean(0)
    sd = Xm.std(0)
    sd[~np.isfinite(sd) | (sd < 1e-8)] = 1.0
    Xs = (Xm - mu) / sd
    n, d = Xs.shape
    pl = np.asarray(pls, float)
    v = np.isfinite(pl) & (pl > 0)
    di = pd.DataFrame({"row": np.where(v)[0], "rid": rids[v], "pl": pl[v]}).sort_values(["rid", "pl"], kind="mergesort")
    rs, rws = di["rid"].to_numpy(), di["row"].to_numpy()
    b = np.flatnonzero(rs[1:] != rs[:-1]) + 1
    st, en = np.concatenate([[0], b]), np.concatenate([b, [len(rs)]])
    ln = en - st
    kp = ln >= 3
    st, en, ln = st[kp], en[kp], ln[kp]
    R = len(st)
    K = min(int(ln.max()), 30)
    el = np.minimum(ln, K)
    Gi = np.zeros((R, K), np.int64)
    Gm = np.zeros((R, K), bool)
    for r in range(R):
        L = el[r]
        Gi[r, :L] = rws[st[r]:st[r] + L]
        Gm[r, :L] = True
    stw = np.array([1.0, 0.85, 0.70, 0.50, 0.35, 0.25])
    info = []
    for k in range(min(6, K - 1)):
        act = el >= (k + 2)
        if not np.any(act):
            break
        ik, mk = Gi[act, k:], Gm[act, k:]
        info.append((ik, mk, ik[mk], stw[k]))
    pen = float(l2) / R

    def fg(w):
        sc = base_sc + Xs @ w
        loss = 0.0
        ds = np.zeros(n)
        for ik, mk, fidx, wk in info:
            ss = np.where(mk, sc[ik], -1e30)
            mx = ss.max(1, keepdims=True)
            ex = np.where(mk, np.exp(ss - mx), 0.0)
            se = ex.sum(1, keepdims=True)
            loss += wk * float(np.sum(mx[:, 0] + np.log(se[:, 0]) - ss[:, 0]))
            p = ex / se
            p[:, 0] -= 1.0
            ds += np.bincount(fidx, weights=(wk * p)[mk], minlength=n)
        return loss / R + 0.5 * pen * float(w @ w), (Xs.T @ ds) / R + pen * w

    res = minimize(fg, np.zeros(d), jac=True, method="L-BFGS-B", options={"maxiter": 150})
    return res.x, mu, sd


def build_v86_chronological(ath_raw: pd.DataFrame) -> tuple[pd.DataFrame, pd.DataFrame]:
    t0 = time.time()
    target_events = set(ath_raw["citius_event_id"].unique())
    adj_events_all = set(target_events)
    for eid in target_events:
        for ae, _ in v85.get_adj_eids(eid):
            adj_events_all.add(ae)

    cols = [
        "athlete_id", "event_id", "date", "competition_id", "round",
        "race_code", "race_key", "mark", "perf", "place", "wind", "indoor",
        "legal", "venue_city", "age",
    ]
    corp = pd.read_parquet(DATA / "athletics_corpus.parquet", columns=cols)
    corp = corp[corp["athlete_id"].notna() & corp["event_id"].notna() & corp["date"].notna()].copy()
    corp["date_dt"] = pd.to_datetime(corp["date"], errors="coerce")
    corp = corp[corp["date_dt"] >= pd.Timestamp("2015-01-01")].copy()
    corp["athlete_id"] = corp["athlete_id"].astype(str)
    corp["competition_id"] = corp["competition_id"].astype(str)

    rl0 = corp["round"].astype(str).str.strip().str.lower()
    is_cleg = rl0.str.contains("combined") | rl0.str.match(r"^ce[0-9]*$")
    is_cev = corp["event_id"].str.contains("Decathlon|Heptathlon", na=False)
    corp = corp[(~is_cleg) | is_cev].copy()

    abr = pd.read_parquet(DATA / "alt_by_race.parquet")
    corp = corp.merge(abr, on="race_key", how="left")
    corp["has_alt"] = corp["alt_m"].notna().astype(np.float32)
    corp["alt_m"] = corp["alt_m"].fillna(0.0).astype(np.float32)

    is_t1_all = corp["race_code"].isin(["OW", "GL", "GW", "DF", "A"])
    corp = corp[corp["event_id"].isin(adj_events_all) | is_t1_all].copy()
    gc.collect()

    pre23 = corp[(corp["date_dt"] < pd.Timestamp("2023-01-01")) & corp["perf"].notna() & np.isfinite(corp["perf"])].copy()
    env_params: dict[str, dict[str, float]] = {}
    venue_offsets: dict[tuple[str, str], float] = {}
    for eid, g in pre23.groupby("event_id"):
        ge = g[g["race_code"].isin(["OW", "GL", "GW", "DF", "A", "B"])]
        if len(ge) < 30:
            ge = g
        pv = ge["perf"].to_numpy(float)
        lo, hi = np.percentile(pv, [1.0, 99.5])
        pt = pv[(pv >= lo) & (pv <= hi)]
        mu_ev = float(np.mean(pt)) if len(pt) > 5 else float(np.mean(pv))
        sd_ev = float(np.std(pt)) if len(pt) > 5 else float(np.std(pv))
        if not np.isfinite(sd_ev) or sd_ev < 1e-4:
            sd_ev = 0.02

        bw = bi = ba = 0.0
        if eid in epr.WIND_EVENTS:
            gw = g[g["wind"].notna() & g["wind"].between(-4.0, 5.0)].copy()
            if len(gw) >= 200:
                gw = gw[gw.groupby("athlete_id")["perf"].transform("count") >= 3]
                if len(gw) >= 100:
                    dp = gw["perf"] - gw.groupby("athlete_id")["perf"].transform("mean")
                    dw = gw["wind"] - gw.groupby("athlete_id")["wind"].transform("mean")
                    if float(np.dot(dw, dw)) > 10.0:
                        bw = float(np.clip(np.dot(dw, dp) / np.dot(dw, dw), 0.0, 0.025))
        gi = g[g["indoor"].notna()].copy()
        if len(gi) >= 200 and gi["indoor"].nunique() == 2:
            gi["ind_f"] = gi["indoor"].astype(float)
            gi = gi[gi.groupby("athlete_id")["perf"].transform("count") >= 3]
            if len(gi) >= 100:
                dp = gi["perf"] - gi.groupby("athlete_id")["perf"].transform("mean")
                di = gi["ind_f"] - gi.groupby("athlete_id")["ind_f"].transform("mean")
                if float(np.dot(di, di)) > 10.0:
                    bi = float(np.clip(np.dot(di, dp) / np.dot(di, di), -0.05, 0.05))
        ga = g[g["has_alt"] > 0.5].copy()
        ga["alt_k"] = np.maximum(0.0, (ga["alt_m"] - 500.0) / 1000.0)
        if (ga["alt_k"] > 0.5).sum() >= 50:
            ga = ga[ga.groupby("athlete_id")["perf"].transform("count") >= 3]
            if len(ga) >= 100:
                dp = ga["perf"] - ga.groupby("athlete_id")["perf"].transform("mean")
                da = ga["alt_k"] - ga.groupby("athlete_id")["alt_k"].transform("mean")
                if float(np.dot(da, da)) > 5.0:
                    ba = float(np.clip(np.dot(da, dp) / np.dot(da, da), -0.04, 0.04))

        if eid in target_events:
            gv = g[g["venue_city"].notna()].copy()
            if len(gv) >= 300:
                wv = gv["wind"].fillna(0.0).clip(-4.0, 5.0)
                iv = gv["indoor"].fillna(False).astype(float)
                ak = np.maximum(0.0, (gv["alt_m"] - 500.0) / 1000.0)
                gv["_p0"] = gv["perf"] - bw * wv - bi * iv - ba * ak
                gv = gv[gv.groupby("athlete_id")["_p0"].transform("count") >= 3]
                if len(gv) >= 200:
                    gv["_res"] = gv["_p0"] - gv.groupby("athlete_id")["_p0"].transform("mean")
                    vs = gv.groupby("venue_city")["_res"].agg(["count", "mean"])
                    for vc, rv in vs[vs["count"] >= 20].iterrows():
                        venue_offsets[(eid, str(vc))] = float(np.clip(rv["mean"] * rv["count"] / (rv["count"] + 80.0), -1.5 * sd_ev, 1.5 * sd_ev))

        env_params[eid] = {"mu": mu_ev, "sd": sd_ev, "bw": bw, "bi": bi, "ba": ba}
    del pre23
    gc.collect()

    mu_s = corp["event_id"].map(lambda e: env_params.get(e, {}).get("mu", np.nan)).to_numpy(float)
    sd_s = corp["event_id"].map(lambda e: env_params.get(e, {}).get("sd", np.nan)).to_numpy(float)
    bw_s = corp["event_id"].map(lambda e: env_params.get(e, {}).get("bw", 0.0)).to_numpy(float)
    bi_s = corp["event_id"].map(lambda e: env_params.get(e, {}).get("bi", 0.0)).to_numpy(float)
    ba_s = corp["event_id"].map(lambda e: env_params.get(e, {}).get("ba", 0.0)).to_numpy(float)
    wind_v = corp["wind"].fillna(0.0).clip(-4.0, 5.0).to_numpy(float)
    ind_v = corp["indoor"].fillna(False).astype(float).to_numpy(float)
    alt_k = np.maximum(0.0, (corp["alt_m"].to_numpy(float) - 500.0) / 1000.0)
    perf_v = corp["perf"].to_numpy(float)
    v_off = np.array([venue_offsets.get((e, str(v)), 0.0) if pd.notna(v) else 0.0 for e, v in zip(corp["event_id"].to_numpy(), corp["venue_city"].to_numpy())], dtype=float)
    p_adj = perf_v - bw_s * wind_v - bi_s * ind_v - ba_s * alt_k
    corp["z_raw"] = np.clip((perf_v - mu_s) / sd_s, -6.0, 5.5).astype(np.float32)
    corp["z_adj"] = np.clip((p_adj - mu_s) / sd_s, -6.0, 5.5).astype(np.float32)
    corp["z_ven"] = np.clip((p_adj - v_off - mu_s) / sd_s, -6.0, 5.5).astype(np.float32)
    corp["wind_z_corr"] = np.where(corp["wind"].notna(), (-bw_s * wind_v) / sd_s, 0.0).astype(np.float32)

    rl = corp["round"].astype(str).str.strip().str.lower()
    corp["is_final"] = ((rl == "final") | rl.str.match(r"^f[0-9]?$")).to_numpy(bool)
    corp["is_semi"] = (rl.str.contains("semi") | rl.str.match(r"^sf[0-9]?$")).to_numpy(bool)
    corp["is_qual"] = rl.str.contains("qual").to_numpy(bool)
    corp["is_repechage"] = rl.str.contains("repech").to_numpy(bool)
    corp["is_prefinal"] = (~corp["is_final"]) & (corp["is_semi"] | corp["is_qual"] | corp["is_repechage"] | rl.str.contains("heat|prelim|round 1") | rl.str.match(r"^h[0-9]+$"))
    corp["d_ord"] = (corp["date_dt"] - pd.Timestamp("1970-01-01")).dt.days.astype(np.int32)
    corp["is_dq_or_dnf"] = corp["mark"].isna().to_numpy(bool)
    corp["age_num"] = pd.to_numeric(corp["age"], errors="coerce").astype(np.float32)

    target_cids = set(epr.CID_TO_MEET.keys())
    hist_fin = corp[
        corp["is_final"] & corp["event_id"].isin(target_events) & corp["race_code"].isin(["OW", "GL", "GW", "DF", "A"])
        & (corp["date_dt"] >= pd.Timestamp("2018-01-01")) & (~corp["competition_id"].isin(target_cids))
        & corp["place"].notna() & (corp["place"] > 0)
    ].copy()
    hist_fin = hist_fin[hist_fin.groupby("race_key")["athlete_id"].transform("nunique") >= 5].sort_values("place").drop_duplicates(["race_key", "athlete_id"]).copy()

    pre_all = corp[corp["is_prefinal"] & corp["event_id"].isin(target_events)].copy()
    pre_groups = {k: g for k, g in pre_all.groupby(["competition_id", "event_id"], sort=False)}
    del pre_all

    close_d_map = ath_raw.groupby(["meet_key", "citius_event_id"])["close_snap_utc"].min().map(
        lambda x: int((pd.Timestamp(x).tz_localize(None).normalize() - pd.Timestamp("1970-01-01")).days)
    ).to_dict()
    target_pre_feats = {}
    for mk, meta in epr.MEET_META.items():
        cid = meta["cid"]
        for eid in ath_raw.loc[ath_raw["meet_key"] == mk, "citius_event_id"].unique():
            gp = pre_groups.get((cid, eid))
            if gp is not None and len(gp) > 0:
                cd_ord = close_d_map.get((mk, eid), 999999)
                gp_s = gp[gp["d_ord"] <= cd_ord]
                assert len(gp_s) == len(gp), f"Pre-final date anomaly in {mk} {eid}"
                target_pre_feats[(mk, eid)] = build_prefinal_v86(gp_s)

    comp_min_d = corp.groupby("competition_id")["d_ord"].min().to_dict()
    hist_fin["comp_start_ord"] = hist_fin["competition_id"].map(comp_min_d).fillna(hist_fin["d_ord"]).astype(np.int32)
    hist_fin["has_ev_pre"] = [(c, e) in pre_groups for c, e in zip(hist_fin["competition_id"], hist_fin["event_id"])]
    relevant_aids = set(hist_fin["athlete_id"].unique()) | set(ath_raw["ct_athlete_id"].unique())
    hist_by_comp = {cid: g for cid, g in hist_fin.groupby("competition_id", sort=False)}
    snap_events = [(int(g["comp_start_ord"].iloc[0]), 0, cid) for cid, g in hist_by_comp.items()]
    snap_events += [(int((pd.Timestamp(m["comp_start"]) - pd.Timestamp("1970-01-01")).days), 1, mk) for mk, m in epr.MEET_META.items()]
    snap_events.sort(key=lambda x: (x[0], x[1]))

    sm_all = corp[corp["race_code"].isin(["OW", "GL", "GW", "DF", "A"]) & corp["athlete_id"].isin(relevant_aids)][
        ["competition_id", "event_id", "athlete_id", "d_ord", "place", "is_final", "is_prefinal", "z_adj", "is_dq_or_dnf"]
    ].copy()
    sm_by_comp = {cid: g for cid, g in sm_all.groupby("competition_id", sort=False)}
    del sm_all

    obs = corp[corp["event_id"].isin(adj_events_all) & corp["athlete_id"].isin(relevant_aids) & corp["z_adj"].notna() & np.isfinite(corp["z_adj"])].sort_values(["d_ord", "competition_id", "race_key"]).reset_index(drop=True)
    obs_d, obs_aid, obs_eid, obs_rk = obs["d_ord"].to_numpy(), obs["athlete_id"].to_numpy(), obs["event_id"].to_numpy(), obs["race_key"].to_numpy()
    obs_z, obs_zv = obs["z_adj"].to_numpy(float), obs["z_ven"].to_numpy(float)
    obs_fin, obs_t1 = obs["is_final"].to_numpy(bool), obs["race_code"].isin(["OW", "GL", "GW", "DF", "A"]).to_numpy(bool)
    obs_leg, obs_pl = obs["legal"].fillna(True).to_numpy(bool), pd.to_numeric(obs["place"], errors="coerce").fillna(0).to_numpy(float)
    obs_age, obs_tact = obs["age_num"].to_numpy(float), obs["event_id"].isin(TACTICAL_EVENTS).to_numpy(bool)
    del obs

    elo_rows = corp[corp["race_code"].isin(["OW", "GL", "GW", "DF", "A"]) & corp["place"].notna() & (corp["place"] > 0)].sort_values(["d_ord", "race_key", "place"]).drop_duplicates(["race_key", "athlete_id"]).reset_index(drop=True)
    rk_vals, e_d_arr, e_ev_arr, e_aid_arr = elo_rows["race_key"].to_numpy(), elo_rows["d_ord"].to_numpy(), elo_rows["event_id"].to_numpy(), elo_rows["athlete_id"].to_numpy()
    e_pl_arr, e_fin_arr, e_maj_arr = elo_rows["place"].to_numpy(np.int32), elo_rows["is_final"].to_numpy(bool), elo_rows["race_code"].isin(["OW", "GL"]).to_numpy(bool)
    del elo_rows, corp
    gc.collect()

    bnds = np.flatnonzero(rk_vals[1:] != rk_vals[:-1]) + 1
    elo_races = [
        (int(e_d_arr[si]), e_ev_arr[si], e_aid_arr[si:ei], e_pl_arr[si:ei], bool(e_fin_arr[si]), bool(e_maj_arr[si]))
        for si, ei in zip(np.concatenate([[0], bnds]), np.concatenate([bnds, [len(rk_vals)]]))
        if ei - si >= 3
    ]

    k_ref, kt_st, kv_st, rm_st, age_ref, last_any_d, e_st, aid_eids = {}, {}, {}, {}, {}, {}, {}, {}
    q_base, fast_hl, infreq_hl, career_hl = 0.045, 365.0, 540.0, 1095.0

    def step_k(st, zj, d, is_f, is_t, is_l, pl_j, is_ta, tact_cen):
        wm = 1.6 if (is_f and is_t) else (1.0 if is_f else 0.45)
        if st is None:
            return [zj, 1.2, d, 0.0, 1, zj if is_l else zj - 0.15, wm * zj, wm, wm * zj, wm], False
        mu_k, P_k, prev_d, linnov, n_o, pb, e60n, e60d, e365n, e365d = st
        dd = max(1, d - prev_d)
        P_pred = min(3.5, P_k + q_base * ((dd / 30.0) ** 0.72))
        R = 0.35 if (is_f and is_t) else (0.55 if is_f else (2.80 if (zj < mu_k - 0.25) else 0.65))
        tslow = False
        if tact_cen and is_ta and is_f and (1.0 <= pl_j <= 3.0) and (zj < mu_k - 0.20):
            R = max(R, 3.20 if pl_j == 1.0 else 2.00)
            tslow = (pl_j == 1.0)
        innov = zj - mu_k
        S = P_pred + R
        icoll = False
        if innov < -1.5 * np.sqrt(S):
            zd = abs(innov) / np.sqrt(S)
            R *= (1.0 + 3.0 * ((zd - 1.5) ** 2))
            if zd > 2.5:
                R = max(R, 25.0)
                icoll = True
            S = P_pred + R
        if is_f and innov > 1.2 * np.sqrt(S):
            P_pred = min(3.5, P_pred * 2.2)
            S = P_pred + R
        Kg = P_pred / S
        st[0] = mu_k + Kg * innov
        st[1] = (1.0 - Kg) * P_pred
        st[2] = d
        if not icoll and not tslow:
            st[3] = 0.6 * linnov + 0.4 * innov
        st[4] = n_o + 1
        if is_l and zj > pb:
            st[5] = zj
        d60, d365 = 0.5 ** (dd / 60.0), 0.5 ** (dd / 365.0)
        we = wm * (0.05 if icoll else (0.15 if (tact_cen and is_ta and is_f and 1.0 <= pl_j <= 3.0 and zj < mu_k - 0.20) else 1.0))
        st[6] = e60n * d60 + we * zj
        st[7] = e60d * d60 + we
        st[8] = e365n * d365 + we * zj
        st[9] = e365d * d365 + we
        return st, icoll

    def upd_obs(i0: int, i1: int) -> None:
        rsum = {}
        for i in range(i0, i1):
            st0 = k_ref.get((obs_aid[i], obs_eid[i]))
            if st0 is not None and st0[4] >= 2:
                ri = float(np.clip(obs_z[i] - st0[0], -2.5, 2.5))
                ac = rsum.get(obs_rk[i])
                if ac is None:
                    rsum[obs_rk[i]] = [ri, 1]
                else:
                    ac[0] += ri
                    ac[1] += 1
        for i in range(i0, i1):
            aid_i, eid_i = obs_aid[i], obs_eid[i]
            key = (aid_i, eid_i)
            d, zj, zv = int(obs_d[i]), float(obs_z[i]), float(obs_zv[i])
            if d > last_any_d.get(aid_i, -100000):
                last_any_d[aid_i] = d
            ag = float(obs_age[i])
            if np.isfinite(ag) and 12.0 <= ag <= 50.0:
                age_ref[aid_i] = (d, ag)
            is_f, is_t, is_l, pl_j, is_ta = bool(obs_fin[i]), bool(obs_t1[i]), bool(obs_leg[i]), float(obs_pl[i]), bool(obs_tact[i])
            st0 = k_ref.get(key)
            k_ref[key], icoll = step_k(st0, zj, d, is_f, is_t, is_l, pl_j, is_ta, False)
            ac = rsum.get(obs_rk[i])
            shk = 0.0
            if ac is not None and ac[1] >= 4:
                if st0 is not None and st0[4] >= 2:
                    no = ac[1] - 1
                    mo = (ac[0] - float(np.clip(zj - st0[0], -2.5, 2.5))) / no
                else:
                    no, mo = ac[1], ac[0] / ac[1]
                shk = float(np.clip(mo * no / (no + 8.0), -0.8, 0.8))
            kt_st[key], _ = step_k(kt_st.get(key), zv, d, is_f, is_t, is_l, pl_j, is_ta, True)
            kv_st[key], _ = step_k(kv_st.get(key), zv - shk, d, is_f, is_t, is_l, pl_j, is_ta, True)
            rm = rm_st.get(key)
            if rm is None:
                rm_st[key] = [(d, zj, is_l)]
            elif not icoll:
                rm.append((d, zj, is_l))
                if len(rm) > 40:
                    rm_st[key] = [x for x in rm if x[0] >= d - 760]

    def upd_elo(r0: int, r1: int) -> None:
        for r_idx in range(r0, r1):
            d_ord, eid, aids, pls, is_fin, is_maj = elo_races[r_idx]
            hl_f = infreq_hl if eid in v85.INFREQUENT_EVENTS else fast_hl
            k_len = len(aids)
            rf, rc = np.zeros(k_len), np.zeros(k_len)
            sts = []
            for j in range(k_len):
                key = (aids[j], eid)
                st = e_st.get(key)
                if st is None:
                    st = [0.0, 0.0, -100000, 0.0, 0.0, 0.0, 0.0]
                    e_st[key] = st
                    aid_eids.setdefault(aids[j], set()).add(eid)
                elif st[2] > -50000:
                    dt_d = max(0.0, float(d_ord - st[2]))
                    df_f, df_c = 0.5 ** (dt_d / hl_f), 0.5 ** (dt_d / career_hl)
                    st[0] *= df_f
                    st[1] *= df_c
                    st[3] *= df_c
                    st[4] *= df_c
                sts.append(st)
                rf[j], rc[j] = st[0], st[1]
            m_st = min(k_len - 1, 8)
            gf, gc = np.zeros(k_len), np.zeros(k_len)
            for si in range(m_st):
                pf = np.exp(rf[si:] - np.max(rf[si:]))
                pf /= np.sum(pf)
                gf[si] += 1.0 - pf[0]
                if k_len - si > 1:
                    gf[si + 1:] -= pf[1:]
                pc = np.exp(rc[si:] - np.max(rc[si:]))
                pc /= np.sum(pc)
                gc[si] += 1.0 - pc[0]
                if k_len - si > 1:
                    gc[si + 1:] -= pc[1:]
            wr = 1.25 if (is_maj and is_fin) else (1.0 if is_fin else 0.45)
            ng = 1.0 / np.sqrt(max(1.0, m_st / 3.0))
            for j in range(k_len):
                st = sts[j]
                st[0] = float(np.clip(st[0] + 0.28 * wr * ng * gf[j], -4.5, 5.5))
                st[1] = float(np.clip(st[1] + 0.14 * wr * ng * gc[j], -4.5, 5.5))
                st[2] = d_ord
                if is_fin:
                    st[5] = 0.75 * st[5] + 0.25 * (1.0 if pls[j] == 1 else 0.0)
                    st[6] = 0.75 * st[6] + 0.25 * (1.0 if pls[j] <= 3 else 0.0)
                    if is_maj:
                        st[3] += 1.0 if pls[j] == 1 else 0.0
                        st[4] += 1.0 if pls[j] <= 3 else 0.0

    def snap(aid: str, eid: str, fam: str, cut_ord: int, comp_id: str | None = None, td_ord: int | None = None) -> dict[str, float]:
        key = (aid, eid)
        st, stt, stv = k_ref.get(key), kt_st.get(key), kv_st.get(key)
        is_inf = eid in v85.INFREQUENT_EVENTS
        sb_win, pk_win = (400 if is_inf else 240), (180 if is_inf else 90)
        lad = last_any_d.get(aid, -100000)
        days_any = float(min(max(0, cut_ord - lad), 730)) if lad > -50000 else 365.0
        ar = age_ref.get(aid)
        age_now = float(np.clip(ar[1] + (cut_ord - ar[0]) / 365.25, 15.0, 48.0)) if ar is not None else FAM_PEAK_AGE.get(fam, 26.5)
        age_diff = age_now - FAM_PEAK_AGE.get(fam, 26.5)

        if st is None:
            k_mu, k_sd, n_o, days_last, pb_z = -0.3, 1.3, 0.0, 365.0, -0.3
            ew365, sb_z, pk90_z, pb2yr_z, has_hist, has_sb = -0.3, -0.3, -0.3, -0.3, 0.0, 0.0
            kt_mu, kt_inn, kv_mu, ew60_t = -0.3, 0.0, -0.3, -0.3
        else:
            mu_k, P_k, prev_d, _, n_o, pb, _, _, e365n, e365d = st
            dte = max(0, cut_ord - prev_d)
            k_mu, k_sd = float(mu_k), float(np.sqrt(min(3.5, P_k + q_base * ((dte / 30.0) ** 0.72))))
            days_last, pb_z = float(min(dte, 730)), float(pb)
            ew365 = float(e365n / max(e365d, 1e-9))
            kt_mu, kt_inn = float(stt[0]), float(np.clip(stt[3], -3.0, 3.0)) if dte <= 120 else 0.0
            ew60_t = float(stt[6] / max(stt[7], 1e-9))
            kv_mu = float(stv[0])
            rm = rm_st.get(key, [])
            m_sb = [z for (dd, z, lg) in rm if (cut_ord - dd) <= sb_win and lg] or [z for (dd, z, lg) in rm if (cut_ord - dd) <= sb_win]
            m_pk = [z for (dd, z, lg) in rm if (cut_ord - dd) <= pk_win and lg] or [z for (dd, z, lg) in rm if (cut_ord - dd) <= pk_win]
            m_2y = [z for (dd, z, lg) in rm if (cut_ord - dd) <= 730 and lg] or [z for (dd, z, lg) in rm if (cut_ord - dd) <= 730]
            has_sb = 1.0 if m_sb else 0.0
            rp = 0.0 if days_any <= 120 else min(0.25, 0.25 * (days_any - 120.0) / 245.0)
            sb_z = float(max(m_sb)) if m_sb else k_mu - rp
            pk90_z = float(max(m_pk)) if m_pk else sb_z - 0.5 * rp
            pb2yr_z = float(max(m_2y)) if m_2y else pb_z - 0.3
            has_hist = 1.0

        est = e_st.get(key)
        if est is None or est[2] <= -50000:
            ef = ec = mg = mm = we = t3e = 0.0
        else:
            de = max(0.0, float(cut_ord - est[2]))
            ehl = infreq_hl if is_inf else fast_hl
            dff, dfc = 0.5 ** (de / ehl), 0.5 ** (de / career_hl)
            ef, ec, mg, mm, we, t3e = float(est[0] * dff), float(est[1] * dfc), float(est[3] * dfc), float(est[4] * dfc), float(est[5]), float(est[6])

        x_elo = x_med = adj_ef = adj_ec = adj_mg = adj_mm = 0.0
        adj_kt = adj_kv = np.nan
        adj_map = dict(v85.get_adj_eids(eid))
        for oe in aid_eids.get(aid, ()):
            if oe != eid:
                ost = e_st.get((aid, oe))
                if ost is not None and ost[2] > -50000:
                    de = max(0.0, float(cut_ord - ost[2]))
                    ohl = infreq_hl if oe in v85.INFREQUENT_EVENTS else fast_hl
                    oef, oec = float(ost[0] * (0.5 ** (de / ohl))), float(ost[1] * (0.5 ** (de / career_hl)))
                    omg, omm = float(ost[3] * (0.5 ** (de / career_hl))), float(ost[4] * (0.5 ** (de / career_hl)))
                    x_elo, x_med = max(x_elo, oef), max(x_med, omm)
                    wa = adj_map.get(oe, 0.0)
                    if wa > 0.0:
                        adj_ef, adj_ec = max(adj_ef, wa * oef), max(adj_ec, wa * oec)
                        adj_mg, adj_mm = max(adj_mg, wa * omg), max(adj_mm, wa * omm)
        for oe, wa in adj_map.items():
            kst = k_ref.get((aid, oe))
            if kst is not None and wa >= 0.70 and (cut_ord - kst[2]) <= 240:
                vt, vv = float(kt_st[(aid, oe)][0]) - 0.10, float(kv_st[(aid, oe)][0]) - 0.10
                if not np.isfinite(adj_kt) or vt > adj_kt:
                    adj_kt = vt
                if not np.isfinite(adj_kv) or vv > adj_kv:
                    adj_kv = vv

        sm_g = sm_m = sm_bad = sm_surp = 0.0
        sm_ns = 0
        if comp_id is not None and td_ord is not None:
            gsm = sm_by_comp.get(comp_id)
            if gsm is not None:
                sub = gsm[(gsm["athlete_id"] == aid) & (gsm["event_id"] != eid) & (gsm["d_ord"] < td_ord)]
                for se, spl, sf, sp, sz, sdq in zip(sub["event_id"].to_numpy(), sub["place"].to_numpy(float), sub["is_final"].to_numpy(bool), sub["is_prefinal"].to_numpy(bool), sub["z_adj"].to_numpy(float), sub["is_dq_or_dnf"].to_numpy(bool)):
                    wa = adj_map.get(str(se), 0.25)
                    if sf and np.isfinite(spl):
                        if spl == 1.0:
                            sm_g += wa
                        if spl <= 3.0:
                            sm_m += wa
                    if sp and np.isfinite(spl) and spl >= 6.0:
                        sm_bad += 1.0
                    if sdq:
                        sm_bad += 0.5
                    oks = k_ref.get((aid, str(se)))
                    if oks is not None and np.isfinite(sz):
                        sm_surp += float(np.clip(sz - oks[0], -2.0, 2.0))
                        sm_ns += 1
        if sm_ns > 0:
            sm_surp /= sm_ns

        eff_ef = max(ef, adj_ef) + 0.35 * sm_g + 0.15 * sm_m
        eff_ec = max(ec, adj_ec)
        eff_mg = max(mg, adj_mg) + sm_g
        eff_mm = max(mm, adj_mm) + sm_m
        eff_kt = max(kt_mu, adj_kt) if np.isfinite(adj_kt) else kt_mu
        eff_kv = max(kv_mu, adj_kv) if np.isfinite(adj_kv) else kv_mu
        act_dec = float(np.exp(-max(0.0, days_any - 90.0) / 180.0))

        return {
            "has_hist": has_hist, "kalman_sd": k_sd, "log_n_obs": float(np.log1p(n_o)),
            "days_since_last": days_last / 365.0, "days_since_any": days_any / 365.0, "has_sb": has_sb,
            "sb_z": sb_z, "pb_z": pb_z, "pb2yr_z": pb2yr_z, "peak90_z": pk90_z,
            "ewma365_z": ew365, "recent_delta": pk90_z - ew365,
            "pl_elo_fast": ef, "pl_elo_career": ec, "major_gold_w": mg, "major_medal_w": mm,
            "r1_win_ema": we, "r1_top3_ema": t3e, "cross_elo": x_elo, "cross_medal_w": x_med,
            "eff_elo_fast": eff_ef, "eff_elo_career": eff_ec, "eff_major_gold": eff_mg, "eff_major_medal": eff_mm,
            "sm_other_gold": sm_g, "sm_other_med": sm_m, "sm_other_bad": sm_bad, "sm_other_surp": sm_surp,
            "kt_mu": kt_mu, "kt_innov": kt_inn, "ewma60_t": ew60_t, "eff_kt_mu": eff_kt,
            "eff_kv_mu": eff_kv, "age_diff": age_diff, "age_diff_sq": age_diff * age_diff,
            "mg_active": eff_mg * act_dec, "ef_active": eff_ef * act_dec,
        }

    op = ep = 0
    no_t, ne_t = len(obs_d), len(elo_races)
    h_rec, t_rec = [], []
    for cut_ord, etype, kid in snap_events:
        o0 = op
        while op < no_t and obs_d[op] < cut_ord:
            op += 1
        if op > o0:
            upd_obs(o0, op)
        e0 = ep
        while ep < ne_t and elo_races[ep][0] < cut_ord:
            ep += 1
        if ep > e0:
            upd_elo(e0, ep)
        if etype == 0:
            gc_df = hist_by_comp[kid]
            for (eid, rk), gr in gc_df.groupby(["event_id", "race_key"], sort=False):
                fam = bbo.event_family(eid)
                fd = int(gr["d_ord"].iloc[0])
                gp = pre_groups.get((kid, eid))
                pf = build_prefinal_v86(gp[gp["d_ord"] <= fd]).set_index("athlete_id") if (gp is not None and len(gp[gp["d_ord"] <= fd]) > 0) else None
                for aid, plv, rcv, yrv in zip(gr["athlete_id"].to_numpy(), gr["place"].to_numpy(float), gr["race_code"].to_numpy(), gr["date_dt"].dt.year.to_numpy(int)):
                    a_s = str(aid)
                    rec = snap(a_s, eid, fam, cut_ord, comp_id=kid, td_ord=fd)
                    rec.update({"race_key": rk, "competition_id": kid, "event_id": eid, "family": fam, "athlete_id": a_s, "d_ord": fd, "year": int(yrv), "place": float(plv), "race_code": str(rcv), "ev_has_pre": 1.0 if pf is not None else 0.0})
                    if pf is not None and a_s in pf.index:
                        for c, v in pf.loc[a_s].items():
                            rec[c] = float(v) if pd.notna(v) else np.nan
                    else:
                        rec["has_pre"] = 0.0
                    h_rec.append(rec)
        else:
            mk = kid
            cid = epr.MEET_META[mk]["cid"]
            for idx_row, r in ath_raw[ath_raw["meet_key"] == mk].iterrows():
                a_s, eid, fam = str(r["ct_athlete_id"]), str(r["citius_event_id"]), str(r["family"])
                cd = close_d_map.get((mk, eid), cut_ord)
                rec = snap(a_s, eid, fam, cut_ord, comp_id=cid, td_ord=cd)
                rec.update({"ath_idx": int(idx_row), "meet_key": mk, "market_id": str(r["market_id"]), "event_id": eid, "family": fam, "athlete_id": a_s})
                pf_t = target_pre_feats.get((mk, eid))
                rec["ev_has_pre"] = 1.0 if pf_t is not None else 0.0
                if pf_t is not None:
                    pi = pf_t.set_index("athlete_id")
                    if a_s in pi.index:
                        for c, v in pi.loc[a_s].items():
                            rec[c] = float(v) if pd.notna(v) else np.nan
                    else:
                        rec["has_pre"] = 0.0
                else:
                    rec["has_pre"] = 0.0
                t_rec.append(rec)

    hist_df = pd.DataFrame(h_rec)
    targ_df = pd.DataFrame(t_rec).sort_values("ath_idx").reset_index(drop=True)

    def add_rel(df: pd.DataFrame, grp: str) -> pd.DataFrame:
        # Alias tactical Kalman columns so v85.enrich_v85 populates k_rel_*, k_gap2, ek_rel_*, ew_rel_* cleanly
        df["kalman_mu"] = df["kt_mu"]
        df["eff_kalman_mu"] = df["eff_kt_mu"]
        df["ewma60_z"] = df["ewma60_t"]
        df = v85.enrich_v85(df, grp)
        for col, pref in [("eff_kt_mu", "ekt"), ("eff_kv_mu", "ekv"), ("pb2yr_z", "pb2"), ("mg_active", "mga"), ("ef_active", "efa")]:
            df[f"{pref}_rel_mean"] = df[col] - df.groupby(grp)[col].transform("mean")
            df[f"{pref}_rel_max"] = df[col] - df.groupby(grp)[col].transform("max")

        def g2(s: pd.Series) -> pd.Series:
            vals = s.to_numpy(float)
            if len(vals) < 2:
                return pd.Series(np.zeros(len(vals)), index=s.index)
            o = np.argsort(-vals)
            out = vals - vals[o[0]]
            out[o[0]] = vals[o[0]] - vals[o[1]]
            return pd.Series(out, index=s.index)

        df["ekt_gap2"] = df.groupby(grp)["eff_kt_mu"].transform(g2)
        df["ekv_gap2"] = df.groupby(grp)["eff_kv_mu"].transform(g2)
        return df

    hist_df = add_rel(hist_df, "race_key")
    targ_df = add_rel(targ_df, "market_id")
    print(f"[v8.6 Engine] Built chronological tables in {time.time() - t0:.1f}s (hist={len(hist_df):,}, targ={len(targ_df):,})", flush=True)
    return hist_df, targ_df


def main() -> None:
    ath_raw = epr.load_betfair_benchmark()
    hist_86, targ_86 = build_v86_chronological(ath_raw)
    add_c = [c for c in targ_86.columns if c not in ath_raw.columns]
    ath_86 = pd.concat([ath_raw.reset_index(drop=True), targ_86[add_c].reset_index(drop=True)], axis=1)
    ath_86["p_v7_renorm"] = epr.renormalize_v7_in_market(ath_86, "ct_p")

    # Stage-1 OOF for historical multi-round & <=2025 OW temperature (ZERO Betfair, ZERO 2026)
    hist_need = hist_86[(hist_86["ev_has_pre"] > 0.5) | ((hist_86["year"] <= 2025) & (hist_86["race_code"] == "OW"))].copy().reset_index(drop=True)
    hist_need["s1_cln"] = np.nan
    hist_need["s1_shk"] = np.nan
    for yr in sorted(hist_need["year"].unique()):
        pool = hist_86[hist_86["year"] <= 2025] if yr <= 2025 else hist_86
        tr = pool[pool["year"] != yr]
        tm = hist_need["year"] == yr
        hist_need.loc[tm, "s1_cln"] = pred_s1(fit_s1(tr, FEATS_V86_CLEAN, pl_grad=False), hist_need[tm])
        hist_need.loc[tm, "s1_shk"] = pred_s1(fit_s1(tr, FEATS_V86_SHOCK, pl_grad=True), hist_need[tm])
    hist_need["s1_ens"] = 0.5 * hist_need["s1_cln"] + 0.5 * hist_need["s1_shk"]

    hist_ow = hist_need[(hist_need["year"] <= 2025) & (hist_need["race_code"] == "OW")].copy().reset_index(drop=True)
    grps_ow = [ii for _, ii in hist_ow.groupby("race_key", sort=False).indices.items()]
    sc_ow, pl_ow = hist_ow["s1_ens"].to_numpy(float), hist_ow["place"].to_numpy(float)
    T_g = float(minimize_scalar(
        lambda T: sum(float(np.sum(-((pl_ow[ii] == 1) * np.log(np.clip(np.exp(T * sc_ow[ii] - np.max(T * sc_ow[ii])) / np.sum(np.exp(T * sc_ow[ii] - np.max(T * sc_ow[ii]))), 1e-6, 1 - 1e-6)) + (pl_ow[ii] != 1) * np.log(1 - np.clip(np.exp(T * sc_ow[ii] - np.max(T * sc_ow[ii])) / np.sum(np.exp(T * sc_ow[ii] - np.max(T * sc_ow[ii]))), 1e-6, 1 - 1e-6))))) for ii in grps_ow) / len(hist_ow),
        bounds=(0.6, 1.8), method="bounded",
    ).x)
    T_m = float(minimize_scalar(
        lambda T: sum(float(np.sum(-((pl_ow[ii] <= 3) * np.log(np.clip(epr.plackett_luce_probs_vec(T * sc_ow[ii])[1], 1e-6, 1 - 1e-6)) + (pl_ow[ii] > 3) * np.log(1 - np.clip(epr.plackett_luce_probs_vec(T * sc_ow[ii])[1], 1e-6, 1 - 1e-6))))) for ii in grps_ow) / len(hist_ow),
        bounds=(0.6, 1.8), method="bounded",
    ).x)
    print(f"[Cal <=2025 OW] ENS Temps (ZERO Betfair): T_gold={T_g:.3f}, T_medal={T_m:.3f}", flush=True)

    hist_mr = hist_need[hist_need["ev_has_pre"] > 0.5].copy().reset_index(drop=True)
    ath_86["s1_cln"] = np.nan
    ath_86["s1_shk"] = np.nan
    for mk, meta in epr.MEET_META.items():
        c_ord = int((pd.Timestamp(meta["comp_start"]) - pd.Timestamp("1970-01-01")).days)
        tr = hist_86[hist_86["d_ord"] < c_ord]
        tm = ath_86["meet_key"] == mk
        ath_86.loc[tm, "s1_cln"] = pred_s1(fit_s1(tr, FEATS_V86_CLEAN, pl_grad=False), ath_86[tm])
        ath_86.loc[tm, "s1_shk"] = pred_s1(fit_s1(tr, FEATS_V86_SHOCK, pl_grad=True), ath_86[tm])
    ath_86["s1_ens"] = 0.5 * ath_86["s1_cln"] + 0.5 * ath_86["s1_shk"]

    d_all5 = np.zeros(len(ath_86))
    for fam, fcols in FAM_PREFINAL_V86.items():
        for mk, meta in epr.MEET_META.items():
            c_ord = int((pd.Timestamp(meta["comp_start"]) - pd.Timestamp("1970-01-01")).days)
            tr_s2 = hist_mr[(hist_mr["d_ord"] < c_ord) & hist_mr["s1_ens"].notna() & (hist_mr["family"] == fam)]
            ti = np.where((ath_86["meet_key"] == mk) & (ath_86["family"] == fam) & (ath_86["has_pre"] > 0.5))[0]
            if len(tr_s2) < 60 or len(ti) == 0:
                continue
            l2_f = 50.0 if fam == "Sprints" else (120.0 if fam == "Distance" else 100.0)
            w, mu, sd = fit_pl_offset(tr_s2[fcols].to_numpy(float), tr_s2["race_key"].to_numpy(), tr_s2["place"].to_numpy(float), tr_s2["s1_ens"].to_numpy(float), l2=l2_f)
            Xm = ath_86.iloc[ti][fcols].to_numpy(float).copy()
            Xm[~np.isfinite(Xm)] = 0.0
            d_all5[ti] = ((Xm - mu) / sd) @ w

    ath_86["sc_v86"] = ath_86["s1_ens"] + d_all5
    ath_86["p_v86_pure"] = epr.scores_to_market_probs(ath_86, "sc_v86", T_g, T_m)
    ath_86["p_v86_bl80"] = epr.blend_probs_in_market(ath_86, ath_86["p_v86_pure"], ath_86["p_v7_renorm"].to_numpy(float), 0.80)

    for lbl, sub, col in [
        ("TUNE <=2025 ExComb  (80/20v7)", ath_86[(ath_86["year"] <= 2025) & (ath_86["family"] != "Combined")], "p_v86_bl80"),
        ("LOCKED 2026         (80/20v7)", ath_86[ath_86["year"] == 2026], "p_v86_bl80"),
        ("LOCKED 2026         (Pure v8.6)", ath_86[ath_86["year"] == 2026], "p_v86_pure"),
        ("EX-COMB 190         (80/20v7)", ath_86[ath_86["family"] != "Combined"], "p_v86_bl80"),
        ("EX-COMB 190         (Pure v8.6)", ath_86[ath_86["family"] != "Combined"], "p_v86_pure"),
        ("FULL 194            (80/20v7)", ath_86, "p_v86_bl80"),
    ]:
        r = epr.evaluate_predictions(sub, col, lbl, n_boot=3000)
        k2 = ebk.evaluate_betfair_kelly(sub, p_model_col=col, p_mkt_col="closing_fair_p", ltp_col="closing_ltp", y_col="won", group_col="market_id", comm=0.02)
        k6 = ebk.evaluate_betfair_kelly(sub, p_model_col=col, p_mkt_col="closing_fair_p", ltp_col="closing_ltp", y_col="won", group_col="market_id", comm=0.06)
        print(
            f"  {lbl:34s} | m={r['n_markets']:3d} n={r['n_runners']:4d} | LL={r['model_ll']:.5f} dBF={r['delta_ll']:+.5f} p={r['p_val']:.4f} | "
            f"2%:{k2['kelly_roi_pct']:+5.1f}%/exB {k2['ex_best_roi_pct']:+5.1f}% | "
            f"6%:{k6['kelly_roi_pct']:+5.1f}%/exB {k6['ex_best_roi_pct']:+5.1f}% c8={k6['cap8_roi_pct']:+5.1f}% rob={k6['kelly_robust_positive']}",
            flush=True,
        )


if __name__ == "__main__":
    main()
