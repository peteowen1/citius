#!/usr/bin/env python3
"""Reproducible Zero-Leakage OOS Benchmark: Citius v8.5 vs v8.4 (Betfair Close + T1 Finals).

Evaluates the proven v8.5 structural upgrades on BOTH:
  1. Non-Betfair Historical Tier-1 Finals (2023-2026, strictly train < year; n=3,078 finals)
  2. Betfair Exchange Closing (n=194 markets / 1,869 runners across 6 major championships):
       - Strictly Pre-2026 TUNE (<=2025: budapest2023, paris2024, tokyo2025; n=120 / 1,207)
       - Strictly Locked 2026 Holdout (glasgow2026, birmingham2026, budapest2026; n=74 / 662)
       - Full 6-Championship LOCO (n=194 / 1,869) & Ex-Combined (n=190 / 1,819)
       - Canonical All-Odds 1/4 Kelly (50/50 shrink, 2% comm, ex-Best) via eval_betfair_kelly.py

Core v8.5 Causal Upgrades (mirroring citius/R/v8_ratings.R):
  1. Robust downward-outlier Kalman protection (inflates R on innov < -1.5 * sqrt(S),
     floor R >= 25 on >2.5 SD collapses such as DNFs or partial Combined-event scores).
  2. Physically grounded adjacent-event Elo/Pedigree/Kalman transfer (1500m<->Mile<->5k<->10k,
     100m<->200m<->400m, 400mH<->400m, LJ<->TJ) + strictly completed earlier same-meet finals.
  3. Event-cadence-aware SB/Peak windows & infrequent-event 540d PL-Elo half-life (5k/10k/Road/Combined)
     plus overall activity (`days_since_any`) removing the artificial -0.25/-0.40 SD cliff.
  4. Family-physics-gated Pre-Final Rounds (Sprints full wind-adjusted velocity+placement;
     Distance placement & heat-winner margin ONLY, zero raw time across tactical heats;
     Hurdles/Jumps/Throws pre-meet only to avoid Auto-Q conservation penalty) + Historical OW
     major-championship temperature calibration (zero target-meet fitting, zero Betfair odds).
  5. Explicit Combined-event gating (Betfair Close occurs Day 2 after 6/7 or 9/10 disciplines).

Usage:
  python C:/dev/citiusverse/citius/scripts/eval_v8_5_betfair_oos.py
"""
from __future__ import annotations

import pathlib
import sys
import time
from typing import Any

import numpy as np
import pandas as pd
from scipy.optimize import minimize_scalar
import xgboost as xgb

sys.path.insert(0, r"C:\dev\citiusverse\docs\reviews")
sys.path.insert(0, r"C:\dev\betting\scripts")
import benchmark_betfair_oos as bbo
import experiment_prefinal_rounds_oos as epr
import eval_betfair_kelly as ebk

DATA = pathlib.Path(r"C:\dev\citiusverse\citiusdata\data")

ADJ_EVENTS: dict[str, list[tuple[str, float]]] = {
    "100Metres":  [("200Metres", 0.70), ("60Metres", 0.75)],
    "200Metres":  [("100Metres", 0.75), ("400Metres", 0.55)],
    "400Metres":  [("200Metres", 0.55), ("400MetresHurdles", 0.70), ("800Metres", 0.35)],
    "110MetresHurdles": [("60MetresHurdles", 0.80), ("100Metres", 0.40)],
    "100MetresHurdles": [("60MetresHurdles", 0.80), ("100Metres", 0.40)],
    "400MetresHurdles": [("400Metres", 0.65)],
    "800Metres":  [("1500Metres", 0.65), ("1000Metres", 0.75), ("400Metres", 0.35)],
    "1500Metres": [("Mile", 0.92), ("800Metres", 0.60), ("3000Metres", 0.75), ("5000Metres", 0.70)],
    "Mile":       [("1500Metres", 0.92), ("3000Metres", 0.70), ("800Metres", 0.55)],
    "3000MetresSteeplechase": [("3000Metres", 0.65), ("1500Metres", 0.55), ("5000Metres", 0.65)],
    "5000Metres": [("1500Metres", 0.80), ("3000Metres", 0.85), ("10000Metres", 0.85), ("Mile", 0.70), ("3000MetresSteeplechase", 0.55)],
    "10000Metres": [("5000Metres", 0.88), ("HalfMarathon", 0.70), ("10KilometresRoad", 0.75), ("3000Metres", 0.65), ("1500Metres", 0.60)],
    "Marathon":   [("HalfMarathon", 0.80), ("10000Metres", 0.65)],
    "20KilometresRaceWalk": [("10000MetresRaceWalk", 0.75), ("10KilometresRaceWalk", 0.75), ("35KilometresRaceWalk", 0.70)],
    "10000MetresRaceWalk":  [("20KilometresRaceWalk", 0.80), ("10KilometresRaceWalk", 0.85)],
    "LongJump":   [("TripleJump", 0.55), ("100Metres", 0.30)],
    "TripleJump": [("LongJump", 0.55)],
    "ShotPut":    [("DiscusThrow", 0.35)],
    "DiscusThrow":[("ShotPut", 0.35)],
}

INFREQUENT_EVENTS = {
    "AT-5000Metres-M", "AT-5000Metres-W",
    "AT-10000Metres-M", "AT-10000Metres-W",
    "AT-Marathon-M", "AT-Marathon-W",
    "AT-20KilometresRaceWalk-M", "AT-20KilometresRaceWalk-W",
    "AT-10000MetresRaceWalk-M", "AT-10000MetresRaceWalk-W",
    "AT-Decathlon-M", "AT-Heptathlon-W",
}

PREMEET_V85 = epr.PREMEET_FEATS + [
    "days_since_any", "has_sb",
    "eff_elo_fast", "eff_elo_career", "eff_major_gold", "eff_major_medal",
    "eff_kalman_mu", "sm_other_gold", "sm_other_med",
    "eef_rel_mean", "eef_rel_max", "eef_gap2",
    "emg_rel_mean", "emg_rel_max", "emg_gap2",
    "ek_rel_mean", "ek_rel_max",
    "dist_x_eff_elo", "dist_x_eff_mg", "dist_x_eff_elo_rel",
]

FAM_PREFINAL_V85 = {
    "Sprints": [
        "pre_z_rel_mean", "pre_z_rel_max", "best_pre_z_rel_max", "pre_z_gap2",
        "pre_rank_pct_c", "pre_wind_adv_rel", "pre_minus_sb", "pre_minus_pb",
        "pre_minus_kalman_pos", "pre_minus_kalman_neg", "semi_minus_heat_c",
        "inv_latest_place", "won_latest_heat", "margin_hw_clean",
    ],
    "Distance": [
        "inv_latest_place", "won_latest_heat", "top2_latest_heat",
        "margin_hw_clean", "went_repechage",
    ],
}


def get_adj_eids(eid: str) -> list[tuple[str, float]]:
    parts = str(eid).split("-")
    if len(parts) != 3:
        return []
    pref, disc, sex = parts
    return [(f"{pref}-{d2}-{sex}", w) for d2, w in ADJ_EVENTS.get(disc, [])]


def build_v85_chronological(corp: pd.DataFrame, ath: pd.DataFrame) -> tuple[pd.DataFrame, pd.DataFrame]:
    t0 = time.time()
    target_events = set(ath["citius_event_id"].unique())
    adj_events_all = set(target_events)
    for eid in target_events:
        for ae, _ in get_adj_eids(eid):
            adj_events_all.add(ae)

    target_cids = set(epr.CID_TO_MEET.keys())
    fin_mask = (
        corp["is_final"]
        & corp["event_id"].isin(target_events)
        & corp["race_code"].isin(["OW", "GL", "GW", "DF", "A"])
        & (corp["date_dt"] >= pd.Timestamp("2018-01-01"))
        & (~corp["competition_id"].isin(target_cids))
        & corp["place"].notna() & (corp["place"] > 0)
    )
    hist_fin = corp[fin_mask].copy()
    rk_cnt = hist_fin.groupby("race_key")["athlete_id"].transform("nunique")
    hist_fin = hist_fin[rk_cnt >= 5].sort_values("place").drop_duplicates(["race_key", "athlete_id"]).copy()

    pre_all = corp[corp["is_prefinal"] & corp["event_id"].isin(target_events)].copy()
    pre_groups = {k: g for k, g in pre_all.groupby(["competition_id", "event_id"], sort=False)}

    close_d_map = ath.groupby(["meet_key", "citius_event_id"])["close_snap_utc"].min().map(
        lambda x: int((pd.Timestamp(x).tz_localize(None).normalize() - pd.Timestamp("1970-01-01")).days)
    ).to_dict()

    target_pre_feats: dict[tuple[str, str], pd.DataFrame] = {}
    for mk, meta in epr.MEET_META.items():
        cid = meta["cid"]
        for eid in ath.loc[ath["meet_key"] == mk, "citius_event_id"].unique():
            fam = bbo.event_family(eid)
            g_pre = pre_groups.get((cid, eid))
            if g_pre is not None and len(g_pre) > 0:
                cd_ord = close_d_map.get((mk, eid), 999999)
                g_pre_strict = g_pre[g_pre["d_ord"] <= cd_ord]
                assert len(g_pre_strict) == len(g_pre), f"Pre-final date anomaly in {mk} {eid}"
                target_pre_feats[(mk, eid)] = epr.build_prefinal_round_features_for_comp_event(g_pre_strict, fam)

    comp_min_d = corp.groupby("competition_id")["d_ord"].min().to_dict()
    hist_fin["comp_start_ord"] = hist_fin["competition_id"].map(comp_min_d).fillna(hist_fin["d_ord"]).astype(np.int32)
    hist_fin["has_ev_pre"] = [(c, e) in pre_groups for c, e in zip(hist_fin["competition_id"], hist_fin["event_id"])]

    relevant_aids = set(hist_fin["athlete_id"].unique()) | set(ath["ct_athlete_id"].unique())
    hist_by_comp = {cid: g for cid, g in hist_fin.groupby("competition_id", sort=False)}
    snap_events: list[tuple[int, int, str]] = []
    for cid, g in hist_by_comp.items():
        snap_events.append((int(g["comp_start_ord"].iloc[0]), 0, cid))
    for mk, meta in epr.MEET_META.items():
        c_ord = int((pd.Timestamp(meta["comp_start"]) - pd.Timestamp("1970-01-01")).days)
        snap_events.append((c_ord, 1, mk))
    snap_events.sort(key=lambda x: (x[0], x[1]))

    all_fin_sm = corp[
        corp["is_final"]
        & corp["race_code"].isin(["OW", "GL", "GW", "DF", "A"])
        & corp["place"].notna() & (corp["place"] > 0)
        & corp["athlete_id"].isin(relevant_aids)
    ][["competition_id", "event_id", "athlete_id", "d_ord", "place"]].copy()
    same_meet_by_comp = {cid: g for cid, g in all_fin_sm.groupby("competition_id", sort=False)}

    obs = corp[
        corp["event_id"].isin(adj_events_all)
        & corp["athlete_id"].isin(relevant_aids)
        & corp["z_adj"].notna() & np.isfinite(corp["z_adj"])
    ].sort_values(["d_ord", "competition_id", "race_key"]).reset_index(drop=True)
    obs_d = obs["d_ord"].to_numpy()
    obs_aid = obs["athlete_id"].to_numpy()
    obs_eid = obs["event_id"].to_numpy()
    obs_z = obs["z_adj"].to_numpy(dtype=float)
    obs_fin = obs["is_final"].to_numpy(dtype=bool)
    obs_t1 = obs["race_code"].isin(["OW", "GL", "GW", "DF", "A"]).to_numpy(dtype=bool)
    obs_leg = obs["legal"].fillna(True).to_numpy(dtype=bool)

    elo_rows = corp[
        corp["race_code"].isin(["OW", "GL", "GW", "DF", "A"])
        & corp["place"].notna() & (corp["place"] > 0)
    ].sort_values(["d_ord", "race_key", "place"]).drop_duplicates(["race_key", "athlete_id"]).reset_index(drop=True)
    rk_vals = elo_rows["race_key"].to_numpy()
    e_d_arr = elo_rows["d_ord"].to_numpy()
    e_ev_arr = elo_rows["event_id"].to_numpy()
    e_aid_arr = elo_rows["athlete_id"].to_numpy()
    e_pl_arr = elo_rows["place"].to_numpy(dtype=np.int32)
    e_fin_arr = elo_rows["is_final"].to_numpy(dtype=bool)
    e_maj_arr = elo_rows["race_code"].isin(["OW", "GL"]).to_numpy(dtype=bool)
    bnds = np.flatnonzero(rk_vals[1:] != rk_vals[:-1]) + 1
    elo_races = [
        (int(e_d_arr[s_i]), e_ev_arr[s_i], e_aid_arr[s_i:e_i], e_pl_arr[s_i:e_i], bool(e_fin_arr[s_i]), bool(e_maj_arr[s_i]))
        for s_i, e_i in zip(np.concatenate([[0], bnds]), np.concatenate([bnds, [len(rk_vals)]]))
        if e_i - s_i >= 3
    ]

    k_state: dict[tuple[str, str], list] = {}
    recent_marks: dict[tuple[str, str], list[tuple[int, float, bool]]] = {}
    last_any_d: dict[str, int] = {}
    e_state: dict[tuple[str, str], list] = {}
    aid_eids: dict[str, set[str]] = {}
    q_base, fast_hl, infreq_hl, career_hl = 0.045, 365.0, 540.0, 1095.0

    def update_kalman(idx_start: int, idx_end: int) -> None:
        for i in range(idx_start, idx_end):
            aid_i, eid_i = obs_aid[i], obs_eid[i]
            key = (aid_i, eid_i)
            d, zj = int(obs_d[i]), float(obs_z[i])
            if d > last_any_d.get(aid_i, -100000):
                last_any_d[aid_i] = d
            is_f, is_t, is_l = bool(obs_fin[i]), bool(obs_t1[i]), bool(obs_leg[i])
            st = k_state.get(key)
            w_mark = 1.6 if (is_f and is_t) else (1.0 if is_f else 0.45)
            if st is None:
                k_state[key] = [zj, 1.2, d, 0.0, 1, zj if is_l else zj - 0.15, w_mark * zj, w_mark, w_mark * zj, w_mark]
                recent_marks[key] = [(d, zj, is_l)]
            else:
                mu_k, P_k, prev_d, linnov, n_obs, pb_z, e60n, e60d, e365n, e365d = st
                dd = max(1, d - prev_d)
                P_pred = min(3.5, P_k + q_base * ((dd / 30.0) ** 0.72))
                R = 0.35 if (is_f and is_t) else (0.55 if is_f else (2.80 if (zj < mu_k - 0.25) else 0.65))
                innov = zj - mu_k
                S = P_pred + R
                is_collapse = False
                if innov < -1.5 * np.sqrt(S):
                    z_drop = abs(innov) / np.sqrt(S)
                    R = R * (1.0 + 3.0 * ((z_drop - 1.5) ** 2))
                    if z_drop > 2.5:
                        R = max(R, 25.0)
                        is_collapse = True
                    S = P_pred + R
                if is_f and innov > 1.2 * np.sqrt(S):
                    P_pred = min(3.5, P_pred * 2.2)
                    S = P_pred + R
                Kg = P_pred / S
                st[0] = mu_k + Kg * innov
                st[1] = (1.0 - Kg) * P_pred
                st[2] = d
                if not is_collapse:
                    st[3] = 0.6 * linnov + 0.4 * innov
                st[4] = n_obs + 1
                if is_l and zj > pb_z:
                    st[5] = zj
                dec60, dec365 = 0.5 ** (dd / 60.0), 0.5 ** (dd / 365.0)
                w_eff = w_mark * (0.05 if is_collapse else 1.0)
                st[6] = e60n * dec60 + w_eff * zj
                st[7] = e60d * dec60 + w_eff
                st[8] = e365n * dec365 + w_eff * zj
                st[9] = e365d * dec365 + w_eff
                rm = recent_marks[key]
                if not is_collapse:
                    rm.append((d, zj, is_l))
                if len(rm) > 30:
                    recent_marks[key] = [x for x in rm if x[0] >= d - 420]

    def update_elo(r_start: int, r_end: int) -> None:
        for r_idx in range(r_start, r_end):
            d_ord, eid, aids, pls, is_fin, is_maj = elo_races[r_idx]
            hl_f = infreq_hl if eid in INFREQUENT_EVENTS else fast_hl
            k_len = len(aids)
            rf, rc = np.zeros(k_len, dtype=float), np.zeros(k_len, dtype=float)
            sts = []
            for j in range(k_len):
                key = (aids[j], eid)
                st = e_state.get(key)
                if st is None:
                    st = [0.0, 0.0, -100000, 0.0, 0.0, 0.0, 0.0]
                    e_state[key] = st
                    aid_eids.setdefault(aids[j], set()).add(eid)
                elif st[2] > -50000:
                    dt_days = max(0.0, float(d_ord - st[2]))
                    df_f, df_c = 0.5 ** (dt_days / hl_f), 0.5 ** (dt_days / career_hl)
                    st[0] *= df_f; st[1] *= df_c; st[3] *= df_c; st[4] *= df_c
                sts.append(st)
                rf[j], rc[j] = st[0], st[1]

            m_st = min(k_len - 1, 8)
            gf, gc = np.zeros(k_len, dtype=float), np.zeros(k_len, dtype=float)
            for st_i in range(m_st):
                pf = np.exp(rf[st_i:] - np.max(rf[st_i:])); pf /= np.sum(pf)
                gf[st_i] += 1.0 - pf[0]
                if k_len - st_i > 1:
                    gf[st_i + 1:] -= pf[1:]
                pc = np.exp(rc[st_i:] - np.max(rc[st_i:])); pc /= np.sum(pc)
                gc[st_i] += 1.0 - pc[0]
                if k_len - st_i > 1:
                    gc[st_i + 1:] -= pc[1:]

            w_race = 1.25 if (is_maj and is_fin) else (1.0 if is_fin else 0.45)
            norm_g = 1.0 / np.sqrt(max(1.0, m_st / 3.0))
            for j in range(k_len):
                st = sts[j]
                st[0] = float(np.clip(st[0] + 0.28 * w_race * norm_g * gf[j], -4.5, 5.5))
                st[1] = float(np.clip(st[1] + 0.14 * w_race * norm_g * gc[j], -4.5, 5.5))
                st[2] = d_ord
                if is_fin:
                    st[5] = 0.75 * st[5] + 0.25 * (1.0 if pls[j] == 1 else 0.0)
                    st[6] = 0.75 * st[6] + 0.25 * (1.0 if pls[j] <= 3 else 0.0)
                    if is_maj:
                        st[3] += 1.0 if pls[j] == 1 else 0.0
                        st[4] += 1.0 if pls[j] <= 3 else 0.0

    def snapshot(aid: str, eid: str, cut_ord: int, comp_id: str | None = None, target_d_ord: int | None = None) -> dict[str, float]:
        key = (aid, eid)
        st = k_state.get(key)
        is_infreq = eid in INFREQUENT_EVENTS
        sb_win = 400 if is_infreq else 240
        pk_win = 180 if is_infreq else 90
        la_d = last_any_d.get(aid, -100000)
        days_any = float(min(max(0, cut_ord - la_d), 730)) if la_d > -50000 else 365.0

        if st is None:
            k_mu, k_sd, k_inn, n_obs, days_last, pb_z = -0.3, 1.3, 0.0, 0.0, 365.0, -0.3
            ew60, ew365, sb_z, pk90_z, has_hist, has_sb = -0.3, -0.3, -0.3, -0.3, 0.0, 0.0
        else:
            mu_k, P_k, prev_d, linnov, n_o, pb, e60n, e60d, e365n, e365d = st
            dt_end = max(0, cut_ord - prev_d)
            P_end = min(3.5, P_k + q_base * ((dt_end / 30.0) ** 0.72))
            k_mu, k_sd = float(mu_k), float(np.sqrt(P_end))
            k_inn = float(np.clip(linnov, -3.0, 3.0)) if dt_end <= 120 else 0.0
            n_obs, days_last, pb_z = float(n_o), float(min(dt_end, 730)), float(pb)
            ew60, ew365 = float(e60n / max(e60d, 1e-9)), float(e365n / max(e365d, 1e-9))
            rm = recent_marks.get(key, [])
            m_sb = [z for (dd, z, lg) in rm if (cut_ord - dd) <= sb_win and lg] or [z for (dd, z, lg) in rm if (cut_ord - dd) <= sb_win]
            m_pk = [z for (dd, z, lg) in rm if (cut_ord - dd) <= pk_win and lg] or [z for (dd, z, lg) in rm if (cut_ord - dd) <= pk_win]
            has_sb = 1.0 if m_sb else 0.0
            rust_pen = 0.0 if days_any <= 120 else min(0.25, 0.25 * (days_any - 120.0) / 245.0)
            sb_z = float(max(m_sb)) if m_sb else k_mu - rust_pen
            pk90_z = float(max(m_pk)) if m_pk else sb_z - 0.5 * rust_pen
            has_hist = 1.0

        est = e_state.get(key)
        if est is None or est[2] <= -50000:
            ef = ec = mg = mm = we = t3e = 0.0
        else:
            dt_e = max(0.0, float(cut_ord - est[2]))
            eff_hl = infreq_hl if is_infreq else fast_hl
            df_f, df_c = 0.5 ** (dt_e / eff_hl), 0.5 ** (dt_e / career_hl)
            ef, ec, mg, mm, we, t3e = float(est[0] * df_f), float(est[1] * df_c), float(est[3] * df_c), float(est[4] * df_c), float(est[5]), float(est[6])

        x_elo = x_med = adj_elo_f = adj_elo_c = adj_mg = adj_mm = 0.0
        adj_k_best = np.nan
        adj_map = dict(get_adj_eids(eid))
        for other_eid in aid_eids.get(aid, ()):
            if other_eid != eid:
                ost = e_state.get((aid, other_eid))
                if ost is not None and ost[2] > -50000:
                    dt_e = max(0.0, float(cut_ord - ost[2]))
                    o_hl = infreq_hl if other_eid in INFREQUENT_EVENTS else fast_hl
                    o_ef = float(ost[0] * (0.5 ** (dt_e / o_hl)))
                    o_ec = float(ost[1] * (0.5 ** (dt_e / career_hl)))
                    o_mg = float(ost[3] * (0.5 ** (dt_e / career_hl)))
                    o_mm = float(ost[4] * (0.5 ** (dt_e / career_hl)))
                    x_elo = max(x_elo, o_ef)
                    x_med = max(x_med, o_mm)
                    w_adj = adj_map.get(other_eid, 0.0)
                    if w_adj > 0.0:
                        adj_elo_f = max(adj_elo_f, w_adj * o_ef)
                        adj_elo_c = max(adj_elo_c, w_adj * o_ec)
                        adj_mg = max(adj_mg, w_adj * o_mg)
                        adj_mm = max(adj_mm, w_adj * o_mm)
        for other_eid in adj_map:
            kst = k_state.get((aid, other_eid))
            if kst is not None and (cut_ord - kst[2]) <= 365:
                v = float(kst[0])
                if not np.isfinite(adj_k_best) or v > adj_k_best:
                    adj_k_best = v

        sm_other_gold = sm_other_med = 0.0
        if comp_id is not None and target_d_ord is not None:
            g_sm = same_meet_by_comp.get(comp_id)
            if g_sm is not None:
                sub_sm = g_sm[(g_sm["athlete_id"] == aid) & (g_sm["event_id"] != eid) & (g_sm["d_ord"] < target_d_ord)]
                for _, sr in sub_sm.iterrows():
                    w_adj = adj_map.get(str(sr["event_id"]), 0.25)
                    if float(sr["place"]) == 1.0:
                        sm_other_gold += w_adj
                    if float(sr["place"]) <= 3.0:
                        sm_other_med += w_adj

        eff_ef = max(ef, adj_elo_f) + 0.35 * sm_other_gold + 0.15 * sm_other_med
        eff_ec = max(ec, adj_elo_c)
        eff_mg = max(mg, adj_mg) + sm_other_gold
        eff_mm = max(mm, adj_mm) + sm_other_med
        eff_k = k_mu if (has_hist > 0.5 and days_last <= 240) else (
            max(k_mu, adj_k_best - 0.15) if np.isfinite(adj_k_best) else k_mu
        )

        return {
            "has_hist": has_hist, "kalman_mu": k_mu, "kalman_sd": k_sd, "kalman_innov": k_inn,
            "log_n_obs": float(np.log1p(n_obs)), "days_since_last": days_last / 365.0,
            "days_since_any": days_any / 365.0, "has_sb": has_sb,
            "sb_z": sb_z, "pb_z": pb_z, "peak90_z": pk90_z, "ewma60_z": ew60, "ewma365_z": ew365,
            "recent_delta": pk90_z - ew365, "pl_elo_fast": ef, "pl_elo_career": ec,
            "major_gold_w": mg, "major_medal_w": mm, "r1_win_ema": we, "r1_top3_ema": t3e,
            "cross_elo": x_elo, "cross_medal_w": x_med,
            "eff_elo_fast": eff_ef, "eff_elo_career": eff_ec,
            "eff_major_gold": eff_mg, "eff_major_medal": eff_mm,
            "eff_kalman_mu": eff_k, "sm_other_gold": sm_other_gold, "sm_other_med": sm_other_med,
        }

    obs_ptr = elo_ptr = 0
    n_obs_total, n_elo_total = len(obs_d), len(elo_races)
    hist_records, target_records = [], []

    for cut_ord, ev_type, key_id in snap_events:
        o_start = obs_ptr
        while obs_ptr < n_obs_total and obs_d[obs_ptr] < cut_ord:
            obs_ptr += 1
        if obs_ptr > o_start:
            update_kalman(o_start, obs_ptr)

        e_start = elo_ptr
        while elo_ptr < n_elo_total and elo_races[elo_ptr][0] < cut_ord:
            elo_ptr += 1
        if elo_ptr > e_start:
            update_elo(e_start, elo_ptr)

        if ev_type == 0:
            g_comp = hist_by_comp[key_id]
            for (eid, rk), g_race in g_comp.groupby(["event_id", "race_key"], sort=False):
                fam = bbo.event_family(eid)
                fin_d_ord = int(g_race["d_ord"].iloc[0])
                g_pre = pre_groups.get((key_id, eid))
                pre_feat_df = None
                if g_pre is not None:
                    g_pre_c = g_pre[g_pre["d_ord"] <= fin_d_ord]
                    if len(g_pre_c) > 0:
                        pre_feat_df = epr.build_prefinal_round_features_for_comp_event(g_pre_c, fam).set_index("athlete_id")
                for _, r in g_race.iterrows():
                    aid = str(r["athlete_id"])
                    rec = snapshot(aid, eid, cut_ord, comp_id=key_id, target_d_ord=fin_d_ord)
                    rec.update({"race_key": rk, "competition_id": key_id, "event_id": eid, "family": fam,
                                "athlete_id": aid, "d_ord": fin_d_ord, "year": int(r["date_dt"].year),
                                "place": float(r["place"]), "race_code": str(r["race_code"]),
                                "ev_has_pre": 1.0 if pre_feat_df is not None else 0.0})
                    if pre_feat_df is not None and aid in pre_feat_df.index:
                        for col, val in pre_feat_df.loc[aid].items():
                            rec[col] = float(val) if pd.notna(val) else np.nan
                    else:
                        rec["has_pre"] = 0.0
                    hist_records.append(rec)
        else:
            mk = key_id
            cid = epr.MEET_META[mk]["cid"]
            for idx_row, r in ath[ath["meet_key"] == mk].iterrows():
                aid, eid, fam = str(r["ct_athlete_id"]), str(r["citius_event_id"]), str(r["family"])
                cd_ord = close_d_map.get((mk, eid), cut_ord)
                rec = snapshot(aid, eid, cut_ord, comp_id=cid, target_d_ord=cd_ord)
                rec.update({"ath_idx": int(idx_row), "meet_key": mk, "market_id": str(r["market_id"]),
                            "event_id": eid, "family": fam, "athlete_id": aid})
                pre_df_t = target_pre_feats.get((mk, eid))
                rec["ev_has_pre"] = 1.0 if pre_df_t is not None else 0.0
                if pre_df_t is not None:
                    pre_idx = pre_df_t.set_index("athlete_id")
                    if aid in pre_idx.index:
                        for col, val in pre_idx.loc[aid].items():
                            rec[col] = float(val) if pd.notna(val) else np.nan
                    else:
                        rec["has_pre"] = 0.0
                else:
                    rec["has_pre"] = 0.0
                target_records.append(rec)

    hist_df = pd.DataFrame(hist_records)
    targ_df = pd.DataFrame(target_records).sort_values("ath_idx").reset_index(drop=True)
    print(f"[v8.5 Engine] Built chronological tables in {time.time() - t0:.1f}s (hist={len(hist_df):,}, targ={len(targ_df):,})", flush=True)
    return hist_df, targ_df


def enrich_v85(df: pd.DataFrame, group_col: str) -> pd.DataFrame:
    d = epr.enrich_within_race_features(df, group_col)

    def gap2_fn(s: pd.Series) -> pd.Series:
        vals = s.to_numpy(dtype=float)
        if len(vals) < 2:
            return pd.Series(np.zeros(len(vals)), index=s.index)
        order = np.argsort(-vals)
        out = vals - vals[order[0]]
        out[order[0]] = vals[order[0]] - vals[order[1]]
        return pd.Series(out, index=s.index)

    for col, pref in [("eff_elo_fast", "eef"), ("eff_major_gold", "emg"), ("eff_kalman_mu", "ek")]:
        d[f"{pref}_rel_mean"] = d[col] - d.groupby(group_col)[col].transform("mean")
        d[f"{pref}_rel_max"] = d[col] - d.groupby(group_col)[col].transform("max")
    d["eef_gap2"] = d.groupby(group_col)["eff_elo_fast"].transform(gap2_fn)
    d["emg_gap2"] = d.groupby(group_col)["eff_major_gold"].transform(gap2_fn)

    is_dist = (d["family"] == "Distance").astype(float)
    d["dist_x_eff_elo"] = is_dist * d["eff_elo_fast"]
    d["dist_x_eff_mg"] = is_dist * d["eff_major_gold"]
    d["dist_x_eff_elo_rel"] = is_dist * d["eef_rel_max"]
    return d


def fit_s1_v85(hist_tr: pd.DataFrame, feat_cols: list[str]) -> dict[str, Any]:
    X_tr = hist_tr[feat_cols].to_numpy(dtype=float)
    rids = hist_tr["race_key"].to_numpy()
    pls = hist_tr["place"].to_numpy(dtype=float)
    rc = hist_tr["race_code"].to_numpy()
    sw = np.where(np.isin(rc, ["OW", "GL"]), 2.0, np.where(np.isin(rc, ["GW", "DF"]), 1.5, 1.0))

    pl_mod = epr.fit_plackett_luce(X_tr, rids, pls, l2=45.0, max_stages=6, sample_weights=sw)
    pl_sc = epr.predict_pl_scores(pl_mod, X_tr)

    p_g = np.zeros(len(hist_tr), dtype=float)
    for _, ii in hist_tr.groupby("race_key", sort=False).indices.items():
        s = pl_sc[ii]
        ex = np.exp(np.maximum(s - np.max(s), -30.0))
        p_g[ii] = ex / np.sum(ex)

    resid = (pls == 1.0).astype(float) - p_g
    xgb_mod = xgb.XGBRegressor(
        n_estimators=120, max_depth=3, learning_rate=0.04,
        subsample=0.75, colsample_bytree=0.75, min_child_weight=40,
        reg_lambda=15.0, reg_alpha=2.0, random_state=42, n_jobs=4,
    )
    xgb_mod.fit(X_tr, resid, sample_weight=sw)
    return {"pl": pl_mod, "xgb": xgb_mod, "xgb_scale": 1.6, "feats": feat_cols}


def pred_s1_v85(s1: dict[str, Any], df: pd.DataFrame) -> np.ndarray:
    X = df[s1["feats"]].to_numpy(dtype=float)
    return epr.predict_pl_scores(s1["pl"], X) + s1["xgb_scale"] * s1["xgb"].predict(X)


def main() -> None:
    ath_raw = epr.load_betfair_benchmark()
    target_events = set(ath_raw["citius_event_id"].unique())
    corp, _ = epr.load_and_standardize_corpus(target_events)

    hist_85, targ_85 = build_v85_chronological(corp, ath_raw)
    hist_85 = enrich_v85(hist_85, "race_key")
    targ_85 = enrich_v85(targ_85, "market_id")
    add_c = [c for c in targ_85.columns if c not in ath_raw.columns]
    ath_85 = pd.concat([ath_raw.reset_index(drop=True), targ_85[add_c].reset_index(drop=True)], axis=1)
    ath_85["p_v7_renorm"] = epr.renormalize_v7_in_market(ath_85, "ct_p")

    # Historical OW major temperature fitted strictly <= 2025 (zero Betfair, zero 2026)
    hist_ow = hist_85[(hist_85["year"] <= 2025) & (hist_85["race_code"] == "OW")].copy().reset_index(drop=True)
    hist_ow["s1_oof_sc"] = np.nan
    for yr in sorted(hist_ow["year"].unique()):
        tr_sub = hist_85[(hist_85["year"] <= 2025) & (hist_85["year"] != yr)]
        tm = hist_ow["year"] == yr
        hist_ow.loc[tm, "s1_oof_sc"] = pred_s1_v85(fit_s1_v85(tr_sub, PREMEET_V85), hist_ow[tm])

    groups_ow = [ii for _, ii in hist_ow.groupby("race_key", sort=False).indices.items()]
    sc_ow = hist_ow["s1_oof_sc"].to_numpy(float)
    pl_ow = hist_ow["place"].to_numpy(float)
    T_ow_g = float(minimize_scalar(
        lambda T: sum(
            float(np.sum(-((pl_ow[ii] == 1.0) * np.log(np.clip(np.exp(T * sc_ow[ii] - np.max(T * sc_ow[ii])) / np.sum(np.exp(T * sc_ow[ii] - np.max(T * sc_ow[ii]))), 1e-6, 1 - 1e-6))
                           + (1.0 - (pl_ow[ii] == 1.0)) * np.log(1.0 - np.clip(np.exp(T * sc_ow[ii] - np.max(T * sc_ow[ii])) / np.sum(np.exp(T * sc_ow[ii] - np.max(T * sc_ow[ii]))), 1e-6, 1 - 1e-6)))))
            for ii in groups_ow
        ) / len(hist_ow),
        bounds=(0.6, 1.8), method="bounded"
    ).x)
    T_ow_m = float(minimize_scalar(
        lambda T: sum(
            float(np.sum(-((pl_ow[ii] <= 3.0) * np.log(np.clip(epr.plackett_luce_probs_vec(T * sc_ow[ii])[1], 1e-6, 1 - 1e-6))
                           + (1.0 - (pl_ow[ii] <= 3.0)) * np.log(1.0 - np.clip(epr.plackett_luce_probs_vec(T * sc_ow[ii])[1], 1e-6, 1 - 1e-6)))))
            for ii in groups_ow
        ) / len(hist_ow),
        bounds=(0.6, 1.8), method="bounded"
    ).x)
    print(f"[Cal] Historical <=2025 OW Temps (ZERO Betfair): T_gold={T_ow_g:.3f}, T_medal={T_ow_m:.3f}", flush=True)

    # Multi-round historical Stage-1 OOF (<=2025 strictly uses <=2025)
    hist_mr = hist_85[hist_85["ev_has_pre"] > 0.5].copy().reset_index(drop=True)
    hist_mr["s1_oof_sc"] = np.nan
    for yr in sorted(hist_mr["year"].unique()):
        pool = hist_85[hist_85["year"] <= 2025] if yr <= 2025 else hist_85
        tr_sub = pool[pool["year"] != yr]
        tm = hist_mr["year"] == yr
        hist_mr.loc[tm, "s1_oof_sc"] = pred_s1_v85(fit_s1_v85(tr_sub, PREMEET_V85), hist_mr[tm])

    ath_85["s1_v85"] = np.nan
    ath_85["d_A2_sd"] = 0.0
    for mk, meta in epr.MEET_META.items():
        c_ord = int((pd.Timestamp(meta["comp_start"]) - pd.Timestamp("1970-01-01")).days)
        tr_s1 = hist_85[hist_85["d_ord"] < c_ord]
        te_m = ath_85["meet_key"] == mk
        ath_85.loc[te_m, "s1_v85"] = pred_s1_v85(fit_s1_v85(tr_s1, PREMEET_V85), ath_85[te_m])

        tr_s2 = hist_mr[(hist_mr["d_ord"] < c_ord) & hist_mr["s1_oof_sc"].notna()].copy()
        te_sub = ath_85[te_m].reset_index(drop=True)
        for fam in ["Sprints", "Distance"]:
            fcols = FAM_PREFINAL_V85[fam]
            f_tr = tr_s2[tr_s2["family"] == fam]
            f_idx = np.where((te_sub["family"] == fam) & (te_sub["has_pre"] > 0.5))[0]
            if len(f_tr) < 80 or len(f_idx) == 0:
                continue
            l2_f = 50.0 if fam == "Sprints" else 100.0
            pl_f = epr.fit_plackett_luce(
                np.column_stack([f_tr["s1_oof_sc"].to_numpy(), f_tr[fcols].to_numpy()]),
                f_tr["race_key"].to_numpy(), f_tr["place"].to_numpy(), l2=l2_f, anchor_col1=True
            )
            preds_f = epr.predict_pl_scores(
                pl_f, np.column_stack([te_sub.loc[f_idx, "s1_v85"].to_numpy(), te_sub.loc[f_idx, fcols].to_numpy()])
            )
            ath_85.loc[ath_85.index[te_m][f_idx], "d_A2_sd"] = preds_f - te_sub.loc[f_idx, "s1_v85"].to_numpy()

    ath_85["sc_w1"] = ath_85["s1_v85"] + ath_85["d_A2_sd"]
    ath_85["p_w1_premeet"] = epr.blend_probs_in_market(
        ath_85, epr.scores_to_market_probs(ath_85, "s1_v85", T_ow_g, T_ow_m), ath_85["p_v7_renorm"].to_numpy(float), 0.80
    )
    ath_85["p_w1_zero_loco"] = epr.blend_probs_in_market(
        ath_85, epr.scores_to_market_probs(ath_85, "sc_w1", T_ow_g, T_ow_m), ath_85["p_v7_renorm"].to_numpy(float), 0.80
    )

    ath_85["s1_premeet_sc"] = ath_85["s1_v85"]
    ath_85["p_w2_loco"] = np.nan
    for mk in epr.MEET_META:
        tr = ath_85[ath_85["meet_key"] != mk].copy().reset_index(drop=True)
        tm = ath_85["meet_key"] == mk
        te = ath_85[tm].copy().reset_index(drop=True)
        ath_85.loc[tm, "p_w2_loco"] = epr.eval_lin_ens_probs(te, epr.fit_lin_ens_loco(tr, "d_A2_sd", mode="global"), "d_A2_sd")

    for name, sub, col in [
        ("TUNE <=2025 W1 Zero-LOCO (ALL)",      ath_85[ath_85["year"] <= 2025], "p_w1_zero_loco"),
        ("TUNE <=2025 W1 Zero-LOCO (ExComb)",   ath_85[(ath_85["year"] <= 2025) & (ath_85["family"] != "Combined")], "p_w1_zero_loco"),
        ("LOCKED 2026 W1 Pre-Meet (0 LOCO)",    ath_85[ath_85["year"] == 2026], "p_w1_premeet"),
        ("LOCKED 2026 W1 Spr+Dist (0 LOCO)",    ath_85[ath_85["year"] == 2026], "p_w1_zero_loco"),
        ("FULL 194 W1 Spr+Dist (0 LOCO)",       ath_85, "p_w1_zero_loco"),
        ("FULL 194 W2 Spr+Dist (6-Fold LOCO)",  ath_85, "p_w2_loco"),
        ("EX-COMB 190 W1 Spr+Dist (0 LOCO)",    ath_85[ath_85["family"] != "Combined"], "p_w1_zero_loco"),
        ("EX-COMB 190 W2 Spr+Dist (6-Fold)",    ath_85[ath_85["family"] != "Combined"], "p_w2_loco"),
    ]:
        r = epr.evaluate_predictions(sub, col, name)
        k = ebk.evaluate_betfair_kelly(sub, p_model_col=col, p_mkt_col="closing_fair_p", ltp_col="closing_ltp", y_col="won", group_col="market_id")
        print(
            f"  {name:38s} | mkt={r['n_markets']:3d} n={r['n_runners']:4d} | "
            f"LL={r['model_ll']:.5f} vs BF {r['market_ll']:.5f} (dBF={r['delta_ll']:+.5f}, p={r['p_val']:.4f}) | "
            f"1/4K={k['kelly_roi_pct']:+5.1f}% (exB {k['ex_best_roi_pct']:+5.1f}%, cap8 {k['cap8_roi_pct']:+5.1f}%) rob={k['kelly_robust_positive']}",
            flush=True,
        )


if __name__ == "__main__":
    main()
