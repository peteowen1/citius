"""Standalone ONNXRuntime scorer for CitiusCareerNet v1 (Irregular-Time Athletics Career Transformer).

Requires only: numpy, pandas, onnxruntime (no PyTorch dependency).
Scores each athlete-discipline's strictly causal historical trajectory AND optional next-meet target
to return predicted next-race `adj_perf`, standardized `pred_z_perf`, and `pb_breakthrough_prob`.
"""
from __future__ import annotations

import argparse
import json
from pathlib import Path

import numpy as np
import onnxruntime as ort
import pandas as pd


def _sigmoid(x: np.ndarray) -> np.ndarray:
    return 1.0 / (1.0 + np.exp(-np.clip(x, -30.0, 30.0)))


def score_careers(df: pd.DataFrame, model_path: Path, meta_path: Path) -> pd.DataFrame:
    meta = json.loads(meta_path.read_text(encoding="utf-8"))
    max_len = int(meta["max_len"])
    disc_vocab = meta["disc_vocab"]
    z_stats = meta["z_stats"]

    work = df.copy()
    work["_orig_row_id"] = np.arange(len(work))
    work["date_dt"] = pd.to_datetime(work["date"])
    work["season"] = work["date_dt"].dt.year.astype(np.int32)
    work["date_ord"] = (work["date_dt"].values.astype("datetime64[D]") - np.datetime64("2015-01-01")).astype(np.int32)
    work["doy"] = work["date_dt"].dt.dayofyear.values.astype(np.float32) / 366.0
    work["sex_str"] = work["sex"].astype(str).str.upper().str[0]
    work["sex_bin"] = (work["sex_str"] == "W").astype(np.float32)
    work["disc_str"] = work["discipline"].astype(str)
    work["disc_id"] = work["disc_str"].map(disc_vocab).fillna(0).astype(np.int64)
    work["indoor"] = pd.to_numeric(work.get("indoor", 0), errors="coerce").fillna(0.0).values.astype(np.float32)
    work["alt_m"] = np.clip(pd.to_numeric(work.get("alt_m", 0), errors="coerce").fillna(0.0).values.astype(np.float32), 0, 2500) / 2500.0
    work["race_shock"] = np.clip(pd.to_numeric(work.get("race_shock", 0), errors="coerce").fillna(0.0).values.astype(np.float32), -2, 2)
    work["place"] = np.clip(pd.to_numeric(work.get("place", 8), errors="coerce").fillna(8.0).values.astype(np.float32), 1, 20) / 20.0

    # Standardize adj_perf via frozen training mean/std per (discipline, sex)
    means = np.zeros(len(work), dtype=np.float32)
    stds = np.ones(len(work), dtype=np.float32)
    known = np.zeros(len(work), dtype=bool)
    for i, (d_s, sx) in enumerate(zip(work["disc_str"].values, work["sex_str"].values)):
        st = z_stats.get(f"{d_s}|{sx}")
        if st is not None:
            means[i] = float(st["mean"])
            stds[i] = float(st["std"])
            known[i] = True
    adj_p = pd.to_numeric(work["adj_perf"], errors="coerce").values.astype(np.float32)
    work["_mean"] = means
    work["_std"] = stds
    work["_known"] = known
    work["z_perf"] = np.clip((adj_p - means) / np.maximum(stds, 1e-4), -5.0, 5.0)

    work = work.sort_values(["athlete_id", "disc_str", "date_ord", "_orig_row_id"]).reset_index(drop=True)
    car_key = work["athlete_id"].astype(str) + "|" + work["disc_str"].astype(str)
    car_ids = pd.factorize(car_key, sort=False)[0]
    n_car = int(car_ids.max()) + 1 if len(car_ids) > 0 else 0
    counts = np.bincount(car_ids)
    starts = np.zeros(n_car + 1, dtype=np.int64)
    np.cumsum(counts, out=starts[1:])

    sess = ort.InferenceSession(str(model_path), providers=["CPUExecutionProvider"])
    pred_z = np.full(len(work), np.nan, dtype=np.float32)
    pred_pb = np.full(len(work), np.nan, dtype=np.float32)

    z_a = work["z_perf"].values
    dt_a = work["date_ord"].values
    doy_a = work["doy"].values
    ind_a = work["indoor"].values
    alt_a = work["alt_m"].values
    shk_a = work["race_shock"].values
    plc_a = work["place"].values
    szn_a = work["season"].values
    sex_a = work["sex_bin"].values
    did_a = work["disc_id"].values
    kn_a = work["_known"].values

    b_x, b_d, b_rows = [], [], []

    def _flush():
        if not b_x:
            return
        B = len(b_x)
        T = max_len
        xx = np.zeros((B, T, 14), dtype=np.float32)
        dd = np.zeros((B, T), dtype=np.int64)
        for bi in range(B):
            ln = b_x[bi].shape[0]
            xx[bi, :ln] = b_x[bi]
            dd[bi, :ln] = b_d[bi]
        pz, lpb = sess.run(["pred_z_perf", "pb_logit"], {"x_seq": xx, "disc_id": dd})
        pbp = _sigmoid(lpb)
        for bi, (r_idx, t_idx) in enumerate(b_rows):
            pred_z[r_idx] = pz[bi, t_idx]
            pred_pb[r_idx] = pbp[bi, t_idx]
        b_x.clear(); b_d.clear(); b_rows.clear()

    for cid in range(n_car):
        s, e = int(starts[cid]), int(starts[cid + 1])
        if e - s < 2 or not kn_a[s] or not np.isfinite(z_a[s]):
            continue
        # Build full strictly causal feature array for steps s+1..e-1
        steps_x, steps_d, steps_r = [], [], []
        ewma = float(z_a[s])
        pb = float(z_a[s])
        sb = float(z_a[s])
        cszn = int(szn_a[s])
        for k in range(s + 1, e):
            dt_k = max(0.0, float(dt_a[k] - dt_a[k - 1]))
            pz_prev = float(z_a[k - 1]) if np.isfinite(z_a[k - 1]) else ewma
            ns = 1.0 if int(szn_a[k]) != cszn else 0.0
            sb_in = pz_prev if ns > 0.5 else sb
            steps_x.append([
                pz_prev, ewma, pb, sb_in, ewma - pb, pz_prev - ewma,
                np.log1p(min(dt_k, 730.0)) / 6.6, doy_a[k], ind_a[k], alt_a[k],
                float(shk_a[k - 1]), float(plc_a[k - 1]), ns, sex_a[k],
            ])
            steps_d.append(int(did_a[k]))
            steps_r.append(k)
            if np.isfinite(z_a[k]):
                zk = float(z_a[k])
                if int(szn_a[k]) != cszn:
                    cszn = int(szn_a[k]); sb = zk
                else:
                    sb = max(sb, zk)
                pb = max(pb, zk)
                ewma = 0.35 * zk + 0.65 * ewma
        if not steps_x:
            continue
        arr_x = np.asarray(steps_x, dtype=np.float32)
        arr_d = np.asarray(steps_d, dtype=np.int64)
        arr_r = np.asarray(steps_r, dtype=np.int64)
        ln = len(arr_x)
        if ln <= max_len:
            b_x.append(arr_x); b_d.append(arr_d); b_rows.append((arr_r, np.arange(ln)))
        else:
            b_x.append(arr_x[:max_len]); b_d.append(arr_d[:max_len]); b_rows.append((arr_r[:max_len], np.arange(max_len)))
            for j in range(max_len, ln):
                w0 = j - max_len + 1
                b_x.append(arr_x[w0 : j + 1]); b_d.append(arr_d[w0 : j + 1])
                b_rows.append((np.array([arr_r[j]]), np.array([max_len - 1])))
        if len(b_x) >= 256:
            _flush()
    _flush()

    pred_adj = pred_z * work["_std"].values + work["_mean"].values
    out = pd.DataFrame({
        "_orig_row_id": work["_orig_row_id"].values,
        "careernet_pred_z": pred_z,
        "careernet_pred_adj_perf": pred_adj,
        "careernet_pb_prob": pred_pb,
    })
    return out.sort_values("_orig_row_id").drop(columns=["_orig_row_id"]).reset_index(drop=True)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--input", required=True)
    ap.add_argument("--output", required=True)
    ap.add_argument("--model", required=True)
    ap.add_argument("--meta", required=True)
    args = ap.parse_args()

    df = pd.read_csv(args.input)
    out = score_careers(df, Path(args.model), Path(args.meta))
    out.to_csv(args.output, index=False)


if __name__ == "__main__":
    main()
