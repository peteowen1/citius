# Autoresearch Program: `citius` (Athletics & Track-and-Field OOS Loop)

Karpathy-style autonomous overnight research protocol for `C:\dev\citiusverse\citius` (oriented log-performance latent ability estimator, hierarchical context adjustments, and scaled-t Monte Carlo championship simulator).

## 1. Locked Evaluation Contract

- **Locked Holdout Population:** `2025-01-01` to `2026-11-30` top-tier **R1 finals** (`race_code %in% c("OW", "GW", "GL", "DF", "A")`, `>= 6` entrants, deterministically capped at up to 20 finals per event = `400` R1 finals / `3,753` athlete-race entries) across a balanced 20-event multi-family track and field panel (`100m`, `400m`, `110mH`/`100mH`, `800m`, `1500m`, `5000m`, `LJ`, `HJ`, `SP`, `JT`, Men and Women).
- **Strict Per-Quarter Causality:** For every holdout race in quarter `Q`, ability is estimated strictly as of `quarter_start` (`date < quarter_start` and `date >= quarter_start - 4380` days, 12-year history window per `citiusverse` rules) loaded from the sibling `citiusdata/data/athletics_corpus_store` partitioned store. Hard assertions fail the run if any historical mark has `date >= quarter_start` or `quarter_start > race_date`.
- **Live Recompute:** Runs live `citius` package code (`estimate_ability()`, `condition_prior()`, `project_ability()`, `simulate_event()`, `medal_probs()`) with `DEPLOYED` calibration (`calibration_corpus_wac_coast_0904_full2_altitude_physics_noroad_refit1031_ss080.rds`), `event_params`, and `aging.rds`.
- **Primary Metric:** Gold-win binary `log_loss` on the locked R1 finals panel (lower is better).
- **Dual-Metric Discipline (`citiusverse` rule):** Marks (`mae`, `rmse` in oriented log-perf %) and pairwise concordance (`conc`) judge an ABILITY change; Gold/Medal `log_loss`, `brier`, and `pit50` judge a SPREAD/SIMULATION change. Both are reported on every run alongside the causal last-5 marks naive baseline (`last5_ll`, `last5_mae`).
- **Market Benchmark Note:** Athletics has no historical closing betting odds archive in `citiusdata`, so `market_log_loss` and `delta_ll_vs_market` are explicitly `NA`/`null`.

## 2. Exact Command to Run

```powershell
# Run evaluation without logging (quick check)
Rscript --vanilla scripts/autoresearch/eval_oos.R

# Run evaluation and append a row to scripts/autoresearch/experiments.tsv
Rscript --vanilla scripts/autoresearch/eval_oos.R --log "<short_hypothesis_slug>"

# Only after a KEEP breakthrough is promoted to become the new reference:
Rscript --vanilla scripts/autoresearch/eval_oos.R --update-baseline --log "promote_<slug>"
```

Every run prints a standardized machine-readable line:
```text
AUTORESEARCH_RESULT: {...}
```

## 3. Strict Acceptance Gate & Keep/Revert Loop

A candidate change passes the gate (`gate_pass = true`) **ONLY IF ALL THREE** hold:
1. `delta_ll_vs_baseline < 0` (strictly lowers locked R1 Gold-win OOS `log_loss` vs `baseline_v0`).
2. `bootstrap_p_value < 0.05` (2,000-resample **race-clustered** paired bootstrap one-sided p-value vs locked `baseline_v0`).
3. `leakage_pass == true` (strict `date < r_date` checks pass, all simulated probabilities valid in `[0, 1]`).

**Additional `citiusverse` Safety Checks Before Promotion:**
- Do not promote a change that improves Gold `log_loss` solely by destroying marks `mae` or degrading pairwise concordance (`conc`), and do not hand-tune arbitrary constants without measuring them from pre-holdout data.
- Never commit to `citius` while another `citiusdata` chunked backtest arm is actively running (see `docs/reference/backtests.md` Rule #6).

**Autonomous Iteration Loop:**
1. Verify clean working tree on branch `dev` in `C:\dev\citiusverse\citius`. Never commit directly to `main`, and never edit `scripts/autoresearch/eval_oos.R` or `citiusdata/data/autoresearch_baseline_preds.rds`.
2. Pick ONE focused hypothesis from Section 4 (or a clean refinement of a prior `KEEP`).
3. Implement the edit cleanly inside `R/` (`ability.R`, `simulate.R`, `cross_event_prior.R`, `altitude.R`, `wind.R`, `peaking.R`, `rounds.R`, `thin_record.R`).
4. Run `Rscript --vanilla scripts/autoresearch/eval_oos.R --log "<hypothesis>"`.
5. Run `Rscript --vanilla -e "devtools::test()"` on any candidate passing the gate.
6. **Decision Rule:**
   - If `gate_pass == true` AND `devtools::test()` passes AND marks `mae` / `conc` show no material regression: mark `KEEP`, commit ONLY changed `R/` files + `scripts/autoresearch/experiments.tsv` via explicit-path `git add`.
   - If `gate_pass == false`: log `DISCARD` (already appended by `--log`), revert `R/` edits (`git checkout -- R/`), keep the `DISCARD` row in `scripts/autoresearch/experiments.tsv`, and move to the next hypothesis.

**Do NOT re-test already refuted hypotheses** (see `citiusverse/docs/reference/hypothesis-registry.md`): uniform calendar seasonal-phase offsets (hurt majors gold Brier +2.02%), linear per-km altitude slopes across sea-level venues, raw head-to-head overrides, blanket race-shock add-back, raw race-count momentum, or `sigma_mode = "event"` alone without peak decoupling.

## 4. Queued High-ROI Research Hypotheses (Overnight Backlog)

1. **H1 - Cross-Event Empirical Bayes Transfer Gated by Active Doublers (`cross_event_prior.R`):**
   Wire `apply_cross_event_prior()` directly into the race evaluation path with adaptive gating on athletes who have thin records in the target event (`w_total < 3`) AND strong recent evidence in an adjacent distance (`100m<->200m`, `800m<->1500m`, `1500m<->5000m`, `5000m<->10000m`), testing optimal `gamma` and `source_damp` without distorting specialists.
2. **H2 - Smooth Altitude + Wind-Legal Interaction in Sprints & Jumps (`altitude.R`, `wind.R`):**
   Air density drops with elevation (`rho(h) / rho(0)`), which reduces aerodynamic drag on both forward running speed and tailwind/headwind resistance. Test interacting the smooth air-density altitude curve (`h0 = 200m`) with legal wind (`wind` in `[-2, +2]` m/s) in `100m`, `110mH`/`100mH`, and `LJ` so high-altitude windy marks are not double-credited.
3. **H3 - Decoupled Peak Upside vs Spread Calibration (`decouple_peak` in `ability.R` & `simulate.R`):**
   `docs/incidents/sigma-does-not-track-consistency-2026-09-05.md` showed per-athlete `sigma` does not track later scatter (`r = 0.05`) yet beats event-constant sigma on medals because it carries an unmodeled upside/peak signal. Activate `decouple_peak = TRUE` so the upside signal enters `ability` cleanly while simulation spread uses well-calibrated family/event variance (`PIT50 -> 0.500`).
4. **H4 - Round-to-Final Progression & Semi-Final Form Signal (`rounds.R`, `ability.R`):**
   When an athlete contests a heat or semi-final at the SAME championship (`competition_id`) 1-3 days prior to the R1 final, compare their heat/semi mark against their coasting-adjusted prior (`coast_semis = TRUE`). Test whether a sharp same-meet semi-final residual carries high-precision championship readiness information for the final.
5. **H5 - Athlete-Specific Peaking & Post-Peak Fade Arc (`peaking.R`):**
   Flat calendar month offsets failed because athletes peak on different schedules (e.g., NCAA collegiate sprinters peak 3 weeks earlier in May and fade by July Diamond League; `p = 1.4e-10`). Model an athlete-specific peaking/fade sensitivity trait (like `s_i` in `condition_sensitivity()`) estimated strictly from prior seasons' spring-to-summer residuals.
6. **H6 - Tactical-Race Finishing Position Signal in Middle & Distance (`800m`, `1500m`, `5000m`):**
   In tactical championships (`tactical == TRUE`), absolute marks barely order the field (top 8 within 2.7s while predicted marks span 20s). Test blending a causal within-race Plackett-Luce / finishing-place rating (`plackett_luce.R`) strictly for tactical events (`800m`, `1500m`, `5000m`) to improve ordering concordance and Gold/Medal Brier without corrupting marks MAE.
7. **H7 - Field-Strength Conditional Prior Weight (`condition_prior()`):**
   `prior_weight = 0.5` is currently global across all families and evidence depths, yet `backtests.md` notes weight `1.0` hurts gold by compressing elite fields while helping thin entrants. Test making `condition_prior()` weight decay smoothly with entrant evidence (`w_total`) and field spread so deeply evidenced favorites are never over-shrunk toward the field mean.
8. **H8 - Heavy-Tail Degrees of Freedom (`df`) & Foul/No-Height Failure Modes in Technical Events (`simulate.R`):**
   In `HJ`, `LJ`, `SP`, and `JT`, discrete foul/no-height risk and asymmetric tail behavior create favorite upset risk that symmetric scaled-t draws miss. Test family-specific tail `df` and empirical technical-event failure probabilities in `simulate_event()` to sharpen `pit50` and Gold/Medal `log_loss` on jumps and throws.
9. **H9 - Venue-Specific Aerodynamic Throw Offsets (`venue.R`):**
   `hypothesis-registry.md` documented huge persistent venue aerodynamics in throws (e.g., Ramona discus `+0.0385` log-perf vs javelin `-0.0198`). Test EB-shrunk `(venue, event)` throw adjustments keyed strictly on `venue_stadium` jointly with `meet_tier` (avoiding the old `comp_name` confound).
10. **H10 - Tier-3-Class Remap Coupled with Persisted Race-Shock Refit (`context.R`):**
    Empirical checks showed Diamond League Final (`DF`) performs as top-tier (`R1`) while `B` performs mid-tier. Test updating `.tier_class()` consistently across both `result_weight()` and `race_shock` scaling so top-tier finals receive clean recency/tier weights without label mismatch.
