#!/usr/bin/env Rscript
# ==============================================================================
# scripts/autoresearch/eval_oos.R
# Locked, zero-leakage out-of-sample evaluation harness for `citius` (Athletics).
#
# Protocol:
#   - Population: ALL locked 2025-2026 R1 finals (race_code in OW/GW/GL/DF/A,
#     >= 6 entrants) from 2025-01-01 to 2026-11-30 across a balanced 20-event
#     multi-family track & field panel (sprints, hurdles, middle, distance,
#     jumps, throws; Men & Women).
#   - Strict quarterly causal cutoffs: Every R1 final in quarter Q uses ability
#     estimated strictly as of quarter_start (date < quarter_start, 12-year
#     history window) via live `citius` package functions (`estimate_ability`,
#     `condition_prior`, `project_ability`, `simulate_event`, `medal_probs`).
#     Hard assertions verify max(history_date) < quarter_start <= race_date.
#   - Dual baseline comparison:
#       1. Locked `baseline_v0` per-race predictions (paired race-clustered
#          bootstrap, 2,000 resamples, fixed seed) for strict acceptance gating.
#       2. Causal last-5 marks naive baseline on the exact same R1 races.
#       (Athletics has no historical closing betting odds archive in citiusdata,
#        so market_log_loss and delta_ll_vs_market are explicitly NA/null.)
#   - Metrics:
#     * Primary: Gold-win binary `log_loss` on locked R1 finals (lower is better)
#     * Companion: `brier`, marks `mae` (%), marks `rmse` (%), medal LL/Brier,
#       pairwise concordance, PIT 50% coverage, and delta vs last-5.
#   - Acceptance gate: `gate_pass = TRUE` ONLY IF `delta_ll_vs_baseline < 0`
#     AND `bootstrap_p_value < 0.05` AND `log_loss < best_kept_ll - 1e-9`
#     AND `leakage_pass == TRUE`.
#
# Usage:
#   Rscript scripts/autoresearch/eval_oos.R
#   Rscript scripts/autoresearch/eval_oos.R --log "<hypothesis>"
#   Rscript scripts/autoresearch/eval_oos.R --init-baseline --log "baseline_v0"
# ==============================================================================

t_start_all <- proc.time()[[3]]

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
  library(parallel)
  library(jsonlite)
})

# ---- CLI parsing -------------------------------------------------------------
args <- commandArgs(trailingOnly = TRUE)
log_hypothesis  <- NULL
init_baseline   <- FALSE
update_baseline <- FALSE
quiet_mode      <- FALSE

i <- 1L
while (i <= length(args)) {
  a <- args[[i]]
  if (a == "--log" && i < length(args)) {
    log_hypothesis <- args[[i + 1L]]
    i <- i + 2L
  } else if (grepl("^--log=", a)) {
    log_hypothesis <- sub("^--log=", "", a)
    i <- i + 1L
  } else if (a == "--init-baseline") {
    init_baseline <- TRUE
    i <- i + 1L
  } else if (a == "--update-baseline") {
    update_baseline <- TRUE
    i <- i + 1L
  } else if (a == "--quiet") {
    quiet_mode <- TRUE
    i <- i + 1L
  } else {
    i <- i + 1L
  }
}

pkg_root <- if (file.exists("DESCRIPTION")) normalizePath(".", winslash = "/") else "C:/dev/citiusverse/citius"
devtools::load_all(pkg_root, quiet = TRUE)

citiusdata_root <- Sys.getenv("CITIUS_DATA_ROOT", "")
if (!nzchar(citiusdata_root)) {
  cand_roots <- c(
    file.path(dirname(pkg_root), "citiusdata"),
    "C:/dev/citiusverse/citiusdata"
  )
  citiusdata_root <- cand_roots[dir.exists(cand_roots)][1L]
}
if (is.na(citiusdata_root) || !dir.exists(citiusdata_root)) {
  stop("Could not locate sibling citiusdata directory; set CITIUS_DATA_ROOT.")
}

data_dir  <- file.path(citiusdata_root, "data")
ar_dir    <- file.path(pkg_root, "scripts/autoresearch")
tsv_path  <- file.path(ar_dir, "experiments.tsv")
base_path <- file.path(data_dir, "autoresearch_baseline_preds.rds")

source(file.path(citiusdata_root, "scripts", "_deployed.R"))

HOLDOUT_START <- as.Date("2025-01-01")
HOLDOUT_END   <- as.Date("2026-11-30")
HISTORY_DAYS  <- as.integer(DEPLOYED$history_days %||% 4380L)
N_SIMS        <- 3000L
BOOT_REPS     <- 2000L
BOOT_SEED     <- 20261215L
R1_CODES      <- c("OW", "GW", "GL", "DF", "A")
MAX_RACES_EV  <- 20L

say <- function(...) {
  if (!quiet_mode) cat(sprintf(...), "\n", sep = "")
}

git_sha <- tryCatch(
  trimws(system2("git", c("-C", pkg_root, "rev-parse", "--short", "HEAD"), stdout = TRUE, stderr = FALSE)[1L]),
  error = function(e) "unknown"
)
if (length(git_sha) == 0L || is.na(git_sha) || !nzchar(git_sha)) git_sha <- "unknown"

# ---- 1. Define locked 20-event multi-family panel ----------------------------
store <- file.path(data_dir, DEPLOYED$history_store)
ds_names <- names(arrow::open_dataset(store))
want_cols <- intersect(
  c("athlete_id", "event_id", "date", "perf", "mark", "age", "round",
    "race_code", "meet_tier", "competition_id", "race_key", "alt_m",
    "wind", "indoor", "place"),
  ds_names
)

panel_events <- c(
  "AT-100Metres-M", "AT-100Metres-W", "AT-400Metres-M", "AT-400Metres-W",
  "AT-110MetresHurdles-M", "AT-100MetresHurdles-W",
  "AT-800Metres-M", "AT-800Metres-W", "AT-1500Metres-M", "AT-1500Metres-W",
  "AT-5000Metres-M", "AT-5000Metres-W",
  "AT-LongJump-M", "AT-LongJump-W", "AT-HighJump-M", "AT-HighJump-W",
  "AT-ShotPut-M", "AT-ShotPut-W", "AT-JavelinThrow-M", "AT-JavelinThrow-W"
)
ev_dirs <- basename(list.dirs(store, recursive = FALSE))
all_ev  <- sub("^event_id=", "", grep("^event_id=", ev_dirs, value = TRUE))
panel_events <- intersect(panel_events, all_ev)
stopifnot(length(panel_events) >= 10L)

# Worker function: processes a single event end-to-end with strict quarterly cutoffs
score_event_worker <- function(ev_idx) {
  ev_id <- panel_events[ev_idx]
  x <- as.data.table(read_results_store(
    store,
    events = ev_id,
    from = as.Date("2013-01-01"),
    to = HOLDOUT_END,
    columns = want_cols
  ))
  if (!nrow(x)) return(list(dt = NULL, conc_hits = 0, conc_tot = 0, leakage_ok = TRUE))

  x <- suppressMessages(flag_implausible(x))
  x <- x[!is.na(perf) & is.finite(perf) & !is.na(date)]
  x[, athlete_id := as.character(athlete_id)]
  x[, date := as.Date(date)]

  # Identify locked 2025-2026 R1 finals with >= 6 unique entrants
  tp <- x[date >= HOLDOUT_START & date <= HOLDOUT_END & !is.na(race_key)]
  if (!nrow(tp)) return(list(dt = NULL, conc_hits = 0, conc_tot = 0, leakage_ok = TRUE))
  if ("race_code" %in% names(tp)) {
    tp <- tp[race_code %in% R1_CODES]
  } else if ("meet_tier" %in% names(tp)) {
    tp <- tp[meet_tier %in% c("M1", "T1")]
  }
  is_fin <- grepl("final", tolower(tp$round)) & !grepl("semi|quarter", tolower(tp$round))
  tp <- tp[is_fin]
  tp <- unique(tp, by = c("race_key", "athlete_id"))
  tp[, n_field := .N, by = race_key]
  tp <- tp[n_field >= 6L]
  if (!nrow(tp)) return(list(dt = NULL, conc_hits = 0, conc_tot = 0, leakage_ok = TRUE))

  race_meta <- unique(tp[, .(race_key, date, n_field)])
  setorder(race_meta, date, race_key)
  if (nrow(race_meta) > MAX_RACES_EV) race_meta <- race_meta[seq_len(MAX_RACES_EV)]

  # Quarter start for strict causal cutoff (every race in Q uses date < q_start)
  q_mon <- ((as.integer(format(race_meta$date, "%m")) - 1L) %/% 3L) * 3L + 1L
  race_meta[, q_start := as.Date(sprintf("%s-%02d-01", format(date, "%Y"), q_mon))]

  hl_ev  <- if (!is.null(ev_params) && ev_id %in% ev_params$event_id) ev_params[event_id == ev_id]$half_life[1L] else DEPLOYED$half_life
  rhl_ev <- if (!is.null(ev_params) && ev_id %in% ev_params$event_id) ev_params[event_id == ev_id]$races_half_life[1L] else Inf
  cs_ev  <- if (!is.null(ev_params) && ev_id %in% ev_params$event_id) ev_params[event_id == ev_id]$context_scale[1L] else 1.0
  tt_ev  <- if (!is.null(ev_params) && ev_id %in% ev_params$event_id) ev_params[event_id == ev_id]$trim_tactical[1L] else 0.25

  sig_ev <- ev_sigma_map[[ev_id]]
  if (is.null(sig_ev) || !is.finite(sig_ev) || sig_ev <= 0) sig_ev <- 0.02

  leakage_ok <- TRUE
  out_rows   <- list()
  c_hits     <- 0
  c_tot      <- 0

  for (qs in sort(unique(race_meta$q_start))) {
    q_date <- as.Date(qs, origin = "1970-01-01")
    rm_q   <- race_meta[q_start == q_date]
    rks_q  <- rm_q$race_key
    tp_q   <- tp[race_key %in% rks_q]
    ents_q <- unique(tp_q$athlete_id)

    hist_q <- x[date < q_date & date >= (q_date - HISTORY_DAYS)]
    if (nrow(hist_q) < 100L) next

    # Hard leakage assertion: strictly prior marks only
    if (max(hist_q$date) >= q_date || min(rm_q$date) < q_date) {
      leakage_ok <- FALSE
      stop(sprintf("LEAKAGE DETECTED in %s quarter %s", ev_id, as.character(q_date)))
    }

    ab_q <- tryCatch(
      suppressWarnings(estimate_ability(
        hist_q,
        as_of = q_date,
        half_life = hl_ev,
        races_half_life = rhl_ev,
        context_scale = cs_ev,
        trim_tactical = tt_ev,
        calibration = cal_dep,
        min_results = 1L,
        only = ents_q,
        adjust_race = adj_race
      )),
      error = function(e) NULL
    )
    if (is.null(ab_q) || !nrow(ab_q)) next

    # Causal last-5 marks for all entrants in this quarter
    h_ent <- hist_q[athlete_id %in% ents_q]
    setorder(h_ent, athlete_id, -date)
    l5_q <- h_ent[, .(l5_mean = mean(head(perf, 5L), na.rm = TRUE)), by = athlete_id]

    for (ri in seq_len(nrow(rm_q))) {
      rk     <- rm_q$race_key[ri]
      r_date <- rm_q$date[ri]
      ent_r  <- tp_q[race_key == rk]
      ab_e   <- ab_q[athlete_id %in% ent_r$athlete_id]
      if (nrow(ab_e) < 5L) next

      ent_m <- ent_r[athlete_id %in% ab_e$athlete_id]
      ent_m[, actual_rank := frank(-perf, ties.method = "min")]
      ab_e <- merge(ab_e, ent_m[, .(athlete_id, actual_perf = perf, actual_rank)], by = "athlete_id")
      if (nrow(ab_e) < 5L) next

      ab_e <- tryCatch(condition_prior(ab_e, weight = prior_w), error = function(e) ab_e)
      if (!is.null(aging_curve)) {
        ab_e <- tryCatch(
          project_ability(ab_e, aging_curve, method = "hybrid_ou_age", as_of = r_date),
          error = function(e) ab_e
        )
      }

      sim_seed <- BOOT_SEED + ev_idx * 1000L + ri
      sim <- tryCatch(
        simulate_event(
          ab_e,
          n_sims = N_SIMS,
          calibration = cal_dep,
          context = race_ctx,
          seed = sim_seed
        ),
        error = function(e) NULL
      )
      if (is.null(sim)) next

      mp <- medal_probs(sim)
      m <- merge(mp, ab_e[, .(athlete_id, ability, actual_perf, actual_rank)], by = "athlete_id")
      m <- merge(m, l5_q, by = "athlete_id", all.x = TRUE)
      m[is.na(l5_mean), l5_mean := mean(m$l5_mean, na.rm = TRUE)]

      nf <- nrow(m)
      set.seed(sim_seed + 50000L)
      draws_l5 <- matrix(stats::rnorm(N_SIMS * nf, mean = rep(m$l5_mean, each = N_SIMS), sd = sig_ev),
                         nrow = N_SIMS, ncol = nf)
      win_idx_l5 <- max.col(draws_l5, ties.method = "random")
      p_gold_l5  <- tabulate(win_idx_l5, nbins = nf) / N_SIMS

      m[, `:=`(
        race_key   = rk,
        event_id   = ev_id,
        date       = r_date,
        q_start    = q_date,
        n_field    = nf,
        won_gold   = as.integer(actual_rank == 1L),
        won_medal  = as.integer(actual_rank <= 3L),
        p_gold_l5  = p_gold_l5,
        pit        = vapply(seq_len(nf), function(k) {
          mean(sim$perf[, m$athlete_id[k]] <= m$actual_perf[k])
        }, numeric(1L))
      )]

      for (a_i in seq_len(nf - 1L)) {
        for (b_i in (a_i + 1L):nf) {
          if (m$actual_rank[a_i] != m$actual_rank[b_i]) {
            c_tot <- c_tot + 1
            ok_ord <- (m$actual_rank[a_i] < m$actual_rank[b_i] && m$ability[a_i] > m$ability[b_i]) ||
                      (m$actual_rank[b_i] < m$actual_rank[a_i] && m$ability[b_i] > m$ability[a_i])
            if (ok_ord) c_hits <- c_hits + 1
          }
        }
      }

      out_rows[[length(out_rows) + 1L]] <- m
    }
  }

  list(
    dt = if (length(out_rows)) rbindlist(out_rows, fill = TRUE) else NULL,
    conc_hits = c_hits,
    conc_tot = c_tot,
    leakage_ok = leakage_ok
  )
}

# ---- 2. Run parallel event evaluation across 5 workers -----------------------
n_phys <- parallel::detectCores(logical = FALSE)
if (is.na(n_phys) || n_phys < 1L) n_phys <- 2L
n_cores <- max(1L, min(5L, n_phys - 1L))

say("[citius autoresearch] Scoring %d events (locked 2025-2026 R1 finals) on %d workers...",
    length(panel_events), n_cores)

if (n_cores > 1L) {
  cl <- parallel::makeCluster(n_cores)
  on.exit(try(parallel::stopCluster(cl), silent = TRUE), add = TRUE)
  parallel::clusterExport(
    cl,
    c("pkg_root", "citiusdata_root", "data_dir", "store", "want_cols",
      "panel_events", "HOLDOUT_START", "HOLDOUT_END", "HISTORY_DAYS",
      "N_SIMS", "BOOT_SEED", "R1_CODES", "MAX_RACES_EV", "score_event_worker"),
    envir = environment()
  )
  parallel::clusterEvalQ(cl, {
    suppressPackageStartupMessages({
      library(arrow)
      library(data.table)
      data.table::setDTthreads(1L)
      devtools::load_all(pkg_root, quiet = TRUE)
    })
    source(file.path(citiusdata_root, "scripts", "_deployed.R"))
    cal_dep     <- deployed_calibration(data_dir)
    ev_params   <- tryCatch(suppressMessages(deployed_event_params(data_dir)), error = function(e) NULL)
    aging_curve <- tryCatch(deployed_aging(data_dir), error = function(e) NULL)
    race_ctx    <- tryCatch(deployed_race_context("final"), error = function(e) NULL)
    prior_w     <- if (!is.null(DEPLOYED$prior_weight)) DEPLOYED$prior_weight else 0.5
    adj_race    <- isTRUE(DEPLOYED$adjust_race)
    ev_sigma_map <- list()
    if (!is.null(cal_dep$events) && all(c("event_id", "sigma_within") %in% names(cal_dep$events))) {
      ev_sigma_map <- stats::setNames(as.numeric(cal_dep$events$sigma_within), as.character(cal_dep$events$event_id))
    }
    NULL
  })
  parts <- parallel::parLapplyLB(cl, seq_along(panel_events), score_event_worker)
  parallel::stopCluster(cl)
  on.exit(NULL)
} else {
  cal_dep     <- deployed_calibration(data_dir)
  ev_params   <- tryCatch(suppressMessages(deployed_event_params(data_dir)), error = function(e) NULL)
  aging_curve <- tryCatch(deployed_aging(data_dir), error = function(e) NULL)
  race_ctx    <- tryCatch(deployed_race_context("final"), error = function(e) NULL)
  prior_w     <- if (!is.null(DEPLOYED$prior_weight)) DEPLOYED$prior_weight else 0.5
  adj_race    <- isTRUE(DEPLOYED$adjust_race)
  ev_sigma_map <- list()
  if (!is.null(cal_dep$events) && all(c("event_id", "sigma_within") %in% names(cal_dep$events))) {
    ev_sigma_map <- stats::setNames(as.numeric(cal_dep$events$sigma_within), as.character(cal_dep$events$event_id))
  }
  parts <- lapply(seq_along(panel_events), score_event_worker)
}

dt_list <- Filter(Negate(is.null), lapply(parts, `[[`, "dt"))
if (!length(dt_list)) stop("No R1 holdout races scored.")
dt <- rbindlist(dt_list, fill = TRUE)
setorder(dt, race_key, athlete_id)

conc_hits    <- sum(vapply(parts, `[[`, numeric(1L), "conc_hits"))
conc_tot     <- sum(vapply(parts, `[[`, numeric(1L), "conc_tot"))
leakage_pass <- all(vapply(parts, `[[`, logical(1L), "leakage_ok"))

if (any(!is.finite(dt$p_gold)) || any(dt$p_gold < 0) || any(dt$p_gold > 1)) leakage_pass <- FALSE
if (min(dt$date) < HOLDOUT_START) leakage_pass <- FALSE
if (any(dt$q_start > dt$date)) leakage_pass <- FALSE

clip <- function(p) pmin(1 - 1e-4, pmax(1e-4, p))
dt[, `:=`(
  ll_gold      = -(won_gold * log(clip(p_gold)) + (1 - won_gold) * log(clip(1 - p_gold))),
  ll_medal     = -(won_medal * log(clip(p_medal)) + (1 - won_medal) * log(clip(1 - p_medal))),
  ll_gold_l5   = -(won_gold * log(clip(p_gold_l5)) + (1 - won_gold) * log(clip(1 - p_gold_l5))),
  brier_gold   = (won_gold - p_gold)^2,
  brier_medal  = (won_medal - p_medal)^2,
  abs_err_pct  = 100 * abs(actual_perf - ability),
  sq_err_pct   = (100 * (actual_perf - ability))^2,
  l5_abs_pct   = 100 * abs(actual_perf - l5_mean)
)]

paired_cluster_boot_p <- function(diff_v, n_boot = BOOT_REPS, seed = BOOT_SEED) {
  diff_v <- diff_v[is.finite(diff_v)]
  n <- length(diff_v)
  if (n < 5L || all(abs(diff_v) < 1e-12)) return(1.0)
  set.seed(seed)
  idx_mat <- matrix(sample.int(n, n * n_boot, replace = TRUE), nrow = n, ncol = n_boot)
  boot_means <- colMeans(matrix(diff_v[idx_mat], nrow = n, ncol = n_boot))
  (sum(boot_means >= 0) + 1.0) / (n_boot + 1.0)
}

get_best_kept_ll <- function(tsv_file, fallback_ll) {
  best_ll <- if (is.finite(fallback_ll)) as.numeric(fallback_ll) else Inf
  if (!file.exists(tsv_file)) return(best_ll)
  fsize <- file.info(tsv_file)$size
  if (is.na(fsize) || fsize <= 0) return(best_ll)
  dt_prev <- tryCatch(
    utils::read.delim(tsv_file, sep = "\t", stringsAsFactors = FALSE,
                      quote = "", comment.char = "", check.names = FALSE),
    error = function(e) NULL
  )
  if (is.null(dt_prev) || !nrow(dt_prev) || !all(c("status", "log_loss") %in% names(dt_prev))) {
    return(best_ll)
  }
  st <- toupper(trimws(as.character(dt_prev$status)))
  ll <- suppressWarnings(as.numeric(dt_prev$log_loss))
  kept <- ll[st %in% c("BASELINE", "KEEP") & is.finite(ll)]
  if (length(kept) > 0L) best_ll <- min(best_ll, min(kept))
  best_ll
}

oos_n       <- nrow(dt)
n_races     <- uniqueN(dt$race_key)
log_loss    <- mean(dt$ll_gold)
brier       <- mean(dt$brier_gold)
mae_pct     <- mean(dt$abs_err_pct)
rmse_pct    <- sqrt(mean(dt$sq_err_pct))
medal_ll    <- mean(dt$ll_medal)
medal_brier <- mean(dt$brier_medal)
last5_ll    <- mean(dt$ll_gold_l5)
last5_mae   <- mean(dt$l5_abs_pct)
conc        <- conc_hits / max(conc_tot, 1)
pit_50      <- mean(dt$pit >= 0.25 & dt$pit <= 0.75)

# ---- 3. Compare against locked baseline_v0 (race-clustered bootstrap) --------
if (init_baseline || update_baseline || !file.exists(base_path)) {
  base_save <- dt[, .(race_key, athlete_id, won_gold, p_baseline = p_gold, ll_baseline = ll_gold,
                      mae_baseline = abs_err_pct)]
  saveRDS(base_save, base_path)
}

base_dt <- as.data.table(readRDS(base_path))
cmp <- merge(
  dt[, .(race_key, athlete_id, ll_gold, abs_err_pct)],
  base_dt[, .(race_key, athlete_id, ll_baseline, mae_baseline)],
  by = c("race_key", "athlete_id")
)
if (nrow(cmp) != oos_n) {
  stop(sprintf("Baseline alignment mismatch: current oos_n=%d vs baseline matched=%d", oos_n, nrow(cmp)))
}

baseline_log_loss    <- mean(cmp$ll_baseline)
delta_ll_vs_baseline <- log_loss - baseline_log_loss
race_cmp <- cmp[, .(ll_mod = mean(ll_gold), ll_base = mean(ll_baseline)), by = race_key]
bootstrap_p_value <- paired_cluster_boot_p(race_cmp$ll_mod - race_cmp$ll_base)

best_kept_ll         <- get_best_kept_ll(tsv_path, baseline_log_loss)
delta_ll_vs_champion <- log_loss - best_kept_ll
if (abs(delta_ll_vs_champion) < 1e-12) delta_ll_vs_champion <- 0.0
beats_champion       <- is.finite(log_loss) && is.finite(best_kept_ll) &&
  (round(log_loss, 6L) < round(best_kept_ll, 6L) - 1e-9)

gate_pass <- isTRUE(leakage_pass) &&
  is.finite(delta_ll_vs_baseline) && (delta_ll_vs_baseline < 0) &&
  is.finite(bootstrap_p_value) && (bootstrap_p_value < 0.05) &&
  beats_champion

is_baseline_run <- isTRUE(init_baseline) || (!is.null(log_hypothesis) && identical(log_hypothesis, "baseline_v0"))
status_str <- if (is_baseline_run) "BASELINE" else if (gate_pass) "KEEP" else "DISCARD"

runtime_sec <- round(proc.time()[[3]] - t_start_all, 2)
ts_utc      <- format(as.POSIXct(Sys.time(), tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ")
holdout_lbl <- sprintf("%s..%s (%d R1 finals)", as.character(min(dt$date)), as.character(max(dt$date)), n_races)
notes_str   <- sprintf(
  "races=%d events=%d | medal_ll=%.5f medal_brier=%.5f | conc=%.4f pit50=%.3f | last5_ll=%.5f (dLL=%+.5f) last5_mae=%.3f%% | champ=%.6f dChamp=%+.6f",
  n_races, uniqueN(dt$event_id), medal_ll, medal_brier, conc, pit_50,
  last5_ll, log_loss - last5_ll, last5_mae, best_kept_ll, delta_ll_vs_champion
)

res_obj <- list(
  repo                 = "citius",
  sport                = "athletics",
  timestamp_utc        = ts_utc,
  git_sha              = git_sha,
  hypothesis           = if (is.null(log_hypothesis)) "ad_hoc_eval" else log_hypothesis,
  holdout_period       = holdout_lbl,
  primary_metric       = "log_loss",
  log_loss             = round(log_loss, 6),
  brier                = round(brier, 6),
  mae                  = round(mae_pct, 6),
  rmse                 = round(rmse_pct, 6),
  market_log_loss      = NA_real_,
  delta_ll_vs_market   = NA_real_,
  baseline_log_loss    = round(baseline_log_loss, 6),
  delta_ll_vs_baseline = round(delta_ll_vs_baseline, 6),
  best_kept_ll         = round(best_kept_ll, 6),
  delta_ll_vs_champion = round(delta_ll_vs_champion, 6),
  bootstrap_p_value    = round(bootstrap_p_value, 6),
  market_p_value       = NA_real_,
  oos_n                = as.integer(oos_n),
  leakage_pass         = isTRUE(leakage_pass),
  gate_pass            = isTRUE(gate_pass),
  status               = status_str,
  runtime_sec          = runtime_sec,
  notes                = notes_str
)

# ---- 4. Append to experiments.tsv if --log passed ----------------------------
if (!is.null(log_hypothesis)) {
  dir.create(ar_dir, recursive = TRUE, showWarnings = FALSE)
  header <- paste(
    c("timestamp_utc", "git_sha", "hypothesis", "status", "gate_pass",
      "primary_metric", "log_loss", "brier", "mae", "rmse",
      "market_log_loss", "delta_ll_vs_market", "delta_ll_vs_baseline",
      "bootstrap_p_value", "oos_n", "runtime_sec", "notes"),
    collapse = "\t"
  )
  if (!file.exists(tsv_path) || file.info(tsv_path)$size == 0L) {
    writeLines(header, tsv_path, useBytes = TRUE)
  }
  clean_field <- function(x) gsub("[\t\r\n]+", " ", as.character(x))
  fmt_num <- function(x, digits = 6L) if (is.na(x) || !is.finite(x)) "NA" else sprintf(paste0("%.", digits, "f"), x)
  row_line <- paste(
    c(
      ts_utc,
      git_sha,
      clean_field(log_hypothesis),
      status_str,
      tolower(as.character(isTRUE(gate_pass))),
      "log_loss",
      fmt_num(log_loss, 6L),
      fmt_num(brier, 6L),
      fmt_num(mae_pct, 6L),
      fmt_num(rmse_pct, 6L),
      "NA",
      "NA",
      fmt_num(delta_ll_vs_baseline, 6L),
      fmt_num(bootstrap_p_value, 6L),
      as.character(as.integer(oos_n)),
      fmt_num(runtime_sec, 2L),
      clean_field(notes_str)
    ),
    collapse = "\t"
  )
  con <- file(tsv_path, open = "ab")
  writeLines(row_line, con, useBytes = TRUE)
  close(con)
}

say("------------------------------------------------------------------------")
say("CITIUS LOCKED OOS (%s, n=%d athlete-race entries)", holdout_lbl, oos_n)
say("  Gold LL/Brier : %.6f / %.6f  (Medal: %.5f / %.5f)", log_loss, brier, medal_ll, medal_brier)
say("  Marks MAE/RMSE: %.4f%% / %.4f%%  (Last-5 MAE: %.4f%% | Conc: %.4f | PIT50: %.3f)",
    mae_pct, rmse_pct, last5_mae, conc, pit_50)
say("  vs Last-5 LL  : %.6f  (dLL vs last5: %+.6f)", last5_ll, log_loss - last5_ll)
say("  vs Baseline v0: %.6f  (dLL vs base: %+.6f, champ: %.6f, dChamp: %+.6f, boot p=%.4f)",
    baseline_log_loss, delta_ll_vs_baseline, best_kept_ll, delta_ll_vs_champion, bootstrap_p_value)
say("  Leakage / Gate: leakage_pass=%s | gate_pass=%s | status=%s | %.2fs",
    tolower(as.character(leakage_pass)), tolower(as.character(gate_pass)), status_str, runtime_sec)
say("------------------------------------------------------------------------")

cat("AUTORESEARCH_RESULT: ", jsonlite::toJSON(res_obj, auto_unbox = TRUE, na = "null", digits = 6), "\n", sep = "")
