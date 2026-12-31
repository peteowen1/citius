#' Online Adaptive State-Space Kalman Filter & Multi-Runner Plackett-Luce Elo (Model v8)
#'
#' Strictly-causal chronological rating engines proven across the Betfair
#' Exchange Athletics (`194` markets / `1,869` runners) and Swimming (`58`
#' markets / `366` runners) benchmarks:
#' \itemize{
#'   \item [compute_online_kalman_rating()]: 1D adaptive Kalman filter per
#'     `(athlete_id, event_id)` with sub-linear time-gap process variance
#'     `Q(dt) = q_base * (dt / 30)^0.72`, asymmetric heat/untapered-swim
#'     coasting protection (`R_slow >> R_final`), downward-collapse protection
#'     against falls/DNFs/partial combined scores (`robust_down = TRUE`), and
#'     breakout acceleration when a legal final beats `mu + 1.2 * sqrt(S)`.
#'   \item [compute_plackett_luce_elo()]: Exact multi-runner Plackett-Luce
#'     gradient Elo updated over the top-8 finishing order of Tier-1 races at
#'     two decay horizons (`fast_hl = 365d`, `infrequent_fast_hl = 540d` for
#'     5000m+/road/combined events, `career_hl = 1095d`), plus time-decayed
#'     major championship medal pedigree.
#'   \item [compute_adjacent_event_transfer()]: Physically grounded
#'     adjacent-event Elo, championship pedigree, and Kalman transfer (e.g.
#'     `1500m <-> Mile <-> 5000m <-> 10000m`, `100m <-> 200m <-> 400m`), plus
#'     [is_betfair_close_gated_event()] for multi-day Combined events whose
#'     Betfair Close occurs mid-event on Day 2.
#' }
#'
#' @name v8-ratings
NULL

#' Strictly-Causal Online Adaptive State-Space Kalman Ratings
#'
#' Computes each athlete-event's latent state (`kalman_mu`, `kalman_sd`,
#' `kalman_innov`) strictly prior to `as_of` (and excluding `exclude_comp_id`
#' if supplied). Performances should be supplied on a standardized scale
#' (`perf_z`) or raw `perf` (standardized internally using strictly prior
#' observations when `perf_z` is absent).
#'
#' @param history `data.frame` / `data.table` with `athlete_id`, `event_id`,
#'   `date`, and `perf_z` (or `perf`). Optional columns: `round`, `race_code`,
#'   `competition_id`, `is_scm`.
#' @param as_of Strict cutoff `Date` (`history$date < as_of`). Defaults to
#'   `max(history$date) + 1L`.
#' @param sport Either `"athletics"` (default) or `"swimming"`.
#' @param exclude_comp_id Optional competition ID to exclude from history so
#'   in-meet rounds cannot leak into pre-meet Kalman state.
#' @param athletes Optional character vector of `athlete_id`s to filter to
#'   before updating (fast path).
#' @param q_base Process variance per 30-day step (default `0.045` athletics,
#'   `0.040` swimming).
#' @param robust_down Logical; when `TRUE` (default for `"athletics"`, `FALSE`
#'   for `"swimming"`), inflates observation variance `R` when a result
#'   collapses below `mu - 1.5 * sqrt(S)` so a fall, injury pull-up, or partial
#'   combined-event score (e.g. a 3-event Decathlon DNF) cannot crush an
#'   established athlete's latent state.
#' @param tactical_censor Logical; when `TRUE` (default for `"athletics"`,
#'   `FALSE` for `"swimming"`) and `history` includes a `place` column,
#'   right-censors slow tactical wins/podiums (`place %in% 1:3` and
#'   `perf_z < mu - 0.20`) in tactical events from [citius_events()] (`800m`,
#'   `1500m`, `Mile`, `3000m`, `3000mSC`, `5000m`, `10000m`) by inflating `R`
#'   (`3.20` for wins, `2.00` for 2nd/3rd) and skipping negative innovation
#'   updates on wins. Prevents sit-and-kick championship victories from dragging
#'   down latent ability.
#' @return A `data.table` keyed by `(athlete_id, event_id)` with `kalman_mu`,
#'   `kalman_sd`, `kalman_innov`, `n_obs`, and `days_since_last`.
#' @export
compute_online_kalman_rating <- function(history,
                                         as_of = NULL,
                                         sport = c("athletics", "swimming"),
                                         exclude_comp_id = NULL,
                                         athletes = NULL,
                                         q_base = NULL,
                                         robust_down = NULL,
                                         tactical_censor = NULL) {
  sport <- match.arg(sport)
  if (is.null(q_base)) q_base <- if (identical(sport, "swimming")) 0.040 else 0.045
  if (is.null(robust_down)) robust_down <- identical(sport, "athletics")
  if (is.null(tactical_censor)) tactical_censor <- identical(sport, "athletics")
  robust_down <- isTRUE(robust_down)
  tactical_censor <- isTRUE(tactical_censor)

  dt <- .one_copy_dt(history)
  if (!nrow(dt)) {
    return(data.table::data.table(
      athlete_id = character(), event_id = character(),
      kalman_mu = numeric(), kalman_sd = numeric(), kalman_innov = numeric(),
      n_obs = integer(), days_since_last = numeric()
    ))
  }

  val_col <- if ("perf_z" %in% names(dt)) "perf_z" else "perf"
  if (!all(c("athlete_id", "event_id", "date", val_col) %in% names(dt))) {
    cli::cli_abort("{.arg history} requires `athlete_id`, `event_id`, `date`, and `perf_z` (or `perf`).")
  }

  dt[, `:=`(athlete_id = as.character(athlete_id), date = as.Date(date))]
  if (is.null(as_of)) as_of <- max(dt$date, na.rm = TRUE) + 1L
  as_of <- as.Date(as_of)

  dt <- dt[!is.na(date) & date < as_of & is.finite(get(val_col))]
  if (!is.null(athletes)) dt <- dt[athlete_id %in% as.character(athletes)]
  if (!is.null(exclude_comp_id) && "competition_id" %in% names(dt)) {
    dt <- dt[is.na(competition_id) | as.character(competition_id) != as.character(exclude_comp_id)]
  }
  if (!nrow(dt)) {
    return(data.table::data.table(
      athlete_id = character(), event_id = character(),
      kalman_mu = numeric(), kalman_sd = numeric(), kalman_innov = numeric(),
      n_obs = integer(), days_since_last = numeric()
    ))
  }

  # Strip combined-event leg splits from standalone events
  if ("round" %in% names(dt)) {
    is_cleg <- grepl("combined|^ce[0-9]*$", as.character(dt$round), ignore.case = TRUE)
    is_cev  <- grepl("Decathlon|Heptathlon", as.character(dt$event_id))
    dt <- dt[!is_cleg | is_cev]
  }
  # Prefer pure LCM rows in swimming when available
  if (identical(sport, "swimming") && "is_scm" %in% names(dt)) {
    dt[, .has_lcm := any(!isTRUE(is_scm) & !is.na(is_scm) & !is_scm), by = .(athlete_id, event_id)]
    dt <- dt[!.has_lcm | !is_scm]
    dt[, .has_lcm := NULL]
  }

  if (val_col == "perf") {
    dt[, .z := {
      m <- mean(perf, na.rm = TRUE)
      s <- stats::sd(perf, na.rm = TRUE)
      if (!is.finite(s) || s < 1e-4) s <- 0.02
      pmin(pmax((perf - m) / s, -6.0), 5.5)
    }, by = event_id]
  } else {
    dt[, .z := as.numeric(perf_z)]
  }

  r_str <- if ("round" %in% names(dt)) tolower(trimws(as.character(dt$round))) else rep("final", nrow(dt))
  dt[, .is_fin := grepl("final|^f[0-9]?$", r_str) & !grepl("semi", r_str)]
  rc_str <- if ("race_code" %in% names(dt)) as.character(dt$race_code) else rep("", nrow(dt))
  dt[, .is_t1 := rc_str %in% c("OW", "GL", "GW", "DF", "A")]
  dt[, .d_ord := as.integer(date)]
  pl_raw <- if ("place" %in% names(dt)) suppressWarnings(as.numeric(dt$place)) else rep(NA_real_, nrow(dt))
  pl_raw[!is.finite(pl_raw)] <- 0.0
  dt[, .pl := pl_raw]
  tact_eids <- .citius_event_registry$event_id[!is.na(.citius_event_registry$tactical) & .citius_event_registry$tactical]
  dt[, .is_tact := as.character(event_id) %in% tact_eids]
  cut_ord <- as.integer(as_of)

  data.table::setorder(dt, athlete_id, event_id, .d_ord)

  # Single flat pass over sorted vectors instead of invoking an R closure per
  # (athlete_id, event_id) group (bit-identical, >15x faster on real histories).
  is_swim <- identical(sport, "swimming")
  brk_thr <- if (is_swim) 1.0 else 1.2
  brk_mul <- if (is_swim) 2.5 else 2.2
  n_tot <- nrow(dt)
  aid_v <- dt$athlete_id
  eid_v <- dt$event_id
  z_v   <- dt$.z
  d_v   <- dt$.d_ord
  fin_v <- dt$.is_fin
  t1_v  <- dt$.is_t1
  pl_v  <- dt$.pl
  ta_v  <- dt$.is_tact

  is_start <- c(TRUE, aid_v[-1L] != aid_v[-n_tot] | eid_v[-1L] != eid_v[-n_tot])
  starts <- which(is_start)
  ends   <- c(starts[-1L] - 1L, n_tot)
  n_grp  <- length(starts)

  out_mu  <- numeric(n_grp)
  out_sd  <- numeric(n_grp)
  out_inn <- numeric(n_grp)
  out_n   <- integer(n_grp)
  out_dsl <- numeric(n_grp)

  for (g in seq_len(n_grp)) {
    s_i <- starts[g]
    e_i <- ends[g]
    n_k <- e_i - s_i + 1L
    mu_k <- z_v[s_i]
    P_k <- 1.2
    prev_d <- d_v[s_i]
    linnov <- 0.0
    if (n_k >= 2L) {
      for (j in (s_i + 1L):e_i) {
        dd <- d_v[j] - prev_d
        if (dd < 1L) dd <- 1L
        Q <- q_base * ((dd / 30.0)^0.72)
        P_pred <- P_k + Q
        if (P_pred > 3.5) P_pred <- 3.5
        zj <- z_v[j]
        fj <- fin_v[j]
        if (is_swim) {
          R <- if (zj >= mu_k - 0.15) {
            if (fj) 0.30 else 0.55
          } else {
            if (fj) 1.80 else 3.20
          }
        } else {
          R <- if (fj && t1_v[j]) {
            0.35
          } else if (fj) {
            0.55
          } else {
            if (zj < mu_k - 0.25) 2.80 else 0.65
          }
        }
        is_tact_slow_win <- FALSE
        if (tactical_censor && !is_swim && ta_v[j] && fj && pl_v[j] >= 1.0 && pl_v[j] <= 3.0 && zj < mu_k - 0.20) {
          r_tac <- if (pl_v[j] == 1.0) 3.20 else 2.00
          if (R < r_tac) R <- r_tac
          if (pl_v[j] == 1.0) is_tact_slow_win <- TRUE
        }
        innov <- zj - mu_k
        S <- P_pred + R
        is_collapse <- FALSE
        if (robust_down && innov < -1.5 * sqrt(S)) {
          z_drop <- abs(innov) / sqrt(S)
          R <- R * (1.0 + 3.0 * ((z_drop - 1.5)^2))
          if (z_drop > 2.5) {
            if (R < 25.0) R <- 25.0
            is_collapse <- TRUE
          }
          S <- P_pred + R
        }
        if ((is_swim || fj) && innov > brk_thr * sqrt(S)) {
          P_pred <- P_pred * brk_mul
          if (P_pred > 3.5) P_pred <- 3.5
          S <- P_pred + R
        }
        Kg <- P_pred / S
        mu_k <- mu_k + Kg * innov
        P_k <- (1.0 - Kg) * P_pred
        prev_d <- d_v[j]
        if (!is_collapse && !is_tact_slow_win && (cut_ord - prev_d) <= 120L) {
          linnov <- 0.6 * linnov + 0.4 * innov
        }
      }
    }
    dt_end <- cut_ord - prev_d
    if (dt_end < 0L) dt_end <- 0L
    P_end <- P_k + q_base * ((dt_end / 30.0)^0.72)
    if (P_end > 3.5) P_end <- 3.5
    if (linnov > 3.0) linnov <- 3.0 else if (linnov < -3.0) linnov <- -3.0
    out_mu[g]  <- mu_k
    out_sd[g]  <- sqrt(P_end)
    out_inn[g] <- linnov
    out_n[g]   <- n_k
    out_dsl[g] <- as.numeric(dt_end)
  }

  data.table::data.table(
    athlete_id      = aid_v[starts],
    event_id        = eid_v[starts],
    kalman_mu       = out_mu,
    kalman_sd       = out_sd,
    kalman_innov    = out_inn,
    n_obs           = out_n,
    days_since_last = out_dsl
  )[]
}


#' Chronological 2-Horizon Multi-Runner Plackett-Luce Elo Ratings (Model v8)
#'
#' Updates latent racing ratings using the exact gradient of the sequential
#' Plackett-Luce log-likelihood over the top `max_stages` finishers of each
#' race, decayed at two horizons (`fast_hl = 365d` for current season form and
#' `career_hl = 1095d` for championship pedigree). Directly solves the
#' tactical-race ordering blind spot in middle/long distance events (`800m` to
#' `10000m`) without the pairwise K-dilution defect.
#'
#' @param races `data.frame` / `data.table` with `race_key`, `event_id`,
#'   `date`, `athlete_id`, and positive `place`. Optional: `race_code`,
#'   `round`, `competition_id`.
#' @param as_of Strict cutoff `Date` (`races$date < as_of`).
#' @param exclude_comp_id Optional competition ID to exclude.
#' @param fast_hl Half-life in days for `pl_elo_fast` (default `365`).
#' @param career_hl Half-life in days for `pl_elo_career` and major medal
#'   pedigree (default `1095`).
#' @param max_stages Max finishing stages per race for gradient update
#'   (default `8L`).
#' @param infrequent_fast_hl Optional half-life in days for `pl_elo_fast` on
#'   infrequently contested events (`5000m`, `10000m`, `Marathon`, `RaceWalk`,
#'   `Decathlon`, `Heptathlon`, `Pentathlon`; default `540`). Set to `NULL` to
#'   use `fast_hl` uniformly across all events.
#' @return A `data.table` keyed by `(athlete_id, event_id)` with
#'   `pl_elo_fast`, `pl_elo_career`, `major_gold_w`, `major_medal_w`,
#'   `r1_win_ema`, and `r1_top3_ema`.
#' @export
compute_plackett_luce_elo <- function(races,
                                      as_of = NULL,
                                      exclude_comp_id = NULL,
                                      fast_hl = 365.0,
                                      career_hl = 1095.0,
                                      max_stages = 8L,
                                      infrequent_fast_hl = 540.0) {
  dt <- .one_copy_dt(races)
  empty_out <- function() {
    data.table::data.table(
      athlete_id = character(), event_id = character(),
      pl_elo_fast = numeric(), pl_elo_career = numeric(),
      major_gold_w = numeric(), major_medal_w = numeric(),
      r1_win_ema = numeric(), r1_top3_ema = numeric()
    )
  }
  if (!nrow(dt)) return(empty_out())

  req <- c("race_key", "event_id", "date", "athlete_id", "place")
  miss <- setdiff(req, names(dt))
  if (length(miss)) cli::cli_abort("{.arg races} missing required column{?s}: {.field {miss}}.")

  dt[, `:=`(athlete_id = as.character(athlete_id), date = as.Date(date), place = as.integer(place))]
  if (is.null(as_of)) as_of <- max(dt$date, na.rm = TRUE) + 1L
  as_of <- as.Date(as_of)

  dt <- dt[!is.na(date) & date < as_of & !is.na(place) & place > 0L]
  if (!is.null(exclude_comp_id) && "competition_id" %in% names(dt)) {
    dt <- dt[is.na(competition_id) | as.character(competition_id) != as.character(exclude_comp_id)]
  }
  if (!nrow(dt)) return(empty_out())

  r_str <- if ("round" %in% names(dt)) tolower(trimws(as.character(dt$round))) else rep("final", nrow(dt))
  dt[, .is_fin := grepl("final|^f[0-9]?$", r_str) & !grepl("semi", r_str)]
  rc_str <- if ("race_code" %in% names(dt)) as.character(dt$race_code) else rep("A", nrow(dt))
  dt[, .is_maj := rc_str %in% c("OW", "GL")]
  dt[, .d_ord := as.integer(date)]
  cut_ord <- as.integer(as_of)

  # One row per athlete per race_key (best place), sorted chronologically
  data.table::setorder(dt, .d_ord, race_key, place)
  dt <- unique(dt, by = c("race_key", "athlete_id"))
  dt[, .key := paste(athlete_id, event_id, sep = "||")]

  keys_u <- unique(dt$.key)
  n_keys <- length(keys_u)
  key_id <- match(dt$.key, keys_u)

  elo_f <- numeric(n_keys)
  elo_c <- numeric(n_keys)
  last_d <- rep(-100000L, n_keys)
  maj_g <- numeric(n_keys)
  maj_m <- numeric(n_keys)
  win_e <- numeric(n_keys)
  t3_e  <- numeric(n_keys)

  # Hoist column vectors outside the chronological race loop (avoids dt$ lookup
  # per race) and use contiguous spans when race_keys are not split across dates.
  n_rows <- nrow(dt)
  rk_v <- dt$race_key
  d_ord_v <- dt$.d_ord
  is_fin_v <- dt$.is_fin
  is_maj_v <- dt$.is_maj
  place_v <- dt$place
  max_st_int <- as.integer(max_stages)
  inv_fast_hl <- 1.0 / fast_hl
  inv_career_hl <- 1.0 / career_hl
  use_infreq <- !is.null(infrequent_fast_hl) && is.numeric(infrequent_fast_hl) &&
    length(infrequent_fast_hl) == 1L && is.finite(infrequent_fast_hl) && infrequent_fast_hl > 0
  if (use_infreq) {
    key_ev <- sub("^.*\\|\\|", "", keys_u)
    is_infreq_k <- grepl(
      "5000Metres|10000Metres|Marathon|RaceWalk|Decathlon|Heptathlon|Pentathlon",
      key_ev
    )
    inv_fast_hl_k <- ifelse(is_infreq_k, 1.0 / as.numeric(infrequent_fast_hl), inv_fast_hl)
  } else {
    inv_fast_hl_k <- rep(inv_fast_hl, n_keys)
  }

  is_new_rk <- c(TRUE, rk_v[-1L] != rk_v[-n_rows])
  r_starts <- which(is_new_rk)
  r_ends   <- c(r_starts[-1L] - 1L, n_rows)
  race_splits <- if (anyDuplicated(rk_v[r_starts]) > 0L) {
    split(seq_len(n_rows), factor(rk_v, levels = unique(rk_v)))
  } else {
    NULL
  }
  n_races <- if (is.null(race_splits)) length(r_starts) else length(race_splits)

  for (r_idx in seq_len(n_races)) {
    rows <- if (is.null(race_splits)) r_starts[r_idx]:r_ends[r_idx] else race_splits[[r_idx]]
    k_len <- length(rows)
    if (k_len < 3L) next
    kids <- key_id[rows]
    d_ord <- d_ord_v[rows[1L]]
    is_fin <- is_fin_v[rows[1L]]
    is_maj <- is_maj_v[rows[1L]]
    pls <- place_v[rows]

    # Decay states to d_ord before race
    ld <- last_d[kids]
    has_prev <- ld > -50000L
    if (any(has_prev)) {
      dt_days <- d_ord - ld[has_prev]
      dt_days[dt_days < 0L] <- 0L
      hp <- kids[has_prev]
      df_f <- 0.5^(dt_days * inv_fast_hl_k[hp])
      df_c <- 0.5^(dt_days * inv_career_hl)
      elo_f[hp] <- elo_f[hp] * df_f
      elo_c[hp] <- elo_c[hp] * df_c
      maj_g[hp] <- maj_g[hp] * df_c
      maj_m[hp] <- maj_m[hp] * df_c
    }

    rf <- elo_f[kids]
    rc <- elo_c[kids]
    m_st <- if (k_len - 1L < max_st_int) k_len - 1L else max_st_int

    # Exact suffix-sum Plackett-Luce gradient (eliminates inner stage loop)
    ef <- exp(rf - max(rf))
    sf_rem <- rev(cumsum(rev(ef)))
    cif <- cumsum(1.0 / sf_rem[seq_len(m_st)])
    idx_k <- seq_len(k_len)
    cap_k <- idx_k
    cap_k[cap_k > m_st] <- m_st
    won_st <- as.numeric(idx_k <= m_st)
    gf <- won_st - ef * cif[cap_k]

    ec <- exp(rc - max(rc))
    sc_rem <- rev(cumsum(rev(ec)))
    cic <- cumsum(1.0 / sc_rem[seq_len(m_st)])
    gc <- won_st - ec * cic[cap_k]

    w_race <- if (is_maj && is_fin) 1.25 else if (is_fin) 1.0 else 0.45
    norm_g <- 1.0 / sqrt(max(1.0, m_st / 3.0))
    elo_f[kids] <- pmin(pmax(elo_f[kids] + 0.28 * w_race * norm_g * gf, -4.5), 5.5)
    elo_c[kids] <- pmin(pmax(elo_c[kids] + 0.14 * w_race * norm_g * gc, -4.5), 5.5)
    last_d[kids] <- d_ord

    if (is_fin) {
      win_e[kids] <- 0.75 * win_e[kids] + 0.25 * as.numeric(pls == 1L)
      t3_e[kids]  <- 0.75 * t3_e[kids]  + 0.25 * as.numeric(pls <= 3L)
      if (is_maj) {
        maj_g[kids] <- maj_g[kids] + as.numeric(pls == 1L)
        maj_m[kids] <- maj_m[kids] + as.numeric(pls <= 3L)
      }
    }
  }

  # Decay all states to cut_ord
  active <- last_d > -50000L
  dt_end <- pmax(0.0, as.numeric(cut_ord - last_d[active]))
  elo_f[active] <- elo_f[active] * (0.5^(dt_end * inv_fast_hl_k[active]))
  elo_c[active] <- elo_c[active] * (0.5^(dt_end * inv_career_hl))
  maj_g[active] <- maj_g[active] * (0.5^(dt_end * inv_career_hl))
  maj_m[active] <- maj_m[active] * (0.5^(dt_end * inv_career_hl))

  parts <- strsplit(keys_u[active], "||", fixed = TRUE)
  data.table::data.table(
    athlete_id    = vapply(parts, `[`, character(1L), 1L),
    event_id      = vapply(parts, `[`, character(1L), 2L),
    pl_elo_fast   = elo_f[active],
    pl_elo_career = elo_c[active],
    major_gold_w  = maj_g[active],
    major_medal_w = maj_m[active],
    r1_win_ema    = win_e[active],
    r1_top3_ema   = t3_e[active]
  )
}


#' Default Physically Grounded Adjacent-Event Transfer Graph (Model v8.5)
#'
#' Returns the directional `(src_event_id, event_id, transfer_weight)` table
#' used by [compute_adjacent_event_transfer()] to carry racing Elo and major
#' championship pedigree across adjacent track, road, and jump disciplines
#' (e.g. `1500m <-> Mile <-> 5000m <-> 10000m`, `100m <-> 200m <-> 400m`,
#' `400mH <-> 400m`, `LongJump <-> TripleJump`).
#'
#' Verified out-of-sample across 3,078 elite Tier-1 finals (`2023-2026`,
#' `-219` to `-389 bps` CatLL every year, `p <= 0.0035`) and the 194-market
#' Betfair Athletics benchmark (`Distance` gap reduced `-40` to `-80 bps`).
#'
#' @return A `data.table` with columns `src_event_id`, `event_id`, and
#'   `transfer_weight`.
#' @seealso [compute_adjacent_event_transfer()]
#' @export
default_v8_adjacent_events <- function() {
  add_pairs <- function(tgt, srcs, sexes = c("M", "W")) {
    rows <- lapply(sexes, function(sx) {
      data.table::data.table(
        src_event_id    = paste0("AT-", names(srcs), "-", sx),
        event_id        = paste0("AT-", tgt, "-", sx),
        transfer_weight = as.numeric(unname(srcs))
      )
    })
    data.table::rbindlist(rows)
  }

  data.table::rbindlist(list(
    add_pairs("100Metres",  c(Met200 = 0.70, Met60 = 0.75))[
      , src_event_id := sub("Met200", "200Metres", sub("Met60", "60Metres", src_event_id))],
    add_pairs("200Metres",  c("100Metres" = 0.75, "400Metres" = 0.55)),
    add_pairs("400Metres",  c("200Metres" = 0.55, "400MetresHurdles" = 0.70, "800Metres" = 0.35)),
    add_pairs("110MetresHurdles", c("60MetresHurdles" = 0.80, "100Metres" = 0.40), sexes = "M"),
    add_pairs("100MetresHurdles", c("60MetresHurdles" = 0.80, "100Metres" = 0.40), sexes = "W"),
    add_pairs("400MetresHurdles", c("400Metres" = 0.65)),
    add_pairs("800Metres",  c("1500Metres" = 0.65, "1000Metres" = 0.75, "400Metres" = 0.35)),
    add_pairs("1500Metres", c("Mile" = 0.92, "800Metres" = 0.60, "3000Metres" = 0.75, "5000Metres" = 0.70)),
    add_pairs("Mile",       c("1500Metres" = 0.92, "3000Metres" = 0.70, "800Metres" = 0.55)),
    add_pairs("3000MetresSteeplechase", c("3000Metres" = 0.65, "1500Metres" = 0.55, "5000Metres" = 0.65)),
    add_pairs("5000Metres", c("1500Metres" = 0.80, "3000Metres" = 0.85, "10000Metres" = 0.85,
                              "Mile" = 0.70, "3000MetresSteeplechase" = 0.55)),
    add_pairs("10000Metres", c("5000Metres" = 0.88, "HalfMarathon" = 0.70, "10KilometresRoad" = 0.75,
                               "3000Metres" = 0.65, "1500Metres" = 0.60)),
    add_pairs("Marathon",   c("HalfMarathon" = 0.80, "10000Metres" = 0.65)),
    add_pairs("20KilometresRaceWalk", c("10000MetresRaceWalk" = 0.75, "10KilometresRaceWalk" = 0.75,
                                        "35KilometresRaceWalk" = 0.70)),
    add_pairs("10000MetresRaceWalk",  c("20KilometresRaceWalk" = 0.80, "10KilometresRaceWalk" = 0.85)),
    add_pairs("LongJump",   c("TripleJump" = 0.55, "100Metres" = 0.30)),
    add_pairs("TripleJump", c("LongJump" = 0.55)),
    add_pairs("ShotPut",    c("DiscusThrow" = 0.35)),
    add_pairs("DiscusThrow", c("ShotPut" = 0.35))
  ))[]
}


#' Adjacent-Event Cross-Discipline Elo & Championship Pedigree Transfer (Model v8.5)
#'
#' Transfers strictly-causal [compute_plackett_luce_elo()] ratings, major
#' championship pedigree, and optionally [compute_online_kalman_rating()] state
#' from physically adjacent disciplines into target events. Directly resolves
#' the cross-event doubler blind spot (e.g. an Olympic 1500m champion entering
#' the 5000m, or a 5000m champion stepping up to the 10,000m, who would
#' otherwise carry `pl_elo_fast = 0` and `major_gold_w = 0` in the new event).
#'
#' @param elo `data.table` / `data.frame` from [compute_plackett_luce_elo()]
#'   carrying `athlete_id`, `event_id`, `pl_elo_fast`, `pl_elo_career`,
#'   `major_gold_w`, and `major_medal_w`.
#' @param target Optional `data.table` / `data.frame` of `(athlete_id, event_id)`
#'   rows to score (including debutants not yet present in `elo` for `event_id`).
#'   Defaults to all rows of `elo`.
#' @param kalman Optional `data.table` / `data.frame` from
#'   [compute_online_kalman_rating()] (`athlete_id`, `event_id`, `kalman_mu`,
#'   `days_since_last`). When supplied, also computes `eff_kalman_mu` using
#'   adjacent-event Kalman state (`max(kalman_mu, adj_kalman_mu - 0.15)`) for
#'   athletes who are absent or stale (`days_since_last > 240`) in the target
#'   event.
#' @param pairs Directional transfer table from [default_v8_adjacent_events()]
#'   with `src_event_id`, `event_id`, and `transfer_weight`.
#' @param max_kalman_age_days Maximum `days_since_last` for a source-event
#'   Kalman state to transfer into `eff_kalman_mu` (default `365`).
#' @param unblock_tactical_kalman Logical; when `TRUE` (default `TRUE`), also
#'   allows recent high-weight (`transfer_weight >= 0.70`, `days_since_last <=
#'   240`) adjacent-event Kalman states to lift `eff_kalman_mu` (with `-0.10`
#'   penalty) for tactical target events from [citius_events()] even when the
#'   athlete raced the target event within 240 days (e.g. a slow tactical
#'   10,000m or 5,000m championship win masking faster adjacent 3k/5k/10kR
#'   form).
#' @return A `data.table` with one row per `(athlete_id, event_id)` in `target`
#'   carrying `adj_pl_elo_fast`, `adj_pl_elo_career`, `adj_major_gold_w`,
#'   `adj_major_medal_w`, `eff_pl_elo_fast`, `eff_pl_elo_career`,
#'   `eff_major_gold_w`, `eff_major_medal_w` (and `eff_kalman_mu` when `kalman`
#'   is supplied).
#' @seealso [compute_plackett_luce_elo()], [default_v8_adjacent_events()]
#' @export
compute_adjacent_event_transfer <- function(elo,
                                            target = NULL,
                                            kalman = NULL,
                                            pairs = default_v8_adjacent_events(),
                                            max_kalman_age_days = 365.0,
                                            unblock_tactical_kalman = TRUE) {
  el <- .one_copy_dt(elo)
  req_el <- c("athlete_id", "event_id", "pl_elo_fast", "pl_elo_career",
              "major_gold_w", "major_medal_w")
  miss_el <- setdiff(req_el, names(el))
  if (length(miss_el)) {
    cli::cli_abort("{.arg elo} is missing required column{?s}: {.field {miss_el}}.")
  }
  el[, `:=`(athlete_id = as.character(athlete_id), event_id = as.character(event_id))]

  tgt <- if (is.null(target)) {
    unique(el[, .(athlete_id, event_id)])
  } else {
    t_dt <- .one_copy_dt(target)
    if (!all(c("athlete_id", "event_id") %in% names(t_dt))) {
      cli::cli_abort("{.arg target} requires {.field athlete_id} and {.field event_id}.")
    }
    t_dt[, `:=`(athlete_id = as.character(athlete_id), event_id = as.character(event_id))]
    unique(t_dt[, .(athlete_id, event_id)])
  }

  out <- merge(
    tgt,
    el[, .(athlete_id, event_id, pl_elo_fast, pl_elo_career, major_gold_w, major_medal_w)],
    by = c("athlete_id", "event_id"),
    all.x = TRUE,
    sort = FALSE
  )
  for (col in c("pl_elo_fast", "pl_elo_career", "major_gold_w", "major_medal_w")) {
    out[is.na(get(col)), (col) := 0.0]
  }

  pr <- data.table::as.data.table(pairs)
  if (nrow(pr) && all(c("src_event_id", "event_id", "transfer_weight") %in% names(pr)) && nrow(el)) {
    pr_clean <- unique(pr[is.finite(transfer_weight) & transfer_weight > 0 & src_event_id != event_id,
                          .(src_event_id = as.character(src_event_id),
                            event_id     = as.character(event_id),
                            transfer_weight = as.numeric(transfer_weight))])
    src_e <- el[, .(athlete_id, src_event_id = event_id,
                    .sef = pl_elo_fast, .sec = pl_elo_career,
                    .smg = major_gold_w, .smm = major_medal_w)]
    joined <- merge(src_e, pr_clean, by = "src_event_id", allow.cartesian = TRUE)
    if (nrow(joined)) {
      adj_agg <- joined[, .(
        adj_pl_elo_fast   = max(0.0, max(transfer_weight * .sef, na.rm = TRUE)),
        adj_pl_elo_career = max(0.0, max(transfer_weight * .sec, na.rm = TRUE)),
        adj_major_gold_w  = max(0.0, max(transfer_weight * .smg, na.rm = TRUE)),
        adj_major_medal_w = max(0.0, max(transfer_weight * .smm, na.rm = TRUE))
      ), by = .(athlete_id, event_id)]
      out <- merge(out, adj_agg, by = c("athlete_id", "event_id"), all.x = TRUE, sort = FALSE)
    }
  }
  for (col in c("adj_pl_elo_fast", "adj_pl_elo_career", "adj_major_gold_w", "adj_major_medal_w")) {
    if (!col %in% names(out)) out[, (col) := 0.0]
    out[!is.finite(get(col)), (col) := 0.0]
  }

  out[, `:=`(
    eff_pl_elo_fast   = pmax(pl_elo_fast, adj_pl_elo_fast),
    eff_pl_elo_career = pmax(pl_elo_career, adj_pl_elo_career),
    eff_major_gold_w  = pmax(major_gold_w, adj_major_gold_w),
    eff_major_medal_w = pmax(major_medal_w, adj_major_medal_w)
  )]

  if (!is.null(kalman)) {
    kd <- .one_copy_dt(kalman)
    req_k <- c("athlete_id", "event_id", "kalman_mu", "days_since_last")
    miss_k <- setdiff(req_k, names(kd))
    if (length(miss_k)) {
      cli::cli_abort("{.arg kalman} is missing required column{?s}: {.field {miss_k}}.")
    }
    kd[, `:=`(athlete_id = as.character(athlete_id), event_id = as.character(event_id))]
    out <- merge(
      out,
      kd[, .(athlete_id, event_id, kalman_mu, days_since_last)],
      by = c("athlete_id", "event_id"),
      all.x = TRUE,
      sort = FALSE
    )
    if (nrow(pr) && nrow(kd)) {
      pr_k <- unique(pr[is.finite(transfer_weight) & transfer_weight > 0 & src_event_id != event_id,
                        .(src_event_id = as.character(src_event_id),
                          event_id     = as.character(event_id),
                          transfer_weight = as.numeric(transfer_weight))])
      src_k <- kd[is.finite(kalman_mu) & is.finite(days_since_last) &
                    days_since_last <= as.numeric(max_kalman_age_days),
                  .(athlete_id, src_event_id = event_id, .sk = kalman_mu, .sdsl = days_since_last)]
      jk <- merge(src_k, pr_k, by = "src_event_id", allow.cartesian = TRUE)
      if (nrow(jk)) {
        k_agg <- jk[, .(
          adj_kalman_mu = max(.sk, na.rm = TRUE),
          adj_kalman_recent = {
            ok_r <- transfer_weight >= 0.70 & .sdsl <= 240.0
            if (any(ok_r)) max(.sk[ok_r], na.rm = TRUE) else NA_real_
          }
        ), by = .(athlete_id, event_id)]
        out <- merge(out, k_agg, by = c("athlete_id", "event_id"), all.x = TRUE, sort = FALSE)
      }
    }
    if (!"adj_kalman_mu" %in% names(out)) out[, adj_kalman_mu := NA_real_]
    if (!"adj_kalman_recent" %in% names(out)) out[, adj_kalman_recent := NA_real_]
    tact_eids <- .citius_event_registry$event_id[!is.na(.citius_event_registry$tactical) & .citius_event_registry$tactical]
    out[, eff_kalman_mu := data.table::fifelse(
      is.finite(kalman_mu) & is.finite(days_since_last) & days_since_last <= 240.0,
      data.table::fifelse(
        isTRUE(unblock_tactical_kalman) & (event_id %in% tact_eids) & is.finite(adj_kalman_recent),
        pmax(kalman_mu, adj_kalman_recent - 0.10),
        kalman_mu
      ),
      data.table::fifelse(
        is.finite(adj_kalman_mu),
        data.table::fifelse(is.finite(kalman_mu), pmax(kalman_mu, adj_kalman_mu - 0.15), adj_kalman_mu - 0.15),
        kalman_mu
      )
    )]
    out[, adj_kalman_recent := NULL]
  }

  out[]
}


#' Flag Multi-Day Combined Events Unpriceable vs Betfair Close by Pre-Meet Models
#'
#' Returns `TRUE` for multi-discipline Combined events (`Decathlon`,
#' `Heptathlon`, `Pentathlon`). Audit of Betfair Exchange Historic Data
#' (`Paris 2024`, `Budapest 2023`) proved that Betfair keeps Combined markets
#' open as "pre-off" until the start of the final discipline on Day 2 (e.g.
#' 1500m / 800m, after 6 of 7 or 9 of 10 events are already scored), creating
#' an irreducible mid-event information gap (`+1,132` to `+1,683 bps`) against
#' any pre-meet model without live Day-1/Day-2 interim point ingestion.
#'
#' @param event_id Character vector of canonical `event_id`s (or discipline
#'   strings).
#' @return Logical vector of the same length as `event_id` (`TRUE` = gate off
#'   from Betfair Close automated pricing).
#' @export
is_betfair_close_gated_event <- function(event_id) {
  ev <- as.character(event_id)
  out <- grepl("Decathlon|Heptathlon|Pentathlon", ev, ignore.case = TRUE)
  out[is.na(ev)] <- FALSE
  out
}
