#' Estimate continuous physics-based or banded altitude effects on marks
#'
#' Thin air at elevation produces two opposing physical effects: reduced
#' aerodynamic drag (helping sprints, hurdles, and horizontal/vertical jumps)
#' and reduced oxygen partial pressure / hypoxia (hurting middle-distance,
#' distance, and race-walk events).
#'
#' `method = "physics"` (default, out-of-sample validated on 2.42M 2024-2026
#' holdout marks against both unadjusted and 5-band step-function baselines)
#' fits a smooth two-term physical basis strictly within-athlete:
#' \deqn{\Delta \text{perf}(h) = c_{\text{drag}} \bigl(1 - e^{-\max(0, h - h_0) / 8500}\bigr) + c_{\text{hyp}} \left(\frac{\max(0, h - h_0)}{1000}\right)^{3/2},}
#' at `(family, sex)` level and hierarchically Empirical-Bayes shrinks
#' per-event curves toward their `(family, sex)` prior as high-altitude sample
#' size grows. Values at or below `h0` (default `200` m) receive an exact zero
#' adjustment by construction so sea-level venues are never perturbed.
#'
#' Road running is excluded by default (`exclude_families = "road"`), because
#' start-city point elevation does not describe undulating point-to-point road
#' courses.
#'
#' @param results Canonical results carrying `perf`, `event_id`, `athlete_id`,
#'   and `alt_m` (venue altitude in metres).
#' @param method `"physics"` (default, smooth air-density + hypoxia basis with
#'   hierarchical event shrinkage) or `"banded"` (legacy 5-band step function
#'   per `family` x `sex`).
#' @param h0 Reference altitude threshold in metres below which the adjustment
#'   is identically zero (default `200`).
#' @param min_n Minimum within-athlete observations for a per-event physics fit.
#' @param min_high Minimum observations at `alt_m >= max(h0, 800)` for a
#'   per-event physics fit.
#' @param shrink_k Empirical-Bayes shrinkage pseudo-count on high-altitude
#'   observations pulling each event toward its `(family, sex)` curve.
#' @param exclude_families Character vector of families forced to zero
#'   adjustment (default `"road"`).
#' @return A `data.table` of class `c("citius_altitude", "data.table", "data.frame")`
#'   holding fitted coefficients (`event_id`, `family`, `sex`, `c_drag`,
#'   `c_hyp`, `h0`, `n_high`, `n` for `"physics"`, or `family`, `sex`, `band`,
#'   `beta`, `n` for `"banded"`).
#' @seealso [altitude_effect()], [adjust_altitude()], [project_altitude()]
#' @export
fit_altitude_effect <- function(results,
                                method = c("physics", "banded"),
                                h0 = 200,
                                min_n = 500L,
                                min_high = 100L,
                                shrink_k = 500,
                                exclude_families = "road") {
  method <- match.arg(method)
  dt <- data.table::as.data.table(results)
  need <- c("perf", "event_id", "athlete_id", "alt_m")
  if (!all(need %in% names(dt))) {
    return(.empty_altitude(method, h0))
  }

  dt <- dt[is.finite(perf) & !is.na(event_id) & !is.na(athlete_id) & is.finite(alt_m)]
  if (!nrow(dt)) return(.empty_altitude(method, h0))

  reg <- .citius_event_registry[, c("event_id", "family", "sex")]
  idx <- match(dt$event_id, reg$event_id)
  dt <- data.table::data.table(
    athlete_id = as.character(dt$athlete_id),
    event_id   = as.character(dt$event_id),
    family     = reg$family[idx],
    sex        = reg$sex[idx],
    perf       = as.numeric(dt$perf),
    alt_m      = pmax(0, as.numeric(dt$alt_m))
  )
  dt <- dt[!is.na(family) & !is.na(sex)]
  if (length(exclude_families)) dt <- dt[!family %in% exclude_families]
  if (!nrow(dt)) return(.empty_altitude(method, h0))

  # Within-athlete fixed effects require at least 2 observations and genuine
  # altitude variation for the same athlete-event.
  dt[, ae_id_ := .GRP, by = .(athlete_id, event_id)]
  dt[, .n := .N, by = ae_id_]
  dt <- dt[.n >= 2L]
  if (!nrow(dt)) return(.empty_altitude(method, h0))
  dt[, `:=`(.alt_hi = max(alt_m), .alt_lo = min(alt_m)), by = ae_id_]
  dt <- dt[(.alt_hi - .alt_lo) > 50]
  if (!nrow(dt)) return(.empty_altitude(method, h0))

  if (identical(method, "banded")) {
    dt[, band := .altitude_band(alt_m)]
    bands_nr <- c("200-800", "800-1500", "1500-2200", ">2200")
    dt[, `:=`(
      .b1 = as.numeric(band == "200-800"),
      .b2 = as.numeric(band == "800-1500"),
      .b3 = as.numeric(band == "1500-2200"),
      .b4 = as.numeric(band == ">2200")
    )]
    dt[, `:=`(
      .ym = mean(perf), .m1 = mean(.b1), .m2 = mean(.b2),
      .m3 = mean(.b3), .m4 = mean(.b4)
    ), by = ae_id_]
    dt[, `:=`(
      .y_dm = perf - .ym, .b1_dm = .b1 - .m1, .b2_dm = .b2 - .m2,
      .b3_dm = .b3 - .m3, .b4_dm = .b4 - .m4
    )]

    out <- dt[, {
      fit <- stats::lm(.y_dm ~ 0 + .b1_dm + .b2_dm + .b3_dm + .b4_dm)
      co <- stats::coef(fit)
      sm <- summary(fit)$coefficients
      tv <- rep(NA_real_, 4L)
      names(tv) <- c(".b1_dm", ".b2_dm", ".b3_dm", ".b4_dm")
      if (nrow(sm)) tv[rownames(sm)] <- sm[, "t value"]
      co[!is.finite(co)] <- 0
      b_use <- ifelse(is.finite(tv) & abs(tv) >= 3, co, 0)
      data.table::data.table(
        band = c("<200", bands_nr),
        beta = c(0, unname(b_use)),
        t    = c(0, unname(tv)),
        n    = as.integer(c(sum(band == "<200"), sum(.b1), sum(.b2), sum(.b3), sum(.b4)))
      )
    }, by = .(family, sex)]
    data.table::setattr(out, "method", "banded")
    data.table::setattr(out, "h0", h0)
    data.table::setattr(out, "class", c("citius_altitude", class(out)))
    return(out[])
  }

  # Continuous air-density + hypoxia physics basis (exact zero at alt_m <= h0)
  dt[, `:=`(
    .f1 = 1 - exp(-pmax(0, alt_m - h0) / 8500),
    .f2 = pmax(0, (alt_m - h0) / 1000)^1.5
  )]
  dt[, `:=`(.ym = mean(perf), .m1 = mean(.f1), .m2 = mean(.f2)), by = ae_id_]
  dt[, `:=`(.y_dm = perf - .ym, .x1_dm = .f1 - .m1, .x2_dm = .f2 - .m2)]

  # 1. Family x sex prior curve (closed-form 2x2 OLS with F-test gate p <= 0.001)
  fam_fit <- dt[, {
    n_obs <- .N
    s11 <- sum(.x1_dm * .x1_dm)
    s22 <- sum(.x2_dm * .x2_dm)
    s12 <- sum(.x1_dm * .x2_dm)
    sy1 <- sum(.x1_dm * .y_dm)
    sy2 <- sum(.x2_dm * .y_dm)
    det <- s11 * s22 - s12 * s12
    if (n_obs >= 50L && is.finite(det) && det > 1e-18) {
      c1 <- (s22 * sy1 - s12 * sy2) / det
      c2 <- (-s12 * sy1 + s11 * sy2) / det
      res <- .y_dm - c1 * .x1_dm - c2 * .x2_dm
      ssr <- sum((c1 * .x1_dm + c2 * .x2_dm)^2)
      sse <- sum(res^2)
      f_val <- if (sse > 0 && n_obs > 2L) (ssr / 2) / (sse / (n_obs - 2L)) else 0
      p_val <- stats::pf(f_val, 2, max(n_obs - 2L, 1L), lower.tail = FALSE)
      if (!is.finite(p_val) || p_val > 0.001) { c1 <- 0; c2 <- 0 }
      .(c_drag_fam = c1, c_hyp_fam = c2, n_fam = n_obs)
    } else {
      .(c_drag_fam = 0, c_hyp_fam = 0, n_fam = n_obs)
    }
  }, by = .(family, sex)]

  # 2. Event-level curve hierarchically shrunk toward family x sex prior
  hi_thr <- max(h0, 800)
  ev_fit <- dt[, {
    n_obs <- .N
    n_hi <- sum(alt_m >= hi_thr)
    s11 <- sum(.x1_dm * .x1_dm)
    s22 <- sum(.x2_dm * .x2_dm)
    s12 <- sum(.x1_dm * .x2_dm)
    det <- s11 * s22 - s12 * s12
    if (n_obs >= min_n && n_hi >= min_high && is.finite(det) && det > 1e-18) {
      sy1 <- sum(.x1_dm * .y_dm)
      sy2 <- sum(.x2_dm * .y_dm)
      c1 <- (s22 * sy1 - s12 * sy2) / det
      c2 <- (-s12 * sy1 + s11 * sy2) / det
      .(c1_ev = c1, c2_ev = c2, n_high = as.integer(n_hi), n = as.integer(n_obs))
    } else {
      .(c1_ev = NA_real_, c2_ev = NA_real_, n_high = as.integer(n_hi), n = as.integer(n_obs))
    }
  }, by = .(event_id, family, sex)]

  ev_fit[fam_fit, `:=`(c1_fam = i.c_drag_fam, c2_fam = i.c_hyp_fam), on = .(family, sex)]
  ev_fit[, w_ev := data.table::fifelse(
    is.finite(c1_ev) & is.finite(c2_ev),
    n_high / (n_high + shrink_k),
    0
  )]
  ev_fit[, `:=`(
    c_drag = data.table::fifelse(w_ev > 0, w_ev * c1_ev + (1 - w_ev) * c1_fam, c1_fam),
    c_hyp  = data.table::fifelse(w_ev > 0, w_ev * c2_ev + (1 - w_ev) * c2_fam, c2_fam),
    h0     = as.numeric(h0)
  )]

  # Include family-level fallback rows (event_id = NA_character_) for unseen events
  fam_rows <- fam_fit[, .(
    event_id = NA_character_, family, sex,
    c_drag = c_drag_fam, c_hyp = c_hyp_fam,
    h0 = as.numeric(h0), n_high = NA_integer_, n = as.integer(n_fam)
  )]
  out <- data.table::rbindlist(list(
    ev_fit[, .(event_id, family, sex, c_drag, c_hyp, h0, n_high, n)],
    fam_rows
  ), use.names = TRUE)
  data.table::setattr(out, "method", "physics")
  data.table::setattr(out, "h0", as.numeric(h0))
  data.table::setattr(out, "class", c("citius_altitude", class(out)))
  out[]
}

#' @keywords internal
#' @noRd
.empty_altitude <- function(method = "physics", h0 = 200) {
  out <- if (identical(method, "banded")) {
    data.table::data.table(family = character(), sex = character(),
                           band = character(), beta = numeric(),
                           t = numeric(), n = integer())
  } else {
    data.table::data.table(event_id = character(), family = character(),
                           sex = character(), c_drag = numeric(),
                           c_hyp = numeric(), h0 = numeric(),
                           n_high = integer(), n = integer())
  }
  data.table::setattr(out, "method", method)
  data.table::setattr(out, "h0", as.numeric(h0))
  data.table::setattr(out, "class", c("citius_altitude", class(out)))
  out[]
}


#' Evaluate altitude effect on performance (log-performance scale)
#'
#' Computes the fitted effect of venue elevation `alt_m` (positive = altitude
#' helped performance, negative = altitude hurt) for each `(alt_m, event_id)`
#' pair. Supports both continuous physics models (`c_drag`, `c_hyp`, `h0`) and
#' legacy banded altitude tables (`family`, `sex`, `band`, `beta`). Missing or
#' sub-threshold elevations return `0`.
#'
#' @param alt_m Numeric vector of venue elevations in metres.
#' @param event_id Character vector of canonical event ids (recycled against
#'   `alt_m`).
#' @param altitude_model Fitted table from [fit_altitude_effect()] (or a legacy
#'   banded `calibration$altitude` table).
#' @param has_cr Optional logical vector indicating whether a race effect was
#'   already stripped (consulted only when `altitude_model` carries a `has_cr`
#'   column).
#' @return Numeric vector of altitude adjustments in log-performance units.
#' @seealso [fit_altitude_effect()], [adjust_altitude()], [project_altitude()]
#' @export
altitude_effect <- function(alt_m, event_id, altitude_model, has_cr = NULL) {
  n <- max(length(alt_m), length(event_id))
  out <- numeric(n)
  if (!n || is.null(altitude_model) || !NROW(altitude_model)) return(out)

  a <- rep_len(suppressWarnings(as.numeric(alt_m)), n)
  ev <- rep_len(as.character(event_id), n)
  tbl <- data.table::as.data.table(altitude_model)

  reg <- .citius_event_registry[, c("event_id", "family", "sex")]
  ri <- match(ev, reg$event_id)
  fam <- reg$family[ri]
  sex <- reg$sex[ri]

  # Physics format: c_drag + c_hyp + h0
  if (all(c("c_drag", "c_hyp") %in% names(tbl))) {
    h0 <- if ("h0" %in% names(tbl) && any(is.finite(tbl$h0))) tbl$h0[which(is.finite(tbl$h0))[1L]] else 200
    ev_rows <- if ("event_id" %in% names(tbl)) tbl[!is.na(event_id)] else tbl[0]
    fam_rows <- if ("event_id" %in% names(tbl)) tbl[is.na(event_id)] else tbl

    c1 <- rep(NA_real_, n)
    c2 <- rep(NA_real_, n)
    if (nrow(ev_rows)) {
      mi <- match(ev, ev_rows$event_id)
      ok_e <- !is.na(mi)
      if (any(ok_e)) {
        c1[ok_e] <- ev_rows$c_drag[mi[ok_e]]
        c2[ok_e] <- ev_rows$c_hyp[mi[ok_e]]
      }
    }
    miss <- !is.finite(c1) | !is.finite(c2)
    if (any(miss) && nrow(fam_rows) && all(c("family", "sex") %in% names(fam_rows))) {
      fk <- fam_rows[, .(family, sex, c_drag, c_hyp)]
      lk <- data.table::data.table(family = fam[miss], sex = sex[miss])
      jm <- fk[lk, on = .(family, sex)]
      c1[miss] <- jm$c_drag
      c2[miss] <- jm$c_hyp
    }
    ok <- is.finite(a) & a > h0 & is.finite(c1) & is.finite(c2)
    if (any(ok)) {
      dh <- a[ok] - h0
      out[ok] <- c1[ok] * (1 - exp(-dh / 8500)) + c2[ok] * ((dh / 1000)^1.5)
    }
    return(out)
  }

  # Legacy banded format: family, sex, (optional has_cr), band, beta
  if (all(c("family", "sex", "band", "beta") %in% names(tbl))) {
    bnd <- .altitude_band(a)
    if ("has_cr" %in% names(tbl)) {
      hcr <- if (is.null(has_cr)) rep(FALSE, n) else rep_len(as.logical(has_cr) %in% TRUE, n)
      lk <- data.table::data.table(family = fam, sex = sex, has_cr = hcr, band = bnd)
      fk <- tbl[, .(family, sex, has_cr = as.logical(has_cr) %in% TRUE, band, beta)]
      val <- fk[lk, on = .(family, sex, has_cr, band), beta]
    } else {
      lk <- data.table::data.table(family = fam, sex = sex, band = bnd)
      fk <- tbl[, .(family, sex, band, beta)]
      val <- fk[lk, on = .(family, sex, band), beta]
    }
    val[!is.finite(val)] <- 0
    return(val)
  }

  out
}


#' Adjust historical marks to sea-level equivalent
#'
#' Subtracts the fitted altitude effect from `perf`, putting marks set at
#' different elevations on a common sea-level reference so ability estimates
#' reflect true athlete skill rather than venue altitude.
#'
#' @param results Canonical results carrying `perf`, `event_id`, and `alt_m`.
#' @param altitude_model Fitted model from [fit_altitude_effect()].
#' @return `results` (a copy) with `perf` adjusted and `altitude_adj` recording
#'   the subtracted shift.
#' @seealso [fit_altitude_effect()], [project_altitude()]
#' @export
adjust_altitude <- function(results, altitude_model) {
  dt <- .one_copy_dt(results)
  if (is.null(altitude_model) || !NROW(altitude_model) || !"alt_m" %in% names(dt)) {
    dt[, altitude_adj := 0]
    return(dt[])
  }
  adj <- altitude_effect(dt$alt_m, dt$event_id, altitude_model)
  dt[, altitude_adj := adj]
  dt[, perf := perf - altitude_adj]
  dt[]
}


#' Project sea-level ability to a known upcoming venue altitude
#'
#' Adds back the expected altitude effect for an upcoming competition whose
#' venue elevation (`venue_alt_m`) is known ahead of time. Because venue
#' elevation is static geographic metadata, this projection is strictly causal.
#'
#' @param ability An ability table from [estimate_ability()] carrying `ability`
#'   and `event_id`.
#' @param altitude_model Fitted model from [fit_altitude_effect()].
#' @param venue_alt_m Numeric scalar or vector of upcoming venue elevation(s)
#'   in metres.
#' @return `ability` (a copy) with `ability` shifted by `altitude_shift` (and
#'   `ability_peak` shifted identically when present).
#' @seealso [fit_altitude_effect()], [adjust_altitude()]
#' @export
project_altitude <- function(ability, altitude_model, venue_alt_m) {
  ab <- .one_copy_dt(ability)
  if (!nrow(ab)) {
    ab[, altitude_shift := numeric()]
    return(ab[])
  }
  miss <- setdiff(c("ability", "event_id"), names(ab))
  if (length(miss)) {
    cli::cli_abort("{.arg ability} is missing required column{?s}: {.field {miss}}.")
  }
  sh <- altitude_effect(venue_alt_m, ab$event_id, altitude_model)
  ab[, altitude_shift := sh]
  ab[, ability := ability + altitude_shift]
  if ("ability_peak" %in% names(ab)) ab[, ability_peak := ability_peak + altitude_shift]
  ab[]
}
