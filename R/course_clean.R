#' Detect and convert untagged 25m short-course (SCM) swimming results
#'
#' World Aquatics athlete- and competition-level feeds do not always populate
#' a `course` column, allowing 25m short-course (`SCM`) meets (e.g., World
#' Swimming Championships (25m), Swimming World Cup, ISL) to mix raw with 50m
#' long-course (`LCM`) Olympic/World Championship histories. Because a 25m pool
#' is ~2.5-4.0% faster than a 50m pool, a single untagged SCM swim creates a
#' 3-4 SD phantom world record (diagnosed in the Dec 2026 Betfair OOS audit,
#' where 299,870+ untagged World Aquatics SCM rows inflated `SW-100mFreestyle-M`
#' and `SW-200mBackstroke-W` errors by >0.11 log-loss).
#'
#' `detect_swimming_scm()` flags SCM/SCY swims through three layered checks:
#' \enumerate{
#'   \item Explicit `course` tag (`"SCM"` or `"SCY"`).
#'   \item Competition name pattern matching (`"(25m)"`, `"short course"`,
#'     `"world cup"`, `"(SC)"`, `"ISL"`, `"SCY"`, `"NCAA"`).
#'   \item Optional empirical checks when `empirical = TRUE`: (a) any untagged
#'     competition containing a swim faster than the supplied or verified-LCM
#'     ceiling by `wr_margin` log-units, or (b) any untagged competition with at
#'     least `min_cmp` swimmers whose median performance beats those same
#'     swimmers' verified-LCM median by at least `emp_threshold` (default
#'     `0.017`, vs typical SCM advantage `0.025-0.040`).
#' }
#'
#' @param results A `data.frame` / `data.table` of swimming results containing
#'   at least `event_id` and `perf` (and optionally `course`, `comp_name`,
#'   `competition_id`, `athlete_id`, `person_id`, `course_offset`).
#' @param empirical Logical; if `TRUE` (default), run the competition-level
#'   WR-ceiling and within-swimmer residual checks in addition to explicit tag
#'   and competition-name detection.
#' @param wr_margin Margin (log-perf units) above the verified-LCM maximum
#'   required to flag an untagged competition as SCM (default `0.006`).
#' @param emp_threshold Median within-swimmer residual (untagged minus verified
#'   LCM, log-perf units) above which an untagged competition is flagged as SCM
#'   (default `0.017`).
#' @param min_cmp Minimum matched swimmer-event observations inside an untagged
#'   competition before applying `emp_threshold` (default `5L`).
#' @return A `data.table` copy of `results` with logical column `is_scm` and
#'   character column `course_inferred` (`"SCM"` or `"LCM"`).
#' @export
detect_swimming_scm <- function(results,
                                empirical = TRUE,
                                wr_margin = 0.006,
                                emp_threshold = 0.017,
                                min_cmp = 5L) {
  dt <- .one_copy_dt(results)
  if (!nrow(dt)) {
    dt[, `:=`(is_scm = logical(), course_inferred = character())]
    return(dt[])
  }

  scm_pat <- paste0(
    "\\(25m\\)|\\b25\\s*m\\b|short\\s*course|\\(sc\\)|",
    "international\\s*swimming\\s*league"
  )
  scy_pat <- "25\\s*yard|\\bscy\\b|\\bncaa\\b"
  lcm_pat <- paste0(
    "\\(50m\\)|olympic\\s*games|world\\s*aquatics\\s*championships|",
    "fina\\s*world\\s*championships|commonwealth\\s*games|",
    "pan\\s*pacific|trials"
  )

  course_u <- if ("course" %in% names(dt)) toupper(trimws(as.character(dt$course))) else rep(NA_character_, nrow(dt))
  course_u[is.na(course_u)] <- ""

  cname <- if ("comp_name" %in% names(dt)) as.character(dt$comp_name) else rep("", nrow(dt))
  cname[is.na(cname)] <- ""

  # Explicit source course tag takes precedence over name regexes (avoids Swim England "SC" = Swimming Club,
  # 50m LCM World Cups, Icelandic "ISL" champs, and SCY/NCAA yards shifting onto 25m SCM offsets).
  is_scy_exp <- (course_u == "SCY") | (course_u == "" & grepl(scy_pat, cname, ignore.case = TRUE, perl = TRUE))
  is_lcm_tag <- course_u == "LCM"
  is_scm_tag <- course_u == "SCM"
  name_scm <- !is_lcm_tag & !is_scy_exp & grepl(scm_pat, cname, ignore.case = TRUE, perl = TRUE)
  is_scm_exp <- is_scm_tag | name_scm
  is_lcm_exp <- is_lcm_tag | (!is_scm_exp & !is_scy_exp & grepl(lcm_pat, cname, ignore.case = TRUE, perl = TRUE))

  scm_cids <- character()
  if (isTRUE(empirical) && all(c("event_id", "perf") %in% names(dt)) &&
      "competition_id" %in% names(dt) && any(is_lcm_exp & is.finite(dt$perf))) {
    cid_chr <- as.character(dt$competition_id)
    id_col <- if ("person_id" %in% names(dt)) "person_id" else if ("athlete_id" %in% names(dt)) "athlete_id" else NULL

    # 1. Verified-LCM ceiling check per event
    lcm_sub <- dt[is_lcm_exp & is.finite(perf)]
    wr_tbl <- lcm_sub[, .(wr_ceil = max(perf, na.rm = TRUE)), by = event_id]
    wr_vec <- wr_tbl$wr_ceil[match(dt$event_id, wr_tbl$event_id)]
    bad_wr <- !is_lcm_exp & !is_scy_exp & is.finite(dt$perf) & is.finite(wr_vec) & (dt$perf > wr_vec + wr_margin)
    if (any(bad_wr)) {
      scm_cids <- union(scm_cids, unique(cid_chr[bad_wr & !is.na(cid_chr)]))
    }

    # 2. Within-swimmer residual check on remaining untagged competitions
    if (!is.null(id_col)) {
      sw_lcm <- dt[is_lcm_exp & is.finite(perf),
                   .(ath_lcm_med = stats::median(perf, na.rm = TRUE)),
                   by = c(id_col, "event_id")]
      untag_idx <- which(!is_lcm_exp & !is_scm_exp & !is_scy_exp & !(cid_chr %in% scm_cids) &
                           is.finite(dt$perf) & !is.na(cid_chr))
      if (length(untag_idx)) {
        ut <- dt[untag_idx, c(id_col, "event_id", "perf"), with = FALSE]
        ut[, .cid := cid_chr[untag_idx]]
        ut <- merge(ut, sw_lcm, by = c(id_col, "event_id"), all.x = FALSE, sort = FALSE)
        if (nrow(ut)) {
          ut[, diff_lcm := perf - ath_lcm_med]
          cd <- ut[, .(n_cmp = .N, med_diff = stats::median(diff_lcm, na.rm = TRUE)), by = .cid]
          emp_cids <- cd[n_cmp >= as.integer(min_cmp) & med_diff >= emp_threshold, .cid]
          scm_cids <- union(scm_cids, emp_cids)
        }
      }
    }
  }

  cid_all <- if ("competition_id" %in% names(dt)) as.character(dt$competition_id) else rep(NA_character_, nrow(dt))
  is_scm_final <- is_scm_exp | (!is_lcm_exp & !is_scy_exp & !is.na(cid_all) & cid_all %in% scm_cids)
  dt[, is_scm := is_scm_final]
  dt[, course_inferred := data.table::fifelse(is_scy_exp, "SCY", data.table::fifelse(is_scm_final, "SCM", "LCM"))]
  dt[]
}


#' Convert detected short-course swimming marks to long-course equivalent
#'
#' Runs [detect_swimming_scm()] (unless `is_scm` is already present) and shifts
#' SCM performances onto the 50m long-course scale via `perf_lcm = perf - offset`
#' (higher `perf` = faster, so subtracting the positive SCM advantage brings
#' 25m swims down to 50m equivalent).
#'
#' @param results Swimming results table with `event_id` and `perf`.
#' @param default_offset Fallback SCM-to-LCM log-perf offset when
#'   `course_offset` is missing or non-finite (default `0.032`, ~3.2%).
#' @param replace_perf Logical; if `TRUE`, overwrite `perf` with `perf_lcm`
#'   (preserving original in `perf_raw`). Default `FALSE` keeps `perf` intact
#'   and attaches `perf_lcm`.
#' @inheritParams detect_swimming_scm
#' @return A `data.table` with `is_scm`, `course_inferred`, and `perf_lcm`.
#' @export
convert_swimming_to_lcm <- function(results,
                                    default_offset = 0.032,
                                    replace_perf = FALSE,
                                    empirical = TRUE,
                                    wr_margin = 0.006,
                                    emp_threshold = 0.017,
                                    min_cmp = 5L) {
  dt <- if ("is_scm" %in% names(results)) {
    .one_copy_dt(results)
  } else {
    detect_swimming_scm(
      results,
      empirical = empirical,
      wr_margin = wr_margin,
      emp_threshold = emp_threshold,
      min_cmp = min_cmp
    )
  }
  if (!nrow(dt)) {
    dt[, perf_lcm := numeric()]
    return(dt[])
  }
  off <- if ("course_offset" %in% names(dt)) as.numeric(dt$course_offset) else rep(as.numeric(default_offset), nrow(dt))
  off[!is.finite(off)] <- as.numeric(default_offset)
  off <- pmin(pmax(off, 0.005), 0.050)
  dt[, perf_lcm := ifelse(is_scm & is.finite(perf), perf - off, perf)]
  if (isTRUE(replace_perf)) {
    if (!"perf_raw" %in% names(dt)) dt[, perf_raw := perf]
    dt[, perf := perf_lcm]
  }
  dt[]
}
