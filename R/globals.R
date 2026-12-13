# The upper clip applied to an actual gold share before it enters a logit.
# One definition: games.R and economic.R each carried their own 0.999, so
# tuning one silently diverged from the other.
.citius_logit_clip <- 0.999

# Declare data.table non-standard-evaluation symbols so R CMD check stays quiet.
utils::globalVariables(c(
  ".", ".N", ".SD",
  # results schema
  "ability", "ability_raw", "age", "athlete_id", "athlete_name", "birthdate",
  "cv_prior", "date", "discipline", "distance", "event_id", "indoor",
  "is_technical", "legal", "mark", "mark_string", "orientation", "perf",
  "place", "prob", "round", "sex", "sex_code", "sport", "race_code", "value_raw",
  "wind",
  # ability estimation
  "kappa", "last_date", "n", "n_eff", "prior_mu", "shrinkage", "sigma",
  "sigma_between", "sigma_raw", "sigma_rob", "sigma_target", "tactical",
  "tier_adj", "w",
  # context effects
  "eff", "r_adj", "resid", "resid2", "round_class", "tier_class",
  # calibration
  "a_i", "c_new", "c_r", "calibrated", "cond_share", "condition_sd",
  "foul_rate", "n_in_race", "n_multi_races", "n_obs", "n_races", "noise_var",
  "offset", "precision", "race_key", "sensitivity", "sensitivity_raw",
  "sigma_e", "sigma_within", "slope", "slope_adj", "sxx", "tactical_index", "y"
))
utils::globalVariables(c("shared", "implausible"))
utils::globalVariables(c("family", "dev", "n_ages", "peak_age", "effect",
                         "age_now", "age_ref", "age_shift", "ou_shift", "N",
                         ".yr", ".cal_yr", ".d", ".da", ".a0", ".y1", ".y2",
                         ".slope", ".amid", ".sd_s"))
utils::globalVariables(c("supported", "plateau_lo", "plateau_hi", "min_density"))
utils::globalVariables(c("peak_identified"))
utils::globalVariables(c("country", "athlete_name", "implied", "p_gold", "p_medal"))
utils::globalVariables(c("w_total", "idx", "n_tot", "err", "half_life", "mae",
                         "stale_years", "gap"))
utils::globalVariables(c("hl", "identified"))
utils::globalVariables(c("prob", "hit", "brier", "brier_base", "logloss",
                         "logloss_base", "base", "field", "bin", "observed",
                         "mean_predicted", "skill"))
utils::globalVariables(c("z", "df", "comp_start", "comp_name"))
utils::globalVariables(c("ability_se"))
utils::globalVariables(c("beta", "wind_adj", "r2", "dev"))
utils::globalVariables(c("venue_city", "venue_stadium", "high"))
utils::globalVariables(c("nat_in_games", "meet_code"))
utils::globalVariables(c("venue", "venue_adj", "effect", "comp_name"))
utils::globalVariables(c("level", "context_adj", "surface"))
utils::globalVariables(c("lev_eff", "ath_eff", "le", "ven_eff", "ve"))
utils::globalVariables(c(
  "neighbour_event_id", "implied_raw", "implied_pctl", "w_race", "w_neighbour",
  "ability_raw_new", "ability_new", "nb_ability_raw", "nb_pctl",
  "tgt_ability_raw", "tgt_prior_mu", "tgt_shrinkage", "tgt_w_total", "tgt_n_eff",
  "pctl"
))
utils::globalVariables(c(
  "own_var", "own_w", "nb_raw", "nb_var", "nb_w", "nb_v", "nb_wv", "nb_sw",
  "nb_swv", "tau2", "sigma2_target"
))
utils::globalVariables(c("published_utc"))
# thin_record.R
utils::globalVariables(c(
  "own_prior", "i.own_prior", "ability_event_prior", "own_prior_applied",
  "gap", "gap_days", "gap_offset", "i.offset", "offset",
  ".R", ".wR", ".kR", ".L", ".new", "i..R", "i..wR", "i..kR", "i..L", "blend_a", "blend_applied", "blend_wR"
))
# v8 (course_clean.R, plackett_luce.R, v8_ratings.R)
utils::globalVariables(c(
  "is_scm", "course_inferred", "perf_lcm", "perf_raw", "course",
  "ath_lcm_med", "diff_lcm", "n_cmp", "med_diff", ".cid",
  "race_id", "score", "p_gold_v8", "p_gold_v7", "p_medal_v8", "p_medal_v7", "..keep",
  "competition_id", "perf_z", ".has_lcm", ".z", ".is_fin", ".is_t1", ".d_ord", ".is_maj", ".key"
))
