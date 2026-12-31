# citius <img src="man/figures/logo.png" align="right" height="139" alt="citius hex logo" />

> Performance modelling and outcome simulation for major games athletics and swimming

`citius` turns competition result histories into the things you actually want to
know before a final: who wins, who medals, and how likely anyone is to break a
given mark.

Named for *Citius, Altius, Fortius*.

## What it does

1. **Sources** full result histories from World Athletics and World Aquatics —
   every performance, not top-lists.
2. **Estimates** each athlete's latent ability per event, with recency decay,
   empirical-Bayes shrinkage, and adjustment for the fact that heats are coasted
   and minor meets are shallow.
3. **Simulates** the event thousands of times, drawing shared race conditions
   and per-athlete performance, to produce medal and mark probabilities.

## Quick start

```r
library(citius)

# 1. Harvest histories for the athletes you care about
ids  <- vapply(c("Kishane Thompson", "Noah Lyles", "Letsile Tebogo"),
               \(n) athletics_find_athlete(n)$athlete_id[1], numeric(1))
hist <- data.table::rbindlist(lapply(ids, athletics_athlete_results), fill = TRUE)

# 2. Measure the model's parameters from the data
#    add_race_key() builds a rough competition|event|round|date key: it cannot
#    separate heats, and rows with no competition_id pool together. Fine for a
#    demo; for a real calibration use the corpus build (see Design notes).
cal <- calibrate(add_race_key(hist))

# 3. Estimate ability and simulate
sprint <- hist[event_id == "AT-100Metres-M" & legal == TRUE]
ab  <- estimate_ability(sprint, calibration = cal)
sim <- simulate_event(ab, n_sims = 50000, calibration = cal)

medal_probs(sim)
prob_better_than(sim, 9.80, who = "any")
```

Swimming has its own source functions, `aquatics_competitions()`,
`aquatics_disciplines()` and `aquatics_results()`, but their rows are not the
same shape as the athletics ones. `aquatics_results()` returns no
`competition_id`, `race_code`, `venue_country` or `result_score`, its
`athlete_id` is character rather than integer, and it adds feed-specific columns
(`heat_name`, `heat_place`, `lane`, `reaction_time`, `fina_points`, `split_50`,
`age_at_result`). The caller must add `competition_id` (and a `race_key`)
before calibrating; `citiusdata/scripts/harvest_swimming_meets.R` shows how.

## Design notes

**Nothing is hand-tuned.** Every parameter that affects an answer is measured by
`calibrate()`: within-athlete spread, the size of the shared race shock, round
and tier offsets, how informative each context is, per-athlete condition
sensitivity, foul rates, and whether an event's races skew slow. The event
registry carries coarse fallbacks so the simulator runs before any harvest, but
those are labelled placeholders, not estimates.

**Whole fields are what make it work.** Splitting `perf = athlete + race +
residual` is the only way to tell "off day" apart from "slow race for everyone",
and it needs performances that shared a race. `add_race_key()` only
approximates those groupings from athlete histories: its key is
competition|event|round|date, so every heat of a round merges into one
pseudo-race, and rows with no `competition_id` (about half the athletics
athlete-endpoint rows, where the feed sends 0) all pool into one race per
event, round and date. A real calibration comes from the corpus build
(`citiusdata/scripts/build_athletics_corpus.R`), which keeps the authoritative
race keys.

**Everything is on an oriented log scale.** `to_perf()` maps marks to a space
where higher is always better, so a 9.58s sprint and an 8.95m long jump are
directly comparable to the models.

**The event registry is the source of truth.** `citius_events()` records which
events are *tactical* (championship finals decouple time from placing) and which
are *technical* (fouls are a discrete failure mode, not a bad mark). These flags
change how ability and variance are estimated.

**Shared conditions move marks; sensitivity moves medals.** A race shock common
to the whole field cancels out of every pairwise comparison, so on its own it
affects `prob_better_than()` and leaves medal probabilities untouched. What
reorders the field is athlete-specific *sensitivity* to that shock — an
interaction, estimated per athlete by `calibrate()`.

## Data sources

| Sport | Source | Auth |
|-------|--------|------|
| Athletics | World Athletics (via community REST wrapper) | none |
| Swimming | World Aquatics official API | none |

## Status

The ability model, simulator, round progression (`R/rounds.R`), aging curves
(`R/aging.R`), calibration (`R/calibrate.R`) and the Plackett-Luce podium model
(`R/plackett_luce.R`, model v8, athletics and swimming) are implemented and
tested against live data. Calibration and backtests are run from the scripts
in the sibling `citiusdata` repo (`scripts/backtest_athletics.R`,
`backtest_swimming.R`, `backtest_championships.R`); measured results are in
`model-card.json` and in the verse-level `docs/reference/backtests.md`.
What is still open is tracked in the verse-level `NEXT-STEPS.md`.

## License

MIT
