# CLAUDE.md

Guidance for Claude Code working in the `citius` R package (sport-agnostic latent athlete ability & event simulation for major multi-sport games; athletics and swimming built out).

## Two core abstractions

1. **Oriented performance scale (`R/marks.R`):** every model operates on `perf = orientation * log(mark)`, so **higher is always better** and multiplicative spread is scale-invariant and positive. **Never compare raw marks across events — always go through `to_perf()`.**
2. **Event registry (`R/events.R`):** `citius_events()` is the source of truth (`orientation`, `tactical`, `technical`, `cv_prior`). `match_event()` returns `NA` on unknown names — **never add fuzzy fallback matching** (silently snapping an unknown event corrupts athlete histories).

## Everything is measured, nothing is assumed

**Hard rule: no hand-tuned constants in models.** Every parameter affecting predictions is estimated by `calibrate()`. `cv_prior` is only a fallback placeholder (check `calibration$events$calibrated`).

## Read before changing models (`../docs/reference/`)

| Before touching… | Read |
|---|---|
| `calibrate()`, aging, decay, tail fits | [calibration-measured-values.md](../docs/reference/calibration-measured-values.md) |
| estimation or simulation path | [silent-bugs.md](../docs/reference/silent-bugs.md) |
| conditions, tiers, rounds, extensions | [modelling-traps.md](../docs/reference/modelling-traps.md) |
| sources / corpus coverage | [harvesting.md](../docs/reference/harvesting.md) |
| skill numbers / comparing calibrations | [backtests.md](../docs/reference/backtests.md) |
| large tables / storage formats | [storage-formats.md](../docs/reference/storage-formats.md) |
| `tier`, `race_code`, `meet_tier`, `meet_code` | [tier-terminology.md](../docs/reference/tier-terminology.md) |

Full incidents live in `../docs/incidents/`. **Silent-bug pattern:** bugs here change numbers without erroring or failing tests — always sanity-check recognised athletes and verify outliers are real before filtering.

## Performance & conventions

- **Never loop in R over simulations or athlete groups.** Keep `.rank_desc()` on `frankv()`, keep `estimate_ability()`'s tactical trim vectorised (no per-group `.SD[...]`), and always pass `estimate_ability(only = <athlete_ids>)` when scoring known races (benchmarks in `../docs/reference/claude-md-detail.md`).
- `data.table` throughout; declare NSE symbols in `R/globals.R`; `snake_case` columns.
- **Adapter schema caveat:** goal is one canonical schema across feeds, but `aquatics_results()` still differs from athletics (character `athlete_id`, missing `competition_id`/`race_code`, extra feed columns — see `../docs/reference/claude-md-detail.md`). Never assume two adapters line up without checking.
