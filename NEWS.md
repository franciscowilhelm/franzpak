# franzpak 0.4.2

This release fixes a bug in `scoreItemsMultiFast()` that could assign scale scores
to the wrong rows. If you used it on data with missing items, please update and
recompute the scores. `scoreItemsMulti()` was not affected with default settings.

## Bug fixes

* `scoreItemsMultiFast()` now always returns one score per input row, in the
  original order. Previously, rows with missing items (including those blanked by
  `exclude = TRUE`) were dropped separately for each scale. If several scales lost
  the same number of rows, **scores were silently assigned to the wrong rows**;
  otherwise an error usually occurred.
* `scoreItemsMultiFast()` now applies `exclude = TRUE` to each scale separately.
  Previously, excluding a row on one scale also removed its answers from other
  scales in the same call that share items (e.g. a subscale and its total scale).
* `scoreItemsMultiFast()` now returns a single score for a data frame with one row,
  rather than one value per item.
* `scoreItemsMulti()` now keeps scores aligned with the input rows when called with
  `missing = FALSE`, giving `NA` for incomplete rows instead of dropping them. With
  `totals = TRUE`, rows without any answer, including excluded rows, are `NA`
  instead of 0.

## Changes in behaviour

* `scoreItemsMultiFast()` now scores rows on their available items by default
  (`missing = TRUE`). With `missing = FALSE`, incomplete rows are `NA`.
* `scoreItemsMulti()` and `scoreItemsMultiFast()` now warn if a scale has reversed
  items and `min` or `max` is not supplied. For `scoreItemsMulti()`, this includes
  automatically reversed items. Items are then recoded using the observed range,
  which gives wrong scores if an endpoint of the response scale was never chosen.

# franzpak 0.4.1

* `RSA_mplus()` is deprecated in franzpak and now forwards to the canonical
  implementation in the `rsahelpers` package.

# franzpak 0.4.0

## Background jobs (`bgjm_*`): new mirai engine

* Background-job execution was migrated from **callr** to **mirai**. Jobs now
  run on a dedicated daemon pool (compute profile `"franzpak"`, started lazily;
  configure with `bgjm_daemons()` or `options(franzpak.bgjm_daemons=)`). On top
  of mirai, franzpak adds a named job registry and per-job filesystem/artifact
  capture (each job gets its own directory; stdout/stderr and any files written
  during the run are collected under `artifacts/`).
* `bgjm_collect()` and `bgjm_result()` **block** until a job resolves (mirroring
  mirai's `m[]`). This is intentional — especially in Quarto / R Markdown
  reports, where returning early would render past unfinished results. Use
  `bgjm_status()` / `bgjm_unresolved()` for non-blocking checks.
* Removed as part of the migration: `bgjm_poll()`, and the `return_strategy` /
  `pass_data_as` arguments.

## New functions

* `bgjm_start_blavaan()` — launch Bayesian SEM jobs (`bsem()`, `bcfa()`,
  `bgrowth()`, `blavaan()`), mirroring `bgjm_start_lavaan()` and forwarding
  sampler arguments (`n.chains`, `burnin`, `sample`, `bcontrol`, `seed`, …)
  through `...`. With `mcmcfile = TRUE` the generated Stan/JAGS files are
  captured as artifacts. (blavaan added to Suggests.)
* `bgjm_result()` — returns just the fitted object, so user code avoids the
  easy-to-miss `bgjm_collect(job)$result` idiom. Blocks and errors like
  `bgjm_collect()`.
* `bgjm_unresolved()` — non-blocking analogue of `mirai::unresolved()` (`TRUE`
  while running, `FALSE` once resolved).

## Mplus coefficient tools

* `coef_table_mplus()` can now display `MODEL CONSTRAINT` `NEW(...)` parameters
  (indirect effects, response-surface (RSA) parameters, and the like), via the
  new `constraints` argument — omitted by default. `constraints = TRUE` shows
  them in a trailing **Other additional parameters** row group; a named
  `c(parameter = outcome)` mapping places them under a specific outcome's columns
  in an **Outcome-specific additional parameters** group (mapped and unmapped can
  be mixed). Significance follows the same credibility-interval / p-value rule as
  the regression rows, and `label_replace` renames the parameter names. A new
  vignette section ("Part 6") and a bundled example (`rsa_constraints.out`)
  demonstrate it.

## Parallelism and CPU budgeting

* New vignette section covering the two layers of parallelism that combine on
  the pool: the outer pool (`bgjm_daemons(W)` workers) and a single job using
  multiple cores inside. Rule of thumb: keep `workers × cores-per-job` within
  your physical cores. Covers lavaan bootstrap (`parallel`/`ncpus`/`iseed` pass
  through `...`; prefer `"snow"` over `"multicore"` inside workers), Mplus
  `PROCESSORS`, and blavaan MCMC chains.
* blavaan MCMC chains can be parallelised with `bcontrol = list(cores =
  n.chains)`; verified to work inside a daemon with near-linear speed-up. The
  earlier caution that this was "fragile" has been corrected.

## Documentation

* The background-jobs vignette and the `bgjm_*` help pages were reworked for
  users without a software background: the job id is a handle (not the model),
  `auto_remove = TRUE` deletes the job directory (including Mplus `.out`), the
  default `output_base = tempdir()` is cleared when R exits, `seed` does **not**
  make a parallel bootstrap or MCMC sampling reproducible (use `iseed` /
  blavaan's `seed`), and Mplus inputs must keep the data file beside the `.inp`.
  Adds a plain-language glossary and a blocking-vs-"frozen prompt" note.

## Known limitations / internal

* Mplus's live console output (its TECH8 progress stream) is **not** captured to
  the job's stdout log — the Mplus subprocess writes it to its own stdout. The
  `.out` artifact (and the parsed `readModels()` result) is the authoritative
  record.
* Internal, unexported groundwork for Mplus progress reporting exists
  (`bgjm_progress()`), but it is **not yet functional**, pending an OS-level
  stdout redirect in the Mplus runner. See the code notes in `R/bgjm.R` and
  `R/bgjm_progress.R`.


# franzpak 0.3.0 – 0.3.3

* Added `coef_table_mplus()` for extracting and formatting MplusAutomation model
  coefficients into publication-ready tables, with automatic Bayes detection,
  `type` / `display_type` options, and two-level (multilevel) support.
* Bayes output reports one-tailed p-values with a message (no more p-value
  doubling).
