# enoeR (development version)

## Breaking changes

* `enoe_load()`: the first argument is now `year` (it was `año`). CRAN
  requires ASCII R code, and a non-ASCII argument name cannot be escaped.
  Positional calls such as `enoe_load(2024, 1)` are unchanged; calls with
  `año = ...` must use `year = ...`.

## CRAN preparation

* New `enoe_toy`: a small synthetic object shaped like `enoe_list()` output
  (not INEGI data), so examples run offline. Examples of all functions that
  do not download data are now runnable.
* `enoe_load()` stops with an informative error of class
  `enoe_download_error` when INEGI cannot be reached or the file is missing
  or not a ZIP, and has a `timeout` argument (default 1800 s; connection
  timeout 60 s). `enoe_list()` still retries and skips failed quarters.
* Progress messages are ASCII; `enoe_list()` prints its summary table with
  `message()`, so `suppressMessages()` silences it.
* Added `tests/testthat.R` so `R CMD check` runs the test suite.
* Declared data.table / ggplot2 column names as global variables and
  imported `:=`, `.N` and `utils::unzip()`.
* Package URLs point to <https://github.com/DiegoSReco/enoeR>.

## Bug fixes

* `enoe_panel_transitions()` no longer fails with "'fac_tri' has missing values
  in the universe" on panels that mix quarters before and after 2020 Q3: it
  uses `fac` / `est_d` before and `fac_tri` / `est_d_tri` from then on, as
  documented. The default of `strata` is now `NULL`.

## New features

* `enoe_panel_load()`: downloads and builds the panel one quarter at a time,
  for machines with limited RAM. Same output as `enoe_panel(enoe_list(...))`;
  optional `vars` (keep only some columns) and `cache_dir`.
* `enoe_panel()` and `enoe_join()` use less memory and `enoe_panel()` is much
  faster, with identical output: tables are no longer copied twice, joins add
  columns by reference instead of `merge()`, quarters are stacked column by
  column, and within-id variables are computed on the sorted vectors instead of
  grouping by id. On 4 quarters of SDEM, peak memory fell from 3.0 to 2.1 GB
  and time from 181 to 14 s.
* `enoe_panel_transitions()`: weighted transitions of persons between
  consecutive quarters of an `enoe_panel()` among *formal* (`clase2 == 1` and
  `emp_ppal == 2`), *informal* (`emp_ppal == 1`), *desempleo* (`clase2 == 2`)
  and *PNEA* (`clase1 == 2`), plus *salio del panel* and *entra al panel*.
  Returns `n` (origin-quarter weights), `n_dest` (destination-quarter
  weights), `n_unweighted`, `share_of_origin` ("where do they go?") and
  `share_of_destination` ("where do they come from?"); optional design-based
  standard errors with `survey` (`se = TRUE`). Quarters that are not
  consecutive (2020 Q2) are never linked; retention by quarter and by origin
  state is attached. `entrants = "residual"` keeps origin weights for every
  followed flow and makes *entra al panel* the residual of the destination
  stock (one flow matrix whose Sankey nodes add up; this reproduces
  CONASAMI's origin view).

* `enoe_transitions_plot()`: stacked bars of the destination (or origin) of
  the people in one state, and `enoe_panel_sankey()`: multi-quarter Sankey
  diagram drawn with `ggplot2` only. All plot text is in English (state
  labels "Unemployed", "Not in labour force", "Entered panel", "Left panel",
  "(stays)"); the state codes in the data are unchanged. Both functions take
  `palette = "classic"` (default), `"okabe_ito"` (colour-blind safe) or
  `"arctic"`; `colors` now defaults to `NULL` and overrides single states of
  the palette.

* `data-raw/replicate_conasami_transitions.R`: validation against CONASAMI,
  "Informe mensual sobre el comportamiento de la economia, Agosto 2026"
  (transitions 2023 Q1 - 2026 Q2).

* `survey` added to Suggests. Documentation is now generated with roxygen2
  (`man/`).

* `enoe_list()`: Retrieve the full catalogue of available ENOE quarters.
  Returns a `data.frame` with columns `year`, `quarter`, `survey` (ENOE /
  ENOE-N), and `url`, covering 2005 Q1 through the latest published period.
  Useful for inspecting coverage before calling `enoe_load()`.

* `enoe_metadata()`: Access variable-level metadata for any ENOE module.
  Returns a `data.frame` with `variable`, `label`, `type`, and `module`
  columns sourced from the official INEGI data dictionary. Accepts a `module`
  argument (`"sdem"`, `"coe1t"`, etc.) and an optional `lang` argument
  (`"es"` / `"en"`) for label language.

## Bug fixes

* `enoe_panel()`: from 2023 Q1 the phone sample (`tipo == 2`) is a separate
  rotating sample whose identification keys repeat those of other,
  face-to-face dwellings (person-key collisions in the complete-interview
  universe: 26,980 in 2023 Q1, falling to 0 in 2025 Q2 and 13,221 in
  2026 Q2; the key plus `tipo` is always unique). Colliding records were
  treated as duplicated monthly phone records and dropped, and a
  face-to-face person could be matched to a phone person with the same key.
  They now get their own `slot_id` (suffix `-t2`). Quarters before 2023 are
  unchanged.

# enoeR 0.1.0

## New features

* `enoe_load()`: Download a single quarter. Supports all five ENOE modules
  (`sdem`, `coe1t`, `coe2t`, `hog`, `viv`) with automatic URL resolution for
  ENOE (2005–2020 Q1), ENOE-N (2020 Q3–2022 Q4), and ENOE (2023+).
