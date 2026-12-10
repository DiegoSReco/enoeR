# enoeR <img src="man/figures/logo.png" align="right" height="139" alt="" />

<!-- badges: start -->
[![R-CMD-check](https://github.com/DiegoSReco/enoeR/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/DiegoSReco/enoeR/actions/workflows/R-CMD-check.yaml)
[![Codecov test coverage](https://codecov.io/gh/DiegoSReco/enoeR/branch/master/graph/badge.svg)](https://app.codecov.io/gh/DiegoSReco/enoeR?branch=master)
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)
<!-- badges: end -->

> **Download and process Mexico's National Survey of Occupation and Employment (ENOE) microdata directly from INEGI.**

***

## Overview

`enoeR` provides a clean, reproducible R interface for working with the
**ENOE** (*Encuesta Nacional de Ocupación y Empleo*) microdata, Mexico's
primary household labour force survey published quarterly by
[INEGI](https://www.inegi.org.mx/programas/enoe/15ymas/).

The package:

- Automatically resolves the correct download URL for all survey
  editions (2005 – present), including the post-COVID **ENOE-N** redesign
- Loads any combination of the five questionnaire modules (.csv format) in a single
  ZIP download
- Supports multi-period batch downloads with retry logic
- Provides helpers to assemble long-format `data.table` panels across
  quarters
- Joins the five tables of a quarter with INEGI's identification keys, at
  person or household level, with built-in data-quality checks
- Builds an individual or household **rotating panel** across quarters,
  following INEGI's tracking rules

***

## Survey editions covered

| Period                   | Edition  | URL pattern                          |
|--------------------------|----------|--------------------------------------|
| 2005 Q1 – 2020 Q1        | ENOE     | `{year}trim{q}_csv.zip`              |
| 2020 Q2                  | ETOE ⚠  | _Not available — telephone survey_   |
| 2020 Q3 – 2022 Q4        | ENOE-N   | `enoe_n_{year}_trim{q}_csv.zip`      |
| 2023 Q1 onwards          | ENOE     | `enoe_{year}_trim{q}_csv.zip`        |

***

## Tables available

| Code   | Module (Spanish)                                | Key content                     |
|--------|-------------------------------------------------|---------------------------------|
| `sdem` | Características sociodemográficas (SDEM)        | Demographics, education, wages  |
| `coe1t`| Cuestionario de Ocupación y Empleo 1 (COE1)     | Employment status, hours        |
| `coe2t`| Cuestionario de Ocupación y Empleo 2 (COE2)     | Secondary job, earnings detail  |
| `hog`  | Cuestionario de Hogar (HOG)                     | Household composition           |
| `viv`  | Cuestionario de Vivienda (VIV)                  | Dwelling characteristics        |

***

## Installation

```r
# Development version from GitHub
# install.packages("remotes")
remotes::install_github("DiegoSReco/enoeR")
```
If error use `force = TRUE` to force installation.

***
## Quick start

### Single quarter

```r
library(enoeR)

# Load all five tables for Q1 2024
q1_2024 <- enoeR::enoe_load(2024, 1)

# Access tables
q1_2024$sdem    # socio-demographic
q1_2024$coe1t   # occupation module 1

# Load only selected tables
q1_2024 <- enoeR::enoe_load(2024, 1, tables = c("sdem", "coe1t"))
```

### Multiple quarters

```r
# All quarters 2022–2024
enoe_list_output <- enoeR::enoe_list(2022, 2024)

# Print download metadata
enoeR::enoe_meta(enoe_list_output)

# Access a specific quarter
sdem_2023q1 <- enoe_list_output$enoe_2023_t1$sdem
```

### Extract and stacked

```r
library(data.table)

# Extract SDEM from all quarters as a list
sdem_list <- enoeR::enoe_extract(enoe_list_output, "sdem")

# Stack into a single long data.table
sdem_all <- enoeR::enoe_stack(enoe_list_output, "sdem")
sdem_all[, .N, by = period]
```

### Join the tables of a quarter

```r
q <- enoeR::enoe_load(2019, 1)

# One row per resident: SDEM + COE1T + COE2T + HOG + VIV
persons    <- enoeR::enoe_join(q, level = "person")      # "personal" also works
# One row per household: HOG + VIV
households <- enoeR::enoe_join(q, level = "household")

# Only complete interviews of residents aged 12-98 (INEGI rules)
persons <- enoeR::enoe_join(q, level = "person", filter_valid = TRUE)

attr(persons, "enoe_checks")   # duplicated keys, unmatched rows, row counts
```

Keys follow INEGI: `ent, con, v_sel` (dwelling) + `n_hog, h_mud` (household)
+ `n_ren` (person). `cd_a`, `tipo`, `mes_cal` and `ca` are added when present
in both tables (2020 Q3 onwards). Column names are returned in lower case.
Duplicated keys raise a warning, and a join that changes the row count is an
error.

### Rotating panel

```r
x <- enoeR::enoe_list(2016, 2020, end_q = 1, tables = "sdem")

# Individual panel, complete interviews only
panel <- enoeR::enoe_panel(x, level = "person", filter_valid = TRUE)

# Household panel observed at least twice
hh <- enoeR::enoe_panel(x, level = "household", min_waves = 2)

# Restrict to one sample (2020 Q3 onwards)
enoeR::enoe_panel(x, sample = "face_to_face")   # tipo == 1
enoeR::enoe_panel(x, sample = "phone")          # tipo == 2

attr(panel, "enoe_checks")$retention
```

ENOE is a rotating panel: a dwelling is interviewed five times (`n_ent` 1-5),
so at most 4/5 of the sample can be followed between consecutive quarters.

- INEGI **reuses the dwelling key**: after the fifth interview it can come back
  with `n_ent = 1` for another household or person. `enoe_panel()` starts a
  new `spell` whenever `n_ent` does not advance by the calendar gap, and
  `panel_id` is `slot_id#spell`.
- By default the **complete sample** is used (face-to-face and phone). In
  2020 Q3-2022 Q4 (ENOE-N) phone households are interviewed monthly, so one
  record per id and quarter is kept (`phone_month = "first"` or `"last"`) and
  `n_ent` counts months for them. From 2023 the phone sample (`tipo == 2`)
  is its own quarterly rotation (`n_ent` 1-5) whose keys repeat those of
  other, face-to-face dwellings, so its `slot_id` gets the suffix `-t2` and it
  is followed only within the phone sample (checked on 2023 Q1-2026 Q2 SDEM).
- 2020 Q2 has no ENOE data, so the 2020 Q1 to Q3 gap is two calendar quarters.
- Output columns: `panel_id`, `slot_id`, `spell`, `period`, `year`, `quarter`,
  `period_idx`, `wave`, `n_obs`, `gap`, plus `n_ent_ok`, `age_ok` and `sex_ok`
  flags. Flags are for review; rows are never dropped because of them.
- `enoe_checks` holds duplicates, phone months dropped, rows per period, the
  distribution of observations per unit, retention between quarters and flag
  counts.

Use `fac_tri` (quarterly) or `fac_men` (monthly, with `mes_cal`) as weights
from 2020 Q3, and `fac` before.

**Validation.** [`data-raw/replicate_alvarado_panel.R`](data-raw/replicate_alvarado_panel.R)
rebuilds the panel of Alvarado, Orraca and Cabrera-Hernández (2023, *El
Trimestre Económico* 90(4)): ENOE 2016 Q1-2020 Q1, ages 15-65, northern border
states. It gives 274,693 individuals and 882,866 observations against 274,613
and 882,652 in the paper (within 0.03%).

### Panel from tables you joined yourself

`enoe_panel()` also takes a **named list of `enoe_join()` results**, so you can
choose which tables enter the panel (for example SDEM + COE1T) and keep the
join under your control. Names must end in `{year}_t{quarter}`.

```r
q <- list(
  enoe_2024_t4 = enoe_join(enoe_load(2024, 4, c("sdem", "coe1t")), level = "person"),
  enoe_2025_t1 = enoe_join(enoe_load(2025, 1, c("sdem", "coe1t")), level = "person"),
  enoe_2025_t2 = enoe_join(enoe_load(2025, 2, c("sdem", "coe1t")), level = "person")
)
panel <- enoe_panel(q, level = "person")
```

With pre-joined tables, `filter_valid` has to be applied in `enoe_join()`.
No separate function is needed: `enoe_panel()` detects the input type.

### See the panel: schema, matches and attrition

```r
enoe_schema()                              # tables, keys and the panel unit (Mermaid)

enoe_panel_flow(panel)$flow                # per quarter: followed, design exit, attrition
enoe_panel_plot(panel, "cohorts")          # rotation triangle: units by entry quarter
enoe_panel_plot(panel, "match")            # share of followable units matched next quarter
enoe_panel_plot(panel, "outcome")          # followed / design exit (n_ent = 5) / attrition
enoe_panel_plot(panel, "flow")             # flowchart drawn in R: units followed between quarters
enoe_panel_diagram(panel)                  # same flow as Mermaid text (for GitHub / Quarto)
enoe_diagram_view(enoe_panel_diagram(panel))   # render the Mermaid in Viewer / browser
plot(enoe_schema())                        # same for the schema
```

`match` and `outcome` plots print the counts on the chart. `enoe_panel_plot(panel, "flow")`
is the flowchart drawn inside R, so it shows in the RStudio Plots pane. `enoe_panel_diagram()`
returns the same flow as **Mermaid text**, which only renders in Markdown viewers
(GitHub, Quarto, R Markdown with a mermaid chunk); printed in the R console it is
just text. To see it from R, use `enoe_diagram_view()` (or `plot()`), which opens
the diagram in the RStudio Viewer or your browser (needs internet: it loads
Mermaid from a CDN). This works for `enoe_schema()` too.

```mermaid
flowchart LR
  Q1["2019-Q1<br/>2 units<br/>(2 new)"]
  Q2["2019-Q2<br/>2 units<br/>(1 new)"]
  Q1 -->|"followed 1"| Q2
  Q1 -.->|"attrition 1"| A1(["lost"])
```

`enoe_panel_flow()` separates units that leave **by design** (fifth interview,
`n_ent == 5`) from real **attrition**. Plots need the suggested package
`ggplot2`. The last quarter has no next quarter, so its outcome is `NA`, and
`n_new` in the first quarter is left-censored.

`enoe_schema()` returns a Mermaid diagram that GitHub renders:

```mermaid
erDiagram
  VIV  ||--o{ HOG   : "ent, con, v_sel"
  HOG  ||--o{ SDEM  : "+ n_hog, h_mud"
  SDEM ||--o| COE1T : "+ n_ren"
  SDEM ||--o| COE2T : "+ n_ren"
  PANEL_UNIT ||--o{ SDEM : "observed each quarter"
  PANEL_UNIT {
    string panel_id PK "slot_id#spell"
    string slot_id "ent-con-v_sel-n_hog-h_mud-n_ren"
    int spell "new when n_ent breaks"
    int n_obs
  }
```

A COE record exists only for residents with `r_def = 00`, `c_res` 1 or 3 and
`eda` 12-98. From 2020 Q3, `tipo` and `mes_cal` (and `ca` until 2021 Q2) are
part of the keys.

### Limited memory (Google Colab, Posit Cloud)

`enoe_panel_load()` builds the same panel as `enoe_panel(enoe_list(...))`, one
quarter at a time:

```r
panel <- enoe_panel_load(2023, 2024, level = "person", filter_valid = TRUE)

# Smaller still: keep only the columns you need, and cache downloads on disk
panel <- enoe_panel_load(2023, 2024, filter_valid = TRUE,
                         vars = c("ingocup", "hrsocup", "anios_esc"),
                         cache_dir = "enoe_cache")
```

Peak memory, SDEM persons 2023 Q1 - 2024 Q4 (8 quarters, 2.8 million rows,
`filter_valid = TRUE`, R 4.5 on Windows, includes the R session):

| Call | Peak | Panel size |
|---|---|---|
| `enoe_panel(enoe_list(...))` | 4.7 GB | 1.6 GB |
| `enoe_panel_load()` | 2.7 GB | 1.6 GB |
| `enoe_panel_load(vars = ...)`, 3 extra columns | 0.9 GB | 0.6 GB |

R keeps a function's argument in memory until the function returns, so in
`enoe_panel(enoe_list(...))` the raw quarters and the panel coexist.

### Transitions between labour states (formal, informal, desempleo, PNEA)

```r
panel <- enoe_panel(enoe_list(2023, 2024, tables = "sdem"), "person", filter_valid = TRUE)
tr    <- enoe_panel_transitions(panel)            # age 15-98, fac_tri; se = TRUE needs `survey`

tr[from_state == "formal", .(from_period, to_state, share_of_origin)]       # where do they go?
tr[to_state == "informal", .(to_period, from_state, share_of_destination)]  # where do they come from?
attr(tr, "enoe_transitions")$retention                                      # share followed

enoe_transitions_plot(tr, "formal", "destination")   # stacked bars, incl. "Left panel"
enoe_transitions_plot(tr, "informal", "origin")      # stacked bars, incl. "Entered panel"
enoe_panel_sankey(tr)                                # multi-quarter Sankey (ggplot2 only)

# palette = "classic" (default), "okabe_ito" (colour-blind safe) or "arctic";
# `colors` overrides single states, e.g. colors = c(formal = "#1B4F72")
enoe_transitions_plot(tr, "formal", palette = "okabe_ito")
enoe_panel_sankey(tr, palette = "arctic")
```

States come from SDEM precoded fields only: formal `clase2 == 1 & emp_ppal == 2`,
informal `clase2 == 1 & emp_ppal == 1` (INEGI's TIL1 numerator), desempleo
`clase2 == 2`, PNEA `clase1 == 2`, in INEGI's universe (`r_def = 00`, `c_res` 1
or 3, `eda` 15-98). Persons not found in the next quarter are `salio_panel`,
persons new in a quarter are `entra_panel`; they are reported, not dropped,
because follow-up is not random. Destination shares use the weight of the
origin quarter, origin shares the weight of the destination quarter; with
`entrants = "residual"` all followed flows keep the origin weight and
*entra al panel* is the residual of the destination stock (Sankey nodes add
up; this is what reproduces CONASAMI's origin chart). Only
calendar-consecutive quarters are linked.
`data-raw/replicate_conasami_transitions.R` validates these functions against
CONASAMI's August 2026 report (2023 Q1 - 2026 Q2).

<img src="man/figures/transitions-destination-formal.png" width="100%" alt="Stacked bars: destination of formal workers, 2023-2026" />

<img src="man/figures/transitions-sankey.png" width="100%" alt="Sankey of labour-state transitions, 2023-2026" />

*Destination of formal workers and Sankey of labour states, ENOE SDEM 2023 Q1 -
2026 Q2 (population 15+, `fac_tri`; palette `"okabe_ito"`).
Built with `data-raw/readme_figures.R`.*

**Validation against CONASAMI (August 2026 report, pp. 23-26).** Over the 130
bar cells of the destination-of-formal and origin-of-informal charts the mean
absolute difference is 0.06 pp (maximum 0.37 pp); from 2024 Q2 on every bar
differs by at most 0.05 pp. The paper's values were read off its charts
(about ±0.1 pp). The 2023 transitions differ more because INEGI reused person
keys in 2023 and CONASAMI appears to follow about 0.29 M more people than
`enoe_panel()`, which treats those keys as new units (this is a likely
explanation, not confirmed with the authors). `entrants = "residual"` is the
choice that matters most for the origin chart. See `NEWS.md` and the header
of the script for the full table.

### Check against INEGI published figures (In Progress)

```r
est <- enoe_indicators(x)                      # PEA, ocupados, tasa de desocupacion...

# Token in the INEGI_TOKEN environment variable; series ids from INEGI's BIE
ref <- enoe_reference(c(pea = "<series id>", ocupados = "<series id>"))
enoe_benchmark(est, ref, tol_rel = 0.005, tol_pp = 0.1)
```

`enoe_indicators()` uses INEGI's rules (`r_def = 00`, `c_res` 1 or 3, `eda`
15-98, `clase1`, `clase2`) with `fac_tri` (or `fac` before 2020 Q3). Counts are
compared in relative terms and rates in percentage points. The tolerances are
conventions to set, not INEGI figures. Standard errors are not computed yet.

***

## Cheat sheet

A two-page cheat sheet (Posit style) summarises the workflow, from download to
transitions and validation:
[`cheatsheet/enoeR-cheatsheet.pdf`](cheatsheet/enoeR-cheatsheet.pdf). Rebuild it
with `Rscript cheatsheet/build.R` (needs Chrome or Edge; it also checks that
every function on the sheet is exported).

[![enoeR cheat sheet, page 1](cheatsheet/enoeR-cheatsheet-p1.png)](cheatsheet/enoeR-cheatsheet.pdf)

***

## Function reference

| Function | Description |
|---|---|
| `enoe_load(year, n_trim, tables, quiet, timeout)` | Download a single quarter |
| `enoe_list(start_year, end_year, ...)` | Batch download across multiple quarters |
| `enoe_extract(enoe_list_output, table_name)` | Extract one table from all quarters |
| `enoe_stack(enoe_list_output, table_name)` | Stack table into one long `data.table` |
| `enoe_meta(enoe_list_output)` | Print download metadata |
| `enoe_join(x, level, filter_valid, checks)` | Join the tables of a quarter at `"person"` or `"household"` level, with data-quality checks |
| `enoe_panel(enoe_list_output, level, sample, phone_month, min_waves, ...)` | Long rotating panel at `"person"` or `"household"` level, from `enoe_list()` output or from a named list of `enoe_join()` results |
| `enoe_panel_flow(panel)` | Units followed, leaving by design and lost to attrition per quarter, plus cohort counts |
| `enoe_panel_plot(panel, type)` | `ggplot2` plots: `"cohorts"`, `"match"`, `"outcome"`, `"flow"` |
| `enoe_panel_transitions(panel, age, weight, entrants, se)` | Weighted transitions between consecutive quarters among formal, informal, desempleo, PNEA, plus entra / salio del panel |
| `enoe_transitions_plot(tr, state, direction, palette)` | Stacked bars: destination (or origin) of the people in one state |
| `enoe_panel_sankey(x, min_flow, entry_exit, palette)` | Multi-quarter Sankey of labour states drawn with `ggplot2` |
| `enoe_panel_diagram(panel)` | Mermaid flowchart with the number of units followed between quarters, design exits and attrition |
| `enoe_diagram_view(x)` / `plot(x)` | Render the output of `enoe_panel_diagram()` or `enoe_schema()` in the RStudio Viewer or browser (Mermaid via CDN) |
| `enoe_schema(include_panel)` | Mermaid diagram of the tables, keys and panel unit |
| `enoe_indicators(enoe_list_output)` *(in progress)* | PEA, ocupados, desocupados and rates from SDEM with INEGI's rules |
| `enoe_benchmark(estimates, reference, tol_rel, tol_pp)` *(in progress)* | Compare estimates with published figures |
| `inegi_series(ids, token, source, area)` / `enoe_reference(series, scale)` *(in progress)* | Download series from INEGI's indicators API (token in `INEGI_TOKEN`) |

### Examples by function

```r
library(enoeR)

# enoe_load(): one quarter, selected tables
q <- enoe_load(2019, 1, tables = c("sdem", "coe1t"), quiet = TRUE)

# enoe_list(): several quarters (2020 Q2 is skipped: ETOE)
x <- enoe_list(2019, 2020, end_q = 3, tables = c("sdem", "hog"))

# enoe_meta(): what was downloaded, and what failed
enoe_meta(x)

# enoe_extract(): one table per quarter, as a named list
sdem_list <- enoe_extract(x, "sdem")
names(sdem_list)

# enoe_stack(): one long table with a `period` column
sdem_all <- enoe_stack(x, "sdem")
sdem_all[, .N, by = period]

# enoe_join(): a quarter, or every quarter of an enoe_list() result
persons_q  <- enoe_join(q, level = "person")
households <- enoe_join(x, level = "household")   # named list, one per quarter
attr(persons_q, "enoe_checks")

# enoe_panel(): individuals followed across quarters
panel <- enoe_panel(x, level = "person", filter_valid = TRUE)
panel[, .N, by = n_obs]                  # units by number of observations
attr(panel, "enoe_checks")$flags         # n_ent / age / sex consistency

# Households seen in at least three quarters
hh3 <- enoe_panel(x, level = "household", min_waves = 3)
```

***

## Development roadmap

- [x] `enoe_load()` — single quarter, all tables - March 11, 2026
- [x] `enoe_list()` — multi-period batch with retries - March 19, 2026
- [x] `enoe_meta()` — print meta data of the download
- [x] `enoe_stack()` / `enoe_extract()` — cross-sectional assembly helpers
- [x] `enoe_join()` — join the tables of a quarter (person / household)
- [x] `enoe_panel()` — rotating panel (person / household), validated against Alvarado et al. (2023)
- [x] `enoe_panel_flow()` / `enoe_panel_plot()` / `enoe_schema()` — matches, attrition and schema
- [x] `enoe_panel_transitions()` / `enoe_transitions_plot()` / `enoe_panel_sankey()` — labour-state transitions, validated against CONASAMI (2026)
- [ ] `enoe_indicators()` / `enoe_benchmark()` — comparison with INEGI figures (in progress: first real comparison pending token and series ids)
- [ ] `enoe_codebook()` — variable labels from INEGI dictionaries

***

## Citation

```
@software{enoeR2025,
  author  = {DiegoSReco},
  title   = {{enoeR}: Download and Process Mexico's ENOE Labour Force Survey Microdata},
  year    = {2025},
  url     = {https://github.com/DiegoSReco/enoeR}
}
```

***

## Data source

INEGI. *Encuesta Nacional de Ocupación y Empleo (ENOE), población
de 15 años y más de edad*. Instituto Nacional de Estadística y Geografía.
<https://www.inegi.org.mx/programas/enoe/15ymas/>
