# ============================================================
#  enoeR-package.R
#  Package-level documentation and imports
# ============================================================

#' enoeR: Download and Process Mexico's ENOE Labour Force Survey Microdata
#'
#' @description
#' `enoeR` provides a clean, reproducible interface to Mexico's National
#' Survey of Occupation and Employment (**ENOE** — *Encuesta Nacional de
#' Ocupación y Empleo*) published by INEGI.
#'
#' ## Main functions
#'
#' | Function | Description |
#' |---|---|
#' | [enoe_load()] | Download a single quarter (all or selected tables) |
#' | [enoe_list()] | Batch download across a range of quarters |
#' | [enoe_extract()] | Pull one table from every quarter in a panel |
#' | [enoe_stack()] | Stack a table across all quarters into one `data.table` |
#' | [enoe_meta()] | Print download metadata from a panel object |
#'
#' ## Survey editions covered
#'
#' - **ENOE** (2005 Q1 – 2020 Q1)
#' - **ENOE-N** (2020 Q3 – 2022 Q4, post-COVID redesign)
#' - **ENOE** (2023 Q1 onwards, reverted naming)
#' - *2020 Q2 is excluded* (telephone ETOE survey, different instrument)
#'
#' ## Tables available
#'
#' `sdem` · `coe1t` · `coe2t` · `hog` · `viv`
#'
#' @references
#' INEGI (2024). *Encuesta Nacional de Ocupación y Empleo*.
#' <https://www.inegi.org.mx/programas/enoe/15ymas/>
#'
#' @keywords internal
#' @importFrom data.table := .N
"_PACKAGE"

## Column names used inside data.table / ggplot2 non-standard evaluation.
## Declared so R CMD check does not report them as undefined globals.
utils::globalVariables(c(
  "period", ".", ".enoen_phone", "age_ok", "at_risk", "attrition", "cohort",
  "cohort_label", "design_exit", "eda", "followed", "gap", "match_rate",
  "n_attrition", "n_design_exit", "n_ent", "n_ent_ok", "n_followed", "n_obs",
  "outcome", "period_idx", "sex", "sex_ok", "slot_id", "spell", "wave", "xend"
))
