#' Synthetic ENOE-like data for examples
#'
#' @description
#' A small **synthetic** object with the structure of an [enoe_list()]
#' result, so that examples and tests run offline in a few seconds. It is
#' **not INEGI data**: every value is a random draw. Only the structure
#' follows the ENOE: table names, identification keys, the rotation of
#' dwellings over five interviews (`n_ent` 1-5), precoded labour fields and
#' quarterly weights.
#'
#' @format A named list with four quarters, `enoe_2023_t1` to `enoe_2023_t4`.
#'   Each quarter is a list of four `data.table`s with upper-case column
#'   names, as INEGI publishes them:
#' \describe{
#'   \item{sdem}{One row per resident (about 110-125 rows per quarter): keys
#'     `CD_A`, `ENT`, `CON`, `V_SEL`, `TIPO`, `MES_CAL`, `N_HOG`, `H_MUD`,
#'     `N_REN`; `R_DEF`, `C_RES`, `EDA` (age), `SEX`, `N_ENT` (interview
#'     number), `UPM` (primary sampling unit), `EST_D_TRI` (stratum),
#'     `CLASE1`, `CLASE2`, `EMP_PPAL` (labour fields, missing under age 15)
#'     and `FAC_TRI` (quarterly weight).}
#'   \item{coe1t}{Residents aged 12 or more, with `P1`.}
#'   \item{hog}{One row per household.}
#'   \item{viv}{One row per dwelling.}
#' }
#' The list carries an `"enoe_meta"` attribute like [enoe_list()] output.
#'
#' @source Simulated with `data-raw/enoe_toy.R` (set seed 20231) in the
#'   package source. Real microdata: INEGI,
#'   <https://www.inegi.org.mx/programas/enoe/15ymas/>.
#'
#' @examples
#' names(enoe_toy)
#' head(enoe_toy$enoe_2023_t1$sdem)
"enoe_toy"
