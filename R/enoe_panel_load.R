# ============================================================
#  enoe_panel_load.R
#  Low-memory route to enoe_panel(): one quarter at a time
# ============================================================

#' Download quarters and build the panel using little memory
#'
#' @description
#' Same result as `enoe_panel(enoe_list(...), level, ...)`, for machines with
#' limited RAM (Google Colab, Posit Cloud). `enoe_list()` keeps every raw
#' quarter in memory, and R cannot release it while `enoe_panel()` runs. Here
#' each quarter is downloaded, joined, filtered and reduced before the next one
#' is read, so the raw tables of only one quarter are in memory at a time.
#'
#' @details
#' The panel itself still has to fit in memory. For long periods use `vars` to
#' keep only the columns you need: SDEM has more than 100, and each person-level
#' quarter takes roughly 200 MB with all of them.
#'
#' With `cache_dir`, the downloaded tables of each quarter are saved there and
#' reused by later calls (for example after the session was restarted).
#'
#' @inheritParams enoe_list
#' @inheritParams enoe_panel
#' @param tables Tables to load. Default: the base table of `level` (`"sdem"`
#'   for persons, `"hog"` for households).
#' @param vars Character vector of columns to keep (lower case), or `NULL`
#'   (default) to keep all. The columns used to identify and follow units
#'   (keys, `tipo`, `mes_cal`, `n_ent`, `eda`, `sex`, `r_def`, `c_res`,
#'   `clase1`, `clase2`, `emp_ppal`, weights and design variables) are always
#'   kept.
#' @param filter_valid Logical. Passed to [enoe_join()]. Default `FALSE`, as in
#'   [enoe_panel()].
#' @param cache_dir Folder for the downloaded tables, or `NULL` (default, no
#'   cache).
#' @param quiet Logical. Suppress progress messages. Default `FALSE`.
#'
#' @return As [enoe_panel()]. Quarters that cannot be downloaded are skipped
#'   with a warning.
#'
#' @examples
#' # Downloads tens of MB per quarter from INEGI
#' \dontrun{
#' panel <- enoe_panel_load(2023, 2024, level = "person", filter_valid = TRUE)
#'
#' # Much smaller: only some columns, with a cache on disk
#' panel <- enoe_panel_load(2021, 2024, filter_valid = TRUE,
#'                          vars = c("ingocup", "hrsocup", "anios_esc"),
#'                          cache_dir = "enoe_cache")
#' }
#'
#' @seealso [enoe_panel()], [enoe_list()]
#' @export
enoe_panel_load <- function(start_year, end_year, start_q = 1L, end_q = 4L,
                            level = c("person", "household"),
                            tables = NULL, vars = NULL,
                            sample = c("all", "face_to_face", "phone"),
                            phone_month = c("first", "last"),
                            min_waves = 1L, filter_valid = FALSE,
                            cache_dir = NULL, quiet = FALSE) {
  level       <- .enoe_level(level)
  sample      <- match.arg(sample)
  phone_month <- match.arg(phone_month)
  if (is.null(tables)) tables <- if (level == "person") "sdem" else "hog"
  if (!is.null(cache_dir))
    dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  grid <- .enoe_quarter_grid(as.integer(start_year), as.integer(end_year),
                             as.integer(start_q), as.integer(end_q))

  keep_cols <- NULL
  if (!is.null(vars))
    keep_cols <- unique(c(
      .level_keys[[level]], .extra_keys, "n_ent", "eda", "sex", "r_def",
      "c_res", "clase1", "clase2", "emp_ppal", "fac", "fac_tri", "fac_men",
      "upm", "est", "est_d", "est_d_tri", "est_d_men", tolower(vars)))

  pieces <- list()
  failed <- character(0)
  found  <- character(0)
  for (i in seq_len(nrow(grid))) {
    yr <- grid$year[i]; qt <- grid$quarter[i]
    key <- sprintf("enoe_%d_t%d", yr, qt)
    if (!quiet) message(sprintf("  [%d/%d] %d Q%d", i, nrow(grid), yr, qt))
    q <- .enoe_quarter_tables(yr, qt, tables, cache_dir)
    if (is.null(q)) {
      failed <- c(failed, key)
      next
    }
    dt <- .enoe_join_quarter(q, level, filter_valid = filter_valid,
                             checks = FALSE, copy = FALSE)
    q <- NULL
    if (!is.null(keep_cols)) {
      found <- union(found, names(dt))
      drop <- setdiff(names(dt), keep_cols)
      if (length(drop) > 0L) data.table::set(dt, j = drop, value = NULL)
    }
    pieces[[length(pieces) + 1L]] <- .enoe_panel_piece(dt, key, yr, qt, sample)
    dt <- NULL
    invisible(gc(verbose = FALSE))
  }

  if (length(pieces) == 0L) stop("No quarter could be loaded.")
  if (length(failed) > 0L)
    warning("Quarter(s) not loaded and left out of the panel: ",
            paste(failed, collapse = ", "), ".", call. = FALSE)
  unknown <- setdiff(tolower(vars), found)
  if (length(unknown) > 0L)
    warning("'vars' not found in any quarter: ",
            paste(unknown, collapse = ", "), ".", call. = FALSE)

  .enoe_panel_stack(environment(), level, phone_month, min_waves)
}


# Raw tables of one quarter, from the cache or from INEGI; NULL if the download
# fails (enoe_list() handles retries and reports the error).
#' @keywords internal
.enoe_quarter_tables <- function(yr, qt, tables, cache_dir) {
  file <- NULL
  if (!is.null(cache_dir)) {
    file <- file.path(cache_dir, sprintf("enoe_%d_t%d_%s.rds", yr, qt,
                                         paste(sort(tables), collapse = "-")))
    if (file.exists(file)) return(readRDS(file))
  }
  q <- enoe_list(yr, yr, qt, qt, tables = tables, quiet = TRUE)[[1L]]
  if (!is.null(q) && !is.null(file) &&
      !any(vapply(q, is.null, logical(1L))))
    saveRDS(q, file, compress = FALSE)
  q
}
