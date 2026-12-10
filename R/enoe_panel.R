# ============================================================
#  enoe_panel.R
#  Build a rotating-panel dataset across quarters
# ============================================================

#' Build a long panel from several ENOE quarters
#'
#' @description
#' Joins each quarter with [enoe_join()], stacks them, and adds a tracking id
#' so the same unit can be followed across quarters.
#'
#' * `level = "person"` (alias `"personal"`): key is
#'   `ent-con-v_sel-n_hog-h_mud-n_ren`.
#' * `level = "household"`: key is `ent-con-v_sel-n_hog-h_mud`.
#'
#' The key (`slot_id`) is reused by INEGI: once a dwelling leaves the sample
#' (after the fifth interview) the same key can return with `n_ent = 1` for
#' another household or person. A new `spell` therefore starts whenever
#' `n_ent` does not advance by the calendar gap, and `panel_id` is
#' `slot_id#spell`, one unit followed for at most five interviews.
#'
#' By default the complete sample is used (`sample = "all"`): face-to-face
#' (`tipo == 1`) and phone (`tipo == 2`) interviews, which exist from 2020 Q3.
#' Use `sample = "face_to_face"` or `"phone"` to restrict it.
#'
#' @details
#' ENOE is a rotating panel: a dwelling is interviewed five times (`n_ent`
#' 1-5), so between two consecutive quarters at most 4/5 of the sample can be
#' followed, and 3/5 across two quarters. Since 2020 Q2 has no ENOE data, the
#' 2020 Q1 -> Q3 gap spans two calendar quarters and `n_ent` rises by 2.
#'
#' ## Phone sample
#' * 2020 Q3 - 2022 Q4 (ENOE-N): phone households come from the ETOE sample,
#'   are interviewed monthly with no quarterly rotation, and can appear up to
#'   three times in one quarter (INEGI, "Seguimiento e identificacion de
#'   viviendas"). A panel row needs one record per id and quarter, so the
#'   record of the `phone_month` (first or last `mes_cal` available) is kept
#'   and the others are counted in the checks. For these records `n_ent`
#'   counts months (5 to 11), so `n_ent_ok` is `NA` when either record of a
#'   pair is an ENOE-N phone record.
#' * 2023 Q1 onwards: the phone records (`tipo == 2`) are a separate rotating
#'   sample with their own `n_ent` 1-5, and their identification keys repeat
#'   those of different face-to-face dwellings (checked on the SDEM of
#'   2023 Q1 - 2026 Q2, complete interviews: the person key alone has up to
#'   26,980 duplicates per quarter, the key plus `tipo` none; with the split,
#'   all of about 3 million person links between consecutive quarters have
#'   consistent `n_ent`, and 24 / 7 have inconsistent age / sex). INEGI's tracking note also
#'   identifies dwellings by `ENT, CON, V_SEL` "cuando TIPO = 1" or "= 2".
#'   So from 2023 `slot_id` gets the suffix `-t2` for `tipo == 2` records,
#'   which are followed only within the phone sample, and `n_ent_ok` is
#'   evaluated. Links between 2022 Q4 (ENOE-N) and 2023 Q1 phone records are
#'   therefore not made.
#'
#' Use `fac_tri` (quarterly) or `fac_men` (monthly, with `mes_cal`) as weights
#' from 2020 Q3; `fac` before.
#'
#' The id follows the identification fields documented by INEGI. It does not
#' prove that the same person was matched, so person-level flags are returned
#' for review, not used to drop rows.
#'
#' @param enoe_list_output Either the output of [enoe_list()] (tables are
#'   joined internally with [enoe_join()]) or a **named list of [enoe_join()]
#'   results**, one per quarter, to build the panel from tables you joined
#'   yourself (for example SDEM + COE1T). Elements must be named
#'   `enoe_{year}_t{quarter}`. Pre-joined tables need the id columns of the
#'   chosen `level`; `filter_valid` must then be applied in [enoe_join()].
#' @param level `"person"` (alias `"personal"`) or `"household"`.
#' @param sample `"all"` (default), `"face_to_face"` (`tipo == 1`) or
#'   `"phone"` (`tipo == 2`). Quarters without a `tipo` column (before
#'   2020 Q3) are face-to-face and are dropped when `sample = "phone"`.
#' @param phone_month `"first"` (default) or `"last"`: which monthly record to
#'   keep when an id has several in one quarter.
#' @param min_waves Integer. Keep only ids observed at least this many times.
#'   Default `1`.
#' @param ... Passed to [enoe_join()] (e.g. `filter_valid = TRUE`).
#'
#' @return A `data.table` in long format (one row per id and quarter) with
#'   columns `panel_id`, `slot_id`, `spell`, `period`, `year`, `quarter`, `period_idx`
#'   (`year * 4 + quarter - 1`), `wave` (order of observation), `n_obs`,
#'   `gap` (calendar quarters since the previous observation) and, when
#'   `n_ent` exists, `n_ent_ok` (`n_ent` change equals `gap`). At person level
#'   with `eda` / `sex`, `age_ok` and `sex_ok` are added. The attribute
#'   `"enoe_checks"` is a list with `duplicates`, `phone_months_dropped`,
#'   `rows_by_period`,
#'   `n_obs_distribution`, `retention` and `flags`.
#'
#' @examples
#' # Offline example with the synthetic `enoe_toy` (same structure as
#' # enoe_list() output); with real data use e.g. x <- enoe_list(2022, 2023)
#' p <- enoe_panel(enoe_toy, level = "person", filter_valid = TRUE)
#' h <- enoe_panel(enoe_toy, level = "household", min_waves = 2)
#' p[, .N, by = n_obs]
#'
#' # From tables joined by hand, one enoe_join() result per quarter
#' q <- lapply(enoe_toy, enoe_join, level = "person")
#' p2 <- enoe_panel(q, level = "person")
#' attr(p2, "enoe_checks")$retention
#'
#' @seealso [enoe_join()], [enoe_list()]; [enoe_panel_load()] when memory is
#'   limited.
#' @importFrom data.table rbindlist setorderv shift setDT setattr
#' @export
enoe_panel <- function(enoe_list_output, level = c("person", "household"),
                       sample = c("all", "face_to_face", "phone"),
                       phone_month = c("first", "last"),
                       min_waves = 1L, ...) {
  level       <- .enoe_level(level)
  sample      <- match.arg(sample)
  phone_month <- match.arg(phone_month)

  src <- Filter(Negate(is.null), enoe_list_output)
  is_joined <- is.list(src) && length(src) > 0L &&
    all(vapply(src, is.data.frame, logical(1L)))
  if (is_joined) {
    quarters <- src
    if (isTRUE(list(...)$filter_valid))
      warning("'filter_valid' is ignored for pre-joined tables; apply it in enoe_join().",
              call. = FALSE)
  } else {
    quarters <- Filter(.is_quarter, enoe_list_output)
    if (length(quarters) == 0L)
      stop("'enoe_list_output' must be the output of enoe_list() or a named ",
           "list of enoe_join() results.")
  }
  if (is.null(names(quarters)))
    stop("Elements must be named 'enoe_{year}_t{quarter}'.")
  nms <- names(quarters)
  per <- .enoe_parse_period(nms)
  filter_valid <- isTRUE(list(...)$filter_valid)

  # Memory: R keeps a function argument alive until the function returns, so
  # here the input and the panel coexist. enoe_panel_load() avoids that.
  rm(src)
  pieces <- vector("list", length(quarters))
  for (i in seq_along(pieces)) {
    # shallow copies are enough: the binding step allocates new vectors
    dt <- if (is_joined) .enoe_lower(quarters[[i]], copy = FALSE)
          else .enoe_join_quarter(quarters[[i]], level,
                                  filter_valid = filter_valid,
                                  checks = FALSE, copy = FALSE)
    pieces[[i]] <- .enoe_panel_piece(dt, nms[i], per$year[i], per$quarter[i],
                                     sample)
    dt <- NULL
    invisible(gc(verbose = FALSE))
  }
  rm(quarters)

  .enoe_panel_stack(environment(), level, phone_month, min_waves)
}


# One joined quarter -> list of columns with the period columns added.
#' @keywords internal
.enoe_panel_piece <- function(dt, name, yr, qt, sample) {
  if (sample != "all") {
    want <- if (sample == "phone") 2L else 1L
    # no `tipo` column (before 2020 Q3) means face-to-face
    keep <- if ("tipo" %in% names(dt)) dt[["tipo"]] %in% want
            else rep(sample == "face_to_face", nrow(dt))
    dt <- dt[keep]
  }
  data.table::set(dt, j = "period", value = name)
  data.table::set(dt, j = "year", value = yr)
  data.table::set(dt, j = "quarter", value = qt)
  data.table::set(dt, j = "period_idx", value = yr * 4L + qt - 1L)
  as.list(dt)
}


# Stack the pieces and build the panel. `env` holds the list `pieces`; it is
# taken out of `env` so that its columns can be released as they are bound.
#' @keywords internal
.enoe_panel_stack <- function(env, level, phone_month, min_waves) {
  pieces <- env$pieces
  rm("pieces", envir = env)

  # Same result as rbindlist(pieces, use.names = TRUE, fill = TRUE), built one
  # column at a time and releasing each input column once bound, so the stacked
  # table and the pieces are never in memory together.
  n_rows <- vapply(pieces, function(p) length(p[[1L]]), integer(1L))
  cols <- unique(unlist(lapply(pieces, names)))
  panel <- stats::setNames(vector("list", length(cols)), cols)
  for (j in seq_along(cols)) {
    col <- cols[j]
    panel[[j]] <- data.table::rbindlist(lapply(seq_along(pieces), function(i) {
      v <- pieces[[i]][[col]]
      list(v = if (is.null(v)) rep(NA, n_rows[i]) else v)
    }))[["v"]]
    for (i in seq_along(pieces)) pieces[[i]][[col]] <- NULL
    if (j %% 20L == 0L) invisible(gc(verbose = FALSE))
  }
  rm(pieces)
  data.table::setDT(panel)

  id_cols <- .level_keys[[level]]
  miss <- setdiff(id_cols, names(panel))
  if (length(miss) > 0L)
    stop("Missing id column(s): ", paste(miss, collapse = ", "))
  id_parts <- lapply(id_cols, function(k) as.integer(panel[[k]]))
  # slot_id is the INEGI key. It is reused: after the 5th interview the same
  # key can come back with n_ent = 1 for a different household or person.
  data.table::set(panel, j = "slot_id",
                  value = do.call(paste, c(id_parts, sep = "-")))
  rm(id_parts)
  # From 2023 the phone sample (tipo == 2) is its own rotating sample whose
  # keys repeat those of other (face-to-face) dwellings: keep it apart.
  if ("tipo" %in% names(panel)) {
    sep2 <- panel[["tipo"]] %in% 2L & panel[["year"]] >= 2023L
    if (any(sep2))
      data.table::set(panel, i = which(sep2), j = "slot_id",
                      value = paste0(panel[["slot_id"]][sep2], "-t2"))
    rm(sep2)
  }

  # Phone households can have up to three monthly records per quarter
  n_phone_multi <- 0L
  if (all(c("tipo", "mes_cal") %in% names(panel))) {
    data.table::setorderv(panel, c("slot_id", "period_idx", "mes_cal"),
                          order = c(1L, 1L, if (phone_month == "first") 1L else -1L),
                          na.last = TRUE)
    extra <- duplicated(panel, by = c("slot_id", "period_idx")) &
      panel[["tipo"]] %in% 2L
    n_phone_multi <- sum(extra)
    if (n_phone_multi > 0L) panel <- .enoe_keep_rows(environment(), !extra)
    rm(extra)
  }

  # Remaining duplicates on (slot, quarter)
  dup <- duplicated(panel, by = c("slot_id", "period_idx"))
  n_dup <- sum(dup)
  if (n_dup > 0L) {
    warning(sprintf("%d duplicated (slot_id, period) row(s); keeping the first.",
                    n_dup), call. = FALSE)
    panel <- .enoe_keep_rows(environment(), !dup)
  }
  rm(dup)

  data.table::setorderv(panel, c("slot_id", "period_idx"))

  # Rows are now sorted by (slot_id, period_idx), so ids are contiguous blocks
  # and the within-id lags are computed on whole vectors (no grouping by
  # millions of ids). `first` marks the first row of each block.
  flags <- list()
  has_nent <- "n_ent" %in% names(panel)
  first <- !duplicated(panel[["slot_id"]])
  if (has_nent) {
    nent <- as.integer(panel[["n_ent"]])
    # n_ent counts months for ENOE-N phone records (2020 Q3 - 2022 Q4):
    # those pairs cannot be judged and do not split spells.
    enoen_phone <- if ("tipo" %in% names(panel))
      panel[["tipo"]] %in% 2L & panel[["year"]] <= 2022L else rep(FALSE, nrow(panel))
    unjudged <- enoen_phone | data.table::shift(enoen_phone, fill = FALSE)
    rm(enoen_phone)
    # A new spell starts when n_ent does not advance by the calendar gap
    brk <- (nent - data.table::shift(nent)) !=
      (panel[["period_idx"]] - data.table::shift(panel[["period_idx"]]))
    brk <- brk %in% TRUE & !unjudged & !first
    breaks <- cumsum(brk)
    rm(brk)
    data.table::set(panel, j = "spell",
                    value = breaks - breaks[first][cumsum(first)] + 1L)
    rm(breaks)
    flags$n_ent_spell_breaks <- sum(panel$spell > 1L & !duplicated(panel, by = c("slot_id", "spell")))
  } else {
    data.table::set(panel, j = "spell", value = 1L)
    warning("No 'n_ent' column: reused slots cannot be split into spells.",
            call. = FALSE)
  }
  data.table::set(panel, j = "panel_id",
                  value = paste0(panel$slot_id, "#", panel$spell))

  first <- !duplicated(panel[["panel_id"]])
  starts <- which(first)
  size <- diff(c(starts, nrow(panel) + 1L))
  data.table::set(panel, j = "wave", value = sequence(size))
  data.table::set(panel, j = "n_obs", value = rep.int(size, size))
  gap <- panel[["period_idx"]] - data.table::shift(panel[["period_idx"]])
  gap[starts] <- NA_integer_
  data.table::set(panel, j = "gap", value = gap)
  rm(first, size)

  if (has_nent) {
    ok <- (nent - data.table::shift(nent)) == gap
    ok[unjudged] <- NA
    ok[starts] <- NA
    data.table::set(panel, j = "n_ent_ok", value = ok)
    flags$n_ent_inconsistent <- sum(ok %in% FALSE)
    rm(ok, nent, unjudged)
  }
  if (level == "person" && "eda" %in% names(panel)) {
    d <- as.integer(panel[["eda"]])
    d <- d - data.table::shift(d)
    d[starts] <- NA_integer_
    data.table::set(panel, j = "age_ok", value = d >= 0L & d <= gap %/% 4L + 1L)
    flags$age_inconsistent <- sum(panel$age_ok %in% FALSE)
    rm(d)
  }
  if (level == "person" && "sex" %in% names(panel)) {
    same <- panel[["sex"]] == data.table::shift(panel[["sex"]])
    same[starts] <- NA
    data.table::set(panel, j = "sex_ok", value = same)
    flags$sex_inconsistent <- sum(panel$sex_ok %in% FALSE)
    rm(same)
  }
  rm(gap, starts)

  if (min_waves > 1L)
    panel <- .enoe_keep_rows(environment(), panel[["n_obs"]] >= min_waves)

  # Retention between consecutive quarters (ceiling is 4/5 by design)
  idx <- sort(unique(panel$period_idx))
  retention <- data.table::rbindlist(lapply(idx[-1L], function(p) {
    prev <- panel$panel_id[panel$period_idx == p - 1L]
    if (length(prev) == 0L) return(NULL)
    cur  <- panel$panel_id[panel$period_idx == p]
    data.table::data.table(
      period_idx = p, n_prev = length(prev),
      n_followed = sum(prev %in% cur),
      retention  = mean(prev %in% cur)
    )
  }))

  # one n_obs per panel_id (its first wave); no copy of the whole panel
  ids <- data.table::data.table(n_obs = panel$n_obs[panel$wave == 1L])
  data.table::setattr(panel, "enoe_checks", list(
    duplicates         = n_dup,
    phone_months_dropped = n_phone_multi,
    rows_by_period     = panel[, .N, by = period],
    n_obs_distribution = ids[, .N, by = n_obs][order(n_obs)],
    retention          = retention,
    flags              = flags
  ))
  invisible(gc(verbose = FALSE))
  panel
}


# panel[keep], one column at a time: the peak is one extra column instead of a
# second copy of the panel. `env` is the frame that holds `panel`; its binding
# is removed so that each old column can be freed as it is replaced.
#' @keywords internal
.enoe_keep_rows <- function(env, keep) {
  i <- which(keep)   # evaluate `keep` while `panel` still exists
  cols <- as.list(env$panel)
  rm("panel", envir = env)
  for (j in seq_along(cols)) {
    cols[[j]] <- data.table::setDT(list(v = cols[[j]]))[i][["v"]]
    if (j %% 20L == 0L) invisible(gc(verbose = FALSE))
  }
  data.table::setDT(cols)
  cols
}
