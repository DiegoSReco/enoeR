# ============================================================
#  enoe_panel_transitions.R
#  Labour-market transitions between consecutive quarters
#  (formal / informal / unemployed / not in the labour force)
# ============================================================

# State codes, in the order used for stacking and Sankey rows (top to bottom)
#' @keywords internal
.tr_levels <- c("entra_panel", "formal", "informal", "desempleo", "pnea",
                "no_especificado", "salio_panel")

#' @keywords internal
.tr_labels <- c(
  entra_panel     = "Entered panel",
  formal          = "Formal",
  informal        = "Informal",
  desempleo       = "Unemployed",
  pnea            = "Not in labour force",
  no_especificado = "Unspecified",
  salio_panel     = "Left panel"
)

# Colour palettes by state code (see `palette` in the plot functions)
#' @keywords internal
.tr_palettes <- list(
  # crimson / green / gold, as in INEGI and CONASAMI publications
  classic = c(
    entra_panel     = "#C9C9C9",
    formal          = "#9F2241",
    informal        = "#1E5B4F",
    desempleo       = "#D4AF37",
    pnea            = "#8B6B3D",
    no_especificado = "#6E6E6E",
    salio_panel     = "#9A9A9A"
  ),
  # Okabe-Ito: distinguishable with the common forms of colour blindness
  okabe_ito = c(
    entra_panel     = "#CFCFCF",
    formal          = "#0072B2",
    informal        = "#E69F00",
    desempleo       = "#D55E00",
    pnea            = "#009E73",
    no_especificado = "#555555",
    salio_panel     = "#999999"
  ),
  # Arctic: cool, muted blues with aurora accents
  arctic = c(
    entra_panel     = "#D8DEE9",
    formal          = "#5E81AC",
    informal        = "#A3BE8C",
    desempleo       = "#BF616A",
    pnea            = "#B48EAD",
    no_especificado = "#4C566A",
    salio_panel     = "#8F9BB3"
  )
)

#' @keywords internal
.tr_colors <- .tr_palettes$classic

# Palette by name, with `colors` (named by state code) overriding entries.
#' @keywords internal
.tr_resolve_colors <- function(palette, colors) {
  cols <- .tr_palettes[[palette]]
  if (!is.null(colors)) {
    if (is.null(names(colors)) || !all(names(colors) %in% names(cols)))
      stop("'colors' must be named by state code: ",
           paste(names(cols), collapse = ", "), ".")
    cols[names(colors)] <- colors
  }
  cols
}

# Labour state from the precoded SDEM fields (INEGI, "Conociendo la base de
# datos", sec. 8-9): clase1 1 = PEA, 2 = PNEA; clase2 1 = ocupada,
# 2 = desocupada, 3 = disponible, 4 = no disponible; emp_ppal 1 = ocupacion
# informal (POI, TIL1), 2 = ocupacion formal.
#' @keywords internal
.labor_state <- function(clase1, clase2, emp_ppal) {
  c1 <- suppressWarnings(as.integer(clase1))
  c2 <- suppressWarnings(as.integer(clase2))
  ep <- suppressWarnings(as.integer(emp_ppal))
  out <- rep("no_especificado", length(c2))
  out[c2 %in% 1L & ep %in% 2L] <- "formal"
  out[c2 %in% 1L & ep %in% 1L] <- "informal"
  out[c2 %in% 2L] <- "desempleo"
  out[c1 %in% 2L | c2 %in% 3:4] <- "pnea"
  out
}

# Weight and strata names changed in 2020 Q3 (ENOE-N): rows of earlier quarters
# take `old` (fac, est_d), later rows keep `new` (fac_tri, est_d_tri).
#' @keywords internal
.era_column <- function(panel, new, old) {
  has <- c(new, old) %in% names(panel)
  if (!any(has)) return(NULL)
  if (!has[1L]) return(panel[[old]])
  x <- panel[[new]]
  if (has[2L]) {
    i <- which(is.na(x) & panel[["period_idx"]] < 2020L * 4L + 2L)
    x[i] <- panel[[old]][i]
  }
  x
}

# Universe: INEGI general criterion r_def = 00, c_res 1 or 3, age range.
#' @keywords internal
.tr_universe <- function(dt, age) {
  ok <- as.integer(dt[["eda"]]) %in% seq.int(age[1L], age[2L])
  if ("r_def" %in% names(dt)) ok <- ok & as.integer(dt[["r_def"]]) %in% 0L
  if ("c_res" %in% names(dt)) ok <- ok & as.integer(dt[["c_res"]]) %in% c(1L, 3L)
  ok
}


#' Labour-market transitions between consecutive quarters of a panel
#'
#' @description
#' Follows the persons of an [enoe_panel()] result between **calendar
#' consecutive** quarters and tabulates their labour state in both quarters.
#' States come only from precoded SDEM fields documented by INEGI
#' ("Conociendo la base de datos", sections 8 and 9):
#'
#' | state | rule |
#' |---|---|
#' | `formal` | `clase2 == 1` (ocupada) and `emp_ppal == 2` (ocupacion formal) |
#' | `informal` | `clase2 == 1` and `emp_ppal == 1` (ocupacion informal, the numerator of INEGI's TIL1) |
#' | `desempleo` | `clase2 == 2` (desocupada) |
#' | `pnea` | `clase1 == 2` (`clase2` 3 disponible or 4 no disponible) |
#' | `no_especificado` | in the universe but none of the above (should be empty; reported, never dropped) |
#'
#' Two pseudo-states complete the accounting:
#'
#' * `salio_panel`: in the universe in quarter *t*, with no record in the
#'   universe in *t + 1* under the same `panel_id` (fifth interview, attrition,
#'   moved, incomplete interview, or left the universe).
#' * `entra_panel`: in the universe in *t + 1* with no record in the universe
#'   in *t* (new rotation group, non-response in *t*, new household member, or
#'   entered the age range).
#'
#' The universe in each quarter is INEGI's general criterion: `r_def == 0`,
#' `c_res` 1 or 3 (when these columns exist) and `eda` within `age`
#' (default 15-98, "poblacion de 15 anos y mas", the working-age population of
#' the strategic indicators).
#'
#' @details
#' **Weights.** `n` is the sum of the weight of the *origin* quarter (`fac_tri`
#' from 2020 Q3, `fac` before), except for `entra_panel` rows, which have no
#' origin record and use the weight of the destination quarter. `n_dest` is
#' the sum of the weight of the *destination* quarter (`NA` for
#' `salio_panel`). Hence:
#'
#' * `share_of_origin = n / sum(n)` over all destinations (including
#'   `salio_panel`) of a `(from_period, from_state)`; it answers "where do
#'   the people in state *s* go?" and sums to 1.
#' * `share_of_destination = n_dest / sum(n_dest)` over all origins (including
#'   `entra_panel`) of a `(to_period, to_state)`; it answers "where do the
#'   people in state *s* come from?" and sums to 1.
#'
#' The row sums of `n` by `(from_period, from_state)` are the cross-sectional
#' weighted stocks of quarter *t*; the sums of `n_dest` by
#' `(to_period, to_state)` are the stocks of quarter *t + 1*.
#'
#' **Entrants** (`entrants`). With `"weighted"` (default) each view is a
#' cross-sectional estimate of its own quarter, as above. With `"residual"`
#' every followed flow keeps the origin weight (`n`, one flow matrix), and
#' `entra_panel` becomes the stock of `to_state` in *t + 1* minus the flows
#' into it: `n = sum(n_dest) - sum(n of followed origins)` (`n_dest` of the
#' entrants is kept). `share_of_destination` is then `n / stock(t + 1)`, so
#' Sankey nodes add up exactly. The residual also absorbs any change in
#' weights between quarters (for example the recalibration of the 2023 Q2
#' phone sample, when weights of followed phone respondents rose by about
#' 38%), so it is not a count of new persons, and it can be negative when
#' weights fall. An `entra_panel` row with `n_unweighted = 0` is added when a
#' state has no entrants. `se_share_of_destination` is `NA` with
#' `"residual"`.
#'
#' **Gaps.** Only pairs with `period_idx` differing by exactly 1 are used, so
#' no transition is computed across 2020 Q2 (no ENOE) or any missing quarter;
#' the skipped origin quarters are listed in the attribute. Matching is on
#' `panel_id` (`slot_id#spell`), so a reused INEGI key is never matched to a
#' different person.
#'
#' **Not a cause of exit.** Being followed is not random (unemployed persons
#' are followed less often), so shares among the followed are not
#' representative of the whole origin population; `salio_panel` is reported
#' instead of being dropped or reweighted.
#'
#' **Standard errors** (`se = TRUE`, needs the suggested package `survey`):
#' each share is a domain mean estimated with the design of the quarter whose
#' weight it uses (`svydesign(ids = ~upm, strata = ~<strata>, weights,
#' nest = TRUE)`, domains with `subset()`), with
#' `options(survey.lonely.psu = "adjust")` set locally. Shares in different
#' quarters share respondents (rotating panel), so their SEs must not be
#' combined as if independent.
#'
#' @param panel Output of [enoe_panel()] at person level. Needs `panel_id`,
#'   `period_idx`, `eda`, `clase1`, `clase2`, `emp_ppal` and a weight column;
#'   `r_def` and `c_res` are used when present.
#' @param age Integer vector of length 2: age range of the universe, inclusive.
#'   Default `c(15, 98)`.
#' @param weight Name of the weight column. Default (`NULL`): `fac_tri` from
#'   2020 Q3 and `fac` in earlier quarters.
#' @param entrants `"weighted"` (default): entrants weighted with the
#'   destination weight and origin shares built from `n_dest`. `"residual"`:
#'   flows with origin weights and entrants as the residual of the
#'   destination stock (see Details).
#' @param se Logical. Add design-based standard errors of the shares. Default
#'   `FALSE`.
#' @param psu,strata Names of the design columns used when `se = TRUE`.
#'   Defaults `"upm"` and, for `strata = NULL`, `est_d_tri` from 2020 Q3 and
#'   `est_d` in earlier quarters.
#'
#' @return A `data.table`, one row per `(from_period, to_period, from_state,
#'   to_state)` with `from_idx`, `to_idx` (`year * 4 + quarter - 1`),
#'   `from_period`, `to_period` (`"YYYY-Qq"`), `from_state`, `to_state`, `n`,
#'   `n_dest`, `n_unweighted`, `share_of_origin`, `share_of_destination` and,
#'   with `se = TRUE`, `se_share_of_origin` and `se_share_of_destination`.
#'   Attributes: `"enoe_states"` (the state rules), `"enoe_transitions"` (a
#'   list with `age`, `weight`, `pairs`, `skipped_origins`, `retention`
#'   (unweighted and weighted share of each origin quarter followed) and
#'   `unclassified`).
#'
#' @examples
#' # Synthetic `enoe_toy`; with real data use e.g.
#' # p <- enoe_panel(enoe_list(2023, 2024, tables = "sdem"), "person", filter_valid = TRUE)
#' p  <- enoe_panel(enoe_toy, level = "person", filter_valid = TRUE)
#' tr <- enoe_panel_transitions(p)
#'
#' # Where do formal workers go?
#' tr[from_state == "formal", .(from_period, to_state, share_of_origin)]
#' # Where do informal workers come from?
#' tr[to_state == "informal", .(to_period, from_state, share_of_destination)]
#'
#' # Entrants as the residual of the destination stock (Sankey nodes add up)
#' tr_res <- enoe_panel_transitions(p, entrants = "residual")
#'
#' # Design-based standard errors (needs the 'survey' package)
#' if (requireNamespace("survey", quietly = TRUE)) {
#'   tr_se <- enoe_panel_transitions(p, se = TRUE)
#' }
#'
#' @seealso [enoe_panel()], [enoe_panel_sankey()], [enoe_transitions_plot()]
#' @export
enoe_panel_transitions <- function(panel, age = c(15L, 98L), weight = NULL,
                                   entrants = c("weighted", "residual"),
                                   se = FALSE, psu = "upm",
                                   strata = NULL) {
  entrants <- match.arg(entrants)
  need <- c("panel_id", "period_idx", "eda", "clase1", "clase2", "emp_ppal")
  miss <- setdiff(need, names(panel))
  if (length(miss) > 0L)
    stop("'panel' must be a person-level enoe_panel() with SDEM columns; missing: ",
         paste(miss, collapse = ", "), ".")
  age <- as.integer(age)
  if (length(age) != 2L || anyNA(age) || age[1L] > age[2L])
    stop("'age' must be two integers c(min, max).")
  if (is.null(weight)) {
    w <- .era_column(panel, "fac_tri", "fac")
    used <- intersect(c("fac_tri", "fac"), names(panel))
    weight <- if (length(used) == 2L) "fac_tri (fac before 2020 Q3)" else used
  } else {
    w <- if (weight %in% names(panel)) panel[[weight]]
  }
  if (is.null(w))
    stop("No weight column found; set 'weight' (fac_tri or fac).")
  if (se) {
    if (!requireNamespace("survey", quietly = TRUE))
      stop("Package 'survey' is needed for se = TRUE: install.packages(\"survey\").")
    st <- if (is.null(strata)) .era_column(panel, "est_d_tri", "est_d")
          else if (strata %in% names(panel)) panel[[strata]]
    miss <- c(setdiff(psu, names(panel)),
              if (is.null(st)) { if (is.null(strata)) "est_d_tri / est_d" else strata })
    if (length(miss) > 0L)
      stop("Design column(s) not in 'panel': ", paste(miss, collapse = ", "),
           ". Set 'psu' / 'strata'.")
  }

  d <- data.table::data.table(
    panel_id   = panel[["panel_id"]],
    period_idx = as.integer(panel[["period_idx"]]),
    w          = as.numeric(w),
    in_u       = .tr_universe(panel, age),
    state      = .labor_state(panel[["clase1"]], panel[["clase2"]],
                              panel[["emp_ppal"]])
  )
  if (se) {
    d$psu    <- panel[[psu]]
    d$strata <- st
  }
  if (anyDuplicated(d, by = c("panel_id", "period_idx")))
    stop("Duplicated (panel_id, period_idx) rows: build the panel with enoe_panel().")
  if (anyNA(d$w[d$in_u]))
    stop(sprintf("'%s' has missing values in the universe in %s.", weight,
                 paste(.period_label(sort(unique(d$period_idx[d$in_u & is.na(d$w)]))),
                       collapse = ", ")))

  idx     <- sort(unique(d$period_idx))
  origins <- idx[(idx + 1L) %in% idx]
  skipped <- setdiff(idx[-length(idx)], origins)
  if (length(origins) == 0L)
    stop("No pair of consecutive quarters in 'panel'.")
  if (length(skipped) > 0L)
    message("No next quarter for origin(s) ", paste(.period_label(skipped), collapse = ", "),
            ": skipped (transitions only between consecutive quarters).")

  u <- d[d$in_u]
  pieces <- lapply(origins, function(p) {
    a <- u[u$period_idx == p, list(panel_id, from_state = state, w_from = w)]
    b <- u[u$period_idx == p + 1L, list(panel_id, to_state = state, w_to = w)]
    m <- merge(a, b, by = "panel_id", all = TRUE)
    m$from_state[is.na(m$from_state)] <- "entra_panel"
    m$to_state[is.na(m$to_state)]     <- "salio_panel"
    out <- m[, list(n_unweighted = .N, n = sum(w_from), n_dest = sum(w_to)),
             by = list(from_state, to_state)]
    out$n[out$from_state == "entra_panel"] <-
      out$n_dest[out$from_state == "entra_panel"]
    out$from_idx <- p
    out$to_idx   <- p + 1L
    out
  })
  tr <- data.table::rbindlist(pieces, use.names = TRUE)
  tr$from_period <- .period_label(tr$from_idx)
  tr$to_period   <- .period_label(tr$to_idx)

  orig <- tr$from_state != "entra_panel"
  dest <- tr$to_state != "salio_panel"
  tr$share_of_origin <- NA_real_
  tr$share_of_destination <- NA_real_
  tr[orig, share_of_origin := n / sum(n), by = list(from_idx, from_state)]
  if (entrants == "weighted") {
    tr[dest, share_of_destination := n_dest / sum(n_dest), by = list(to_idx, to_state)]
  } else {
    # entrants = destination stock - flows in with origin weights
    stk <- tr[dest, list(stock = sum(n_dest),
                         flows = sum(n[from_state != "entra_panel"])),
              by = list(to_idx, to_state)]
    has_ent <- paste(stk$to_idx, stk$to_state) %in%
      paste(tr$to_idx, tr$to_state)[tr$from_state == "entra_panel"]
    if (any(!has_ent)) {
      m <- stk[!has_ent]
      tr <- data.table::rbindlist(list(tr, data.table::data.table(
        from_state = "entra_panel", to_state = m$to_state, n_unweighted = 0L,
        n = 0, n_dest = 0, from_idx = m$to_idx - 1L, to_idx = m$to_idx,
        from_period = .period_label(m$to_idx - 1L), to_period = .period_label(m$to_idx),
        share_of_origin = NA_real_, share_of_destination = NA_real_)),
        use.names = TRUE)
    }
    ent <- tr$from_state == "entra_panel"
    k <- match(paste(tr$to_idx[ent], tr$to_state[ent]), paste(stk$to_idx, stk$to_state))
    tr$n[ent] <- stk$stock[k] - stk$flows[k]
    dest <- tr$to_state != "salio_panel"
    tr[dest, share_of_destination := n / sum(n), by = list(to_idx, to_state)]
  }

  if (se) {
    ses <- .tr_se(d, origins)
    tr <- merge(tr, ses$origin, by = c("from_idx", "from_state", "to_state"),
                all.x = TRUE, sort = FALSE)
    tr <- merge(tr, ses$destination, by = c("to_idx", "from_state", "to_state"),
                all.x = TRUE, sort = FALSE)
    if (entrants == "residual") tr$se_share_of_destination <- NA_real_
  }

  tr$from_state <- factor(tr$from_state, levels = .tr_levels)
  tr$to_state   <- factor(tr$to_state, levels = .tr_levels)
  data.table::setorderv(tr, c("from_idx", "from_state", "to_state"))
  tr$from_state <- as.character(tr$from_state)
  tr$to_state   <- as.character(tr$to_state)
  cols <- c("from_idx", "to_idx", "from_period", "to_period", "from_state",
            "to_state", "n", "n_dest", "n_unweighted", "share_of_origin",
            "share_of_destination",
            if (se) c("se_share_of_origin", "se_share_of_destination"))
  data.table::setcolorder(tr, cols)

  ret <- tr[from_state != "entra_panel", list(
    n_origin      = sum(n_unweighted),
    followed      = sum(n_unweighted[to_state != "salio_panel"]),
    w_origin      = sum(n),
    w_followed    = sum(n[to_state != "salio_panel"])
  ), by = list(from_idx, from_period)]
  ret$retention   <- ret$followed / ret$n_origin
  ret$retention_w <- ret$w_followed / ret$w_origin
  ret_state <- tr[from_state != "entra_panel", list(
    retention_w = sum(n[to_state != "salio_panel"]) / sum(n)
  ), by = list(from_period, from_state)]

  data.table::setattr(tr, "enoe_states", data.table::data.table(
    state = names(.tr_labels),
    label = unname(.tr_labels),
    rule  = c("in the universe in t+1, not in t (same panel_id)",
              "clase2 == 1 & emp_ppal == 2",
              "clase2 == 1 & emp_ppal == 1",
              "clase2 == 2",
              "clase1 == 2 (clase2 3 or 4)",
              "in the universe, none of the above",
              "in the universe in t, not in t+1 (same panel_id)")
  ))
  data.table::setattr(tr, "enoe_transitions", list(
    age             = age,
    weight          = weight,
    entrants        = entrants,
    universe       = sprintf("r_def == 0, c_res in (1, 3), eda %d-%d", age[1L], age[2L]),
    pairs           = data.table::data.table(from = .period_label(origins),
                                             to = .period_label(origins + 1L)),
    skipped_origins = .period_label(skipped),
    retention       = ret,
    retention_by_state = ret_state,
    unclassified    = u[, list(n = sum(state == "no_especificado")), by = period_idx]
  ))
  tr[]
}


# Design-based SEs of the shares (domain means), one design per quarter.
#' @keywords internal
.tr_se <- function(d, origins) {
  old <- options(survey.lonely.psu = "adjust")
  on.exit(options(old), add = TRUE)

  one <- function(rows, by_col, y_col, p_key) {
    rows <- rows[!is.na(rows$w)]
    lv <- sort(unique(stats::na.omit(rows[[y_col]])))
    ys <- paste0(".y", seq_along(lv))
    for (k in seq_along(lv))
      data.table::set(rows, j = ys[k],
                      value = as.numeric(rows[[y_col]] %in% lv[k]))
    data.table::set(rows, j = ".dom", value = rows[[by_col]])
    rows$.dom[is.na(rows$.dom)] <- ".out"
    des <- survey::svydesign(ids = ~psu, strata = ~strata, weights = ~w,
                             data = as.data.frame(rows), nest = TRUE)
    des <- subset(des, in_dom)
    f <- stats::as.formula(paste("~", paste(ys, collapse = " + ")))
    r <- survey::svyby(f, ~.dom, des, survey::svymean, keep.var = TRUE)
    se_mat <- matrix(as.numeric(as.matrix(survey::SE(r))), nrow = nrow(r))
    out <- data.table::rbindlist(lapply(seq_along(lv), function(k)
      data.table::data.table(dom = as.character(r$.dom), y = lv[k],
                             se = se_mat[, k])))
    out$key <- p_key
    out
  }

  o <- lapply(origins, function(p) {
    rows <- d[d$period_idx == p]
    nxt  <- d[d$period_idx == p + 1L & d$in_u, list(panel_id, to_state = state)]
    rows <- merge(rows, nxt, by = "panel_id", all.x = TRUE)
    rows$to_state[is.na(rows$to_state)] <- "salio_panel"
    rows$in_dom <- rows$in_u
    rows$from_state <- ifelse(rows$in_u, rows$state, NA_character_)
    one(rows, "from_state", "to_state", p)
  })
  o <- data.table::rbindlist(o)
  data.table::setnames(o, c("dom", "y", "se", "key"),
                       c("from_state", "to_state", "se_share_of_origin", "from_idx"))

  ds <- lapply(origins + 1L, function(p) {
    rows <- d[d$period_idx == p]
    prv  <- d[d$period_idx == p - 1L & d$in_u, list(panel_id, from_state = state)]
    rows <- merge(rows, prv, by = "panel_id", all.x = TRUE)
    rows$from_state[is.na(rows$from_state)] <- "entra_panel"
    rows$in_dom <- rows$in_u
    rows$to_state <- ifelse(rows$in_u, rows$state, NA_character_)
    one(rows, "to_state", "from_state", p)
  })
  ds <- data.table::rbindlist(ds)
  data.table::setnames(ds, c("dom", "y", "se", "key"),
                       c("to_state", "from_state", "se_share_of_destination", "to_idx"))
  list(origin = o, destination = ds)
}


# ── Plots ────────────────────────────────────────────────────────────────────

#' @keywords internal
.need_ggplot <- function() {
  if (!requireNamespace("ggplot2", quietly = TRUE))
    stop("Package 'ggplot2' is needed for plots: install.packages(\"ggplot2\").")
}

#' Stacked bars of where a state's people go, or where they come from
#'
#' @description
#' * `direction = "destination"`: for persons in `state` in each origin
#'   quarter (x axis), the share in each state of the next quarter, including
#'   `Left panel` (`share_of_origin`).
#' * `direction = "origin"`: for persons in `state` in each destination
#'   quarter (x axis), the share coming from each state of the previous
#'   quarter, including `Entered panel` (`share_of_destination`).
#'
#' Requires the suggested package `ggplot2`.
#'
#' @param tr Output of [enoe_panel_transitions()].
#' @param state One of `"formal"`, `"informal"`, `"desempleo"`, `"pnea"`.
#' @param direction `"destination"` (default) or `"origin"`.
#' @param labels Logical. Print the percentages on the bars. Default `TRUE`.
#' @param palette Colour palette: `"classic"` (default; crimson, green, gold,
#'   brown and grey), `"okabe_ito"` (colour-blind safe) or `"arctic"` (cool,
#'   muted blues with aurora accents).
#' @param colors Optional named colour vector by state code (`formal`,
#'   `informal`, `desempleo`, `pnea`, `entra_panel`, `salio_panel`,
#'   `no_especificado`) that overrides those entries of `palette`.
#' @param min_label Smallest percentage printed on a bar. Default `2`.
#' @param quarter_sep Text between year and quarter on the x axis: `"-Q"`
#'   (default, `2023-Q1`) or e.g. `"T"` (INEGI style, `2023T1`).
#'
#' @return A `ggplot` object.
#'
#' @examples
#' p  <- enoe_panel(enoe_toy, level = "person", filter_valid = TRUE)
#' tr <- enoe_panel_transitions(p, entrants = "residual")
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   enoe_transitions_plot(tr, "formal", "destination")
#'   enoe_transitions_plot(tr, "informal", "origin", quarter_sep = "T")
#'   enoe_transitions_plot(tr, "formal", palette = "okabe_ito")
#' }
#'
#' @seealso [enoe_panel_transitions()], [enoe_panel_sankey()]
#' @export
enoe_transitions_plot <- function(tr, state = "formal",
                                  direction = c("destination", "origin"),
                                  labels = TRUE,
                                  palette = c("classic", "okabe_ito", "arctic"),
                                  colors = NULL, min_label = 2,
                                  quarter_sep = "-Q") {
  .need_ggplot()
  direction <- match.arg(direction)
  colors <- .tr_resolve_colors(match.arg(palette), colors)
  if (!all(c("from_state", "to_state", "share_of_origin") %in% names(tr)))
    stop("'tr' must come from enoe_panel_transitions().")
  state <- match.arg(state, c("formal", "informal", "desempleo", "pnea"))

  if (direction == "destination") {
    d <- tr[tr$from_state == state, ]
    d <- data.frame(period = d$from_period, cat = d$to_state,
                    pct = 100 * d$share_of_origin)
    sub <- "Origin quarter on the x axis; colours are the state in the next quarter"
    ttl <- sprintf("Where people in '%s' go next quarter", .tr_labels[[state]])
  } else {
    d <- tr[tr$to_state == state, ]
    d <- data.frame(period = d$to_period, cat = d$from_state,
                    pct = 100 * d$share_of_destination)
    sub <- "Destination quarter on the x axis; colours are the state in the previous quarter"
    ttl <- sprintf("Where people in '%s' come from", .tr_labels[[state]])
  }
  d <- d[!is.na(d$pct), ]
  if (nrow(d) == 0L) stop("No transitions for state '", state, "'.")
  d$period <- sub("-Q", quarter_sep, d$period, fixed = TRUE)
  # first level stacks on top: panel exits / entries on top, formal at the bottom
  stack <- c("salio_panel", "entra_panel", "no_especificado", "pnea",
             "desempleo", "informal", "formal")
  lv  <- intersect(stack, unique(d$cat))
  lab <- unname(.tr_labels[lv])
  lab[lv == state] <- paste0(lab[lv == state], " (stays)")
  d$cat <- factor(d$cat, levels = lv, labels = lab)
  cols <- stats::setNames(unname(colors[lv]), lab)
  # dark text on light fills
  light <- vapply(cols, function(cl) sum(grDevices::col2rgb(cl) * c(.299, .587, .114)) > 150, TRUE)
  d$txt <- ifelse(light[as.character(d$cat)], "black", "white")

  p <- ggplot2::ggplot(d, ggplot2::aes(period, pct, fill = cat)) +
    ggplot2::geom_col(width = 0.6)
  if (labels)
    p <- p + ggplot2::geom_text(
      ggplot2::aes(label = ifelse(pct >= min_label, sprintf("%.1f", pct), ""),
                   colour = txt),
      position = ggplot2::position_stack(vjust = 0.5), size = 2.6,
      show.legend = FALSE)
  p +
    ggplot2::scale_colour_identity() +
    ggplot2::scale_fill_manual(values = cols, breaks = rev(lab)) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.02))) +
    ggplot2::coord_cartesian(ylim = c(0, 100)) +
    ggplot2::labs(title = ttl, subtitle = sub, x = NULL, y = "%", fill = NULL,
                  caption = "Weighted shares; source: INEGI, ENOE microdata (enoeR).") +
    ggplot2::theme_minimal() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
                   legend.position = "bottom",
                   panel.grid.major.x = ggplot2::element_blank())
}


#' Sankey diagram of labour states across quarters
#'
#' @description
#' Draws, with `ggplot2` only, a multi-quarter Sankey diagram: one column per
#' quarter, nodes for Formal, Informal, Unemployed and Not in labour force
#' (plus "Entered panel" and "Left panel"), labelled with their weighted size,
#' and ribbons between consecutive quarters whose width is proportional to the
#' weighted number of persons (`n` of [enoe_panel_transitions()]).
#'
#' Node height is the larger of its incoming and outgoing flows (as in
#' d3-sankey): flows into a node use the weights of the origin quarter and
#' outgoing flows those of the node's own quarter, so the two can differ
#' (use `enoe_panel_transitions(entrants = "residual")` to make them equal).
#' Quarters that are not consecutive are not linked.
#'
#' @param x Output of [enoe_panel_transitions()], or an [enoe_panel()] result
#'   (then transitions are computed with `entrants = "residual"`, so incoming
#'   and outgoing ribbons of each node add up to its stock).
#' @param min_flow Ribbons below this weighted size are not drawn (nodes keep
#'   their full size). Default `0`.
#' @param entry_exit Logical. Show the "Entered panel" / "Left panel"
#'   nodes and ribbons. Default `TRUE`.
#' @param unit Divisor for node labels. Default `1e6` (millions, "M").
#' @inheritParams enoe_transitions_plot
#' @param node_width Node width as a share of the distance between columns.
#'   Default `0.06`.
#' @param ribbon_alpha Ribbon transparency. Default `0.45`.
#' @param label_size Text size of node labels. Default `2.4`.
#' @param quarter_sep Text between year and quarter in the column headers:
#'   `"Q"` (default, `2023Q1`) or e.g. `"T"` (INEGI style, `2023T1`).
#'
#' @return A `ggplot` object.
#'
#' @examples
#' p <- enoe_panel(enoe_toy, level = "person", filter_valid = TRUE)
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   enoe_panel_sankey(p, unit = 1e3)       # a panel uses entrants = "residual"
#'   tr <- enoe_panel_transitions(p, entrants = "residual")
#'   enoe_panel_sankey(tr, unit = 1e3, min_flow = 500, entry_exit = FALSE)
#'   enoe_panel_sankey(tr, unit = 1e3, palette = "arctic")
#' }
#'
#' @seealso [enoe_panel_transitions()], [enoe_transitions_plot()]
#' @export
enoe_panel_sankey <- function(x, min_flow = 0, entry_exit = TRUE, unit = 1e6,
                              palette = c("classic", "okabe_ito", "arctic"),
                              colors = NULL, node_width = 0.06,
                              ribbon_alpha = 0.45, label_size = 2.4,
                              quarter_sep = "Q") {
  .need_ggplot()
  colors <- .tr_resolve_colors(match.arg(palette), colors)
  tr <- if ("panel_id" %in% names(x)) enoe_panel_transitions(x, entrants = "residual")
        else data.table::as.data.table(x)
  if (!all(c("from_idx", "to_idx", "from_state", "to_state", "n") %in% names(tr)))
    stop("'x' must come from enoe_panel_transitions() or enoe_panel().")
  tr <- tr[!is.na(tr$n) & tr$n > 0, ]
  if (!entry_exit)
    tr <- tr[!tr$from_state %in% "entra_panel" & !tr$to_state %in% "salio_panel", ]

  cols_idx <- sort(unique(c(tr$from_idx, tr$to_idx)))
  xpos <- stats::setNames(seq_along(cols_idx), cols_idx)
  tr$x0 <- unname(xpos[as.character(tr$from_idx)])
  tr$x1 <- unname(xpos[as.character(tr$to_idx)])

  # Node values: max(in, out) per (column, state)
  outv <- tr[, list(v = sum(n)), by = list(col = x0, state = from_state)]
  inv  <- tr[, list(v = sum(n)), by = list(col = x1, state = to_state)]
  nodes <- rbind(outv, inv)[, list(v = max(v)), by = list(col, state)]
  # "Entra" lives in the destination column, drawn above the states
  nodes$col[nodes$state == "entra_panel"] <-
    nodes$col[nodes$state == "entra_panel"] + 1L
  st_order <- intersect(.tr_levels, unique(nodes$state))

  # Fixed row per state: slot height = largest node of that state
  tot   <- sum(vapply(st_order, function(s) max(nodes$v[nodes$state == s]), 0))
  gap   <- 0.06 * tot
  slot  <- vapply(st_order, function(s) max(nodes$v[nodes$state == s]), 0)
  top   <- cumsum(c(0, slot[-length(slot)] + gap))
  centre <- stats::setNames(-(top + slot / 2), st_order)
  nodes$ymax <- centre[nodes$state] + nodes$v / 2
  nodes$ymin <- nodes$ymax - nodes$v
  hw <- node_width / 2

  # Ribbon ends: stack outgoing (by target order) and incoming (by source order)
  tr$from_col <- ifelse(tr$from_state == "entra_panel", tr$x1, tr$x0)
  key_n <- paste(nodes$col, nodes$state)
  top_of <- function(col, s) nodes$ymax[match(paste(col, s), key_n)]
  ord_t <- match(tr$to_state, .tr_levels); ord_f <- match(tr$from_state, .tr_levels)
  tr <- tr[order(tr$x0, ord_f, ord_t), ]
  tr[, out_hi := top_of(from_col[1L], from_state[1L]) - c(0, cumsum(n)[-.N]),
     by = list(x0, from_state)]
  tr <- tr[order(tr$x1, match(tr$to_state, .tr_levels),
                 match(tr$from_state, .tr_levels)), ]
  tr[, in_hi := top_of(x1[1L], to_state[1L]) - c(0, cumsum(n)[-.N]),
     by = list(x1, to_state)]
  tr$rid <- seq_len(nrow(tr))
  # Entrants have no origin column: their share of each node is left empty
  # at the top of the node, and a thin line links the entry node (as in
  # INEGI-style panel Sankeys) instead of a ribbon.
  rib <- tr[tr$n >= min_flow & tr$from_state != "entra_panel", ]

  s  <- seq(0, 1, length.out = 40L)
  sm <- s * s * (3 - 2 * s)                     # smoothstep curve
  poly <- data.table::rbindlist(lapply(seq_len(nrow(rib)), function(i) {
    r  <- rib[i, ]
    xs <- (r$x0 + hw) + ((r$x1 - hw) - (r$x0 + hw)) * s
    y_top <- r$out_hi + (r$in_hi - r$out_hi) * sm
    data.table::data.table(rid = r$rid, fill_state = r$from_state,
                           x = c(xs, rev(xs)), y = c(y_top, rev(y_top - r$n)))
  }))
  ent <- nodes[nodes$state == "entra_panel", ]
  if (nrow(ent) > 0L) {
    low <- nodes[nodes$state != "salio_panel", list(y = min(ymin)), by = col]
    ent$yend <- low$y[match(ent$col, low$col)]
  }

  lab_txt <- function(st, v) {
    paste0(.tr_labels[st], "\n", formatC(v / unit, format = "f", digits = 1),
           if (unit == 1e6) "M" else "")
  }
  nodes$label <- lab_txt(nodes$state, nodes$v)
  # labels right of every node (the last column gets extra room on the right)
  nodes$hjust <- 0
  nodes$lx <- nodes$col + hw + 0.01
  heads <- data.frame(x = seq_along(cols_idx),
                      label = sub("-Q", quarter_sep, .period_label(cols_idx), fixed = TRUE),
                      y = max(nodes$ymax) + 0.04 * tot)

  p <- ggplot2::ggplot()
  if (nrow(ent) > 0L)
    p <- p + ggplot2::geom_segment(data = ent,
      ggplot2::aes(x = col - hw * 0.5, xend = col - hw * 0.5, y = ymin, yend = yend),
      colour = colors[["entra_panel"]], linewidth = 0.3)
  if (nrow(poly) > 0L)
    p <- p + ggplot2::geom_polygon(
      data = poly, ggplot2::aes(x = x, y = y, group = rid, fill = fill_state),
      alpha = ribbon_alpha, colour = NA)
  p +
    ggplot2::geom_rect(data = nodes,
      ggplot2::aes(xmin = col - hw, xmax = col + hw, ymin = ymin, ymax = ymax,
                   fill = state), colour = NA) +
    ggplot2::geom_text(data = nodes,
      ggplot2::aes(x = lx, y = (ymin + ymax) / 2, label = label, hjust = hjust),
      size = label_size, lineheight = 0.85, vjust = 0.5) +
    ggplot2::geom_text(data = heads, ggplot2::aes(x = x, y = y, label = label),
                       fontface = "bold", size = label_size + 0.4) +
    ggplot2::scale_fill_manual(values = colors, guide = "none") +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(add = c(0.15, 0.9))) +
    ggplot2::labs(title = "How people move between labour states, quarter to quarter",
                  subtitle = "Weighted persons; ribbons link consecutive quarters",
                  caption = "Source: INEGI, ENOE microdata (enoeR).") +
    ggplot2::theme_void() +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold"),
                   plot.margin = ggplot2::margin(8, 8, 8, 8))
}

## data.table / ggplot2 non-standard evaluation
utils::globalVariables(c(
  "panel_id", "state", "w", "w_from", "w_to", "from_state", "to_state", "n",
  "n_dest", "n_unweighted", "share_of_origin", "share_of_destination",
  "from_idx", "to_idx", "from_period", "out_hi", "in_hi", "x0", "x1",
  "from_col", "col", "v", "ymin", "ymax", "yend", "lx", "hjust", "label",
  "x", "y", "rid", "fill_state", "pct", "in_dom", "txt", "period"
))
