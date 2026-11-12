# ============================================================
#  data-raw/replicate_conasami_transitions.R
#  Rebuild the labour-state transitions of CONASAMI, "Informe mensual
#  sobre el comportamiento de la economia, Agosto 2026", section
#  "Analisis del comportamiento reciente de la informalidad"
#  (PDF pp. 22-31, annex pp. 111-112), using enoeR.
#
#  Paper (p. 22): ENOE rotating panel, persons of working age followed
#  between consecutive quarters among Empleo formal, Empleo informal,
#  Desempleo and PNEA, plus "Salio del panel" (in t, not in t+1) and
#  "Entra al panel" (in t+1, not in t). Origin quarters 2023T1-2026T1,
#  destinations up to 2026T2. Weighted shares of the origin population.
#  Footnote 2: 70-72% of persons are actually followed (80% by design).
#
#  enoeR definitions (see ?enoe_panel_transitions):
#    universe  r_def == 0, c_res 1 or 3, eda 15-98 (INEGI "15 anos y mas")
#    formal    clase2 == 1 & emp_ppal == 2
#    informal  clase2 == 1 & emp_ppal == 1   (INEGI TIL1 numerator)
#    desempleo clase2 == 2;  PNEA clase1 == 2
#    weights   fac_tri of the origin quarter (destination view, p. 24);
#              origin view (p. 26) in two variants: entrants = "weighted"
#              (fac_tri of the destination quarter) and "residual"
#              (origin-weighted flows, entrants = destination stock - flows)
#
#  ALL paper values below are TRANSCRIBED FROM THE CHARTS / TABLES of the
#  PDF (low-resolution images, read at 4x zoom: +-0.1 reading error; the
#  overlapping "Desempleo" bar labels, ~1%, are the least reliable). Values
#  also quoted in the text (pp. 24-26) are flagged "chart + text".
#
#  Run from the package root:
#    ENOER_CACHE=C:/Users/Diego/enoeR_cache Rscript data-raw/replicate_conasami_transitions.R
#  ENOER_CACHE keeps the downloaded tables between runs (default: tempdir()),
#  ENOER_OUT sets the output folder (default data-raw/output, git-ignored),
#  ENOER_SE=0 skips the design-based standard errors (~15 min).
# ============================================================

pkgload::load_all(".", quiet = TRUE)
library(data.table)

q_lab <- function(p) sub("-Q", "T", p)        # "2023-Q1" -> "2023T1" (paper style)
st    <- c("formal", "informal", "desempleo", "pnea")
out_dir <- Sys.getenv("ENOER_OUT", file.path("data-raw", "output"))
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# ── 0. Paper values (transcribed from chart) ─────────────────
# p. 24 "Destino de las personas con empleo formal": x = origin quarter
dest_formal <- data.table(
  period      = c("2023T1", "2023T2", "2023T3", "2023T4", "2024T1", "2024T2", "2024T3",
                  "2024T4", "2025T1", "2025T2", "2025T3", "2025T4", "2026T1"),
  formal      = c(54.9, 56.2, 56.4, 56.5, 56.9, 57.3, 56.4, 57.0, 56.1, 55.8, 55.2, 55.9, 57.6),
  informal    = c( 9.9, 10.2, 10.1, 10.0, 10.0, 10.0,  9.9,  9.3,  9.4,  9.3,  9.9,  9.9,  9.9),
  desempleo   = c( 0.9,  1.0,  0.9,  0.9,  1.0,  1.2,  0.8,  0.9,  0.9,  1.1,  0.9,  0.8,  0.9),
  pnea        = c( 3.6,  3.7,  3.7,  3.7,  3.7,  4.0,  3.9,  4.0,  3.9,  4.2,  3.9,  4.1,  4.0),
  salio_panel = c(30.7, 28.9, 28.9, 29.0, 28.4, 27.6, 29.0, 28.9, 29.7, 29.6, 30.1, 29.3, 27.5)
)
# p. 26 "Origen de las personas con empleo informal": x = destination quarter
orig_informal <- data.table(
  period      = c("2023T2", "2023T3", "2023T4", "2024T1", "2024T2", "2024T3", "2024T4",
                  "2025T1", "2025T2", "2025T3", "2025T4", "2026T1", "2026T2"),
  formal      = c( 8.1,  8.2,  8.3,  8.4,  8.4,  8.3,  8.2,  7.8,  7.8,  7.6,  8.0,  8.1,  8.1),
  informal    = c(49.3, 50.0, 49.9, 51.0, 50.3, 50.5, 51.0, 51.3, 49.7, 49.8, 50.1, 49.3, 51.4),
  desempleo   = c( 1.0,  1.1,  1.2,  1.2,  1.0,  1.0,  1.3,  1.1,  1.1,  1.1,  1.1,  1.0,  1.1),
  pnea        = c(11.8, 12.0, 11.4, 11.4, 12.1, 12.2, 11.7, 12.0, 12.2, 12.3, 12.0, 12.4, 12.9),
  entra_panel = c(29.8, 28.7, 29.2, 28.0, 28.3, 28.0, 27.8, 27.7, 29.3, 29.2, 28.8, 29.1, 26.6)
)
# p. 23 Sankey node labels, millions of persons (column = quarter; entra /
# salio of column t+1 are the persons entering / leaving between t and t+1).
# 2026T2 Informal is blurred ("33.1" or "33.7"): read as 33.7, but the
# paper's own identity entra = stock(t+1) - (stock(t) - salio) gives
# 27.9 = X - (104.1 - 27.7) -> stock 104.3 -> Informal 33.1. Flagged.
sankey <- data.table(
  period      = c("2023T1", "2023T2", "2023T3", "2023T4", "2024T1", "2024T2", "2024T3",
                  "2024T4", "2025T1", "2025T2", "2025T3", "2025T4", "2026T1", "2026T2"),
  formal      = c(26.3, 26.2, 26.6, 26.9, 27.0, 27.1, 27.0, 27.1, 27.0, 26.9, 26.5, 26.9, 26.9, 27.0),
  informal    = c(32.2, 32.3, 32.6, 32.5, 32.1, 32.2, 32.5, 32.4, 32.0, 32.6, 33.0, 32.9, 32.6, 33.7),
  desempleo   = c( 1.6,  1.7,  1.8,  1.6,  1.5,  1.6,  1.8,  1.6,  1.5,  1.6,  1.8,  1.6,  1.6,  1.6),
  pnea        = c(39.7, 39.8, 39.6, 39.8, 40.5, 40.2, 40.3, 40.9, 41.8, 41.6, 41.8, 42.1, 43.0, 42.6),
  entra_panel = c(  NA, 30.0, 29.1, 29.4, 28.8, 28.5, 28.2, 29.1, 28.9, 29.9, 30.0, 30.2, 30.4, 27.9),
  salio_panel = c(  NA, 29.7, 28.5, 29.2, 28.5, 28.5, 27.7, 28.8, 28.6, 29.6, 29.6, 29.8, 29.8, 27.7)
)
# Values quoted in the text (pp. 24-26)
text_anchor <- data.table(
  chart  = c(rep("dest_formal", 9), rep("orig_informal", 5)),
  period = c(rep("2023T1", 5), "2023T2", "2024T2", "2024T3", "2026T1",
             rep("2026T2", 5)),
  state  = c("formal", "informal", "desempleo", "pnea", "salio_panel",
             "formal", "formal", "formal", "formal",
             "formal", "informal", "desempleo", "pnea", "entra_panel")
)
# Annex p. 111, "Pruebas de significancia estadistica para atricion":
# is "Salio del panel" equally distributed across the 4 origin states?
annex_attr <- data.table(
  period = dest_formal$period,
  paper_F = c(4.3506, 1.9329, 1.1646, 2.7158, 0.6778, 1.2708, 4.1671, 4.7457,
              4.1340, 4.0323, 10.4236, 5.7357, 4.4084),
  paper_p = c(0.0088, 0.1379, 0.3175, 0.0578, 0.5355, 0.2823, 0.0097, 0.0047,
              0.0077, 0.0126, 0.0000, 0.0018, 0.0069)
)
# p. 25: formal -> informal flow "around 2.6 million" per quarter. The small
# chart on p. 25 has a mislabeled y axis ("Tasa de Informalidad Laboral (%)",
# 54.4-55.5): not used.
paper_flow_fi <- 2.6

long_paper <- function(tab, chart, page) {
  m <- melt(tab, id.vars = "period", variable.name = "state", value.name = "paper",
            variable.factor = FALSE)
  m[, `:=`(chart = chart, page = page)][!is.na(paper)]
}
paper <- rbind(long_paper(dest_formal, "dest_formal", 24L),
               long_paper(orig_informal, "orig_informal", 26L),
               long_paper(sankey, "sankey_millions", 23L))
paper[, source := "transcribed from chart"]
paper[text_anchor, on = .(chart, period, state), source := "transcribed from chart + quoted in text"]
paper[chart == "sankey_millions" & period == "2026T2" & state == "informal",
      source := "transcribed from chart (blurred: 33.1 or 33.7)"]
setcolorder(paper, c("chart", "page", "period", "state", "paper", "source"))
fwrite(paper, file.path(out_dir, "conasami_paper_values.csv"))
cat("Paper values transcribed:", nrow(paper), "cells\n")

# ── 1. Download (cached) ─────────────────────────────────────
cache_dir  <- Sys.getenv("ENOER_CACHE", tempdir())
cache_file <- file.path(cache_dir, "enoe_2023q1_2026q2_sdem.rds")
panel_file <- file.path(cache_dir, "enoe_2023q1_2026q2_panel_person_slim.rds")
keep_cols  <- c("panel_id", "slot_id", "spell", "period", "period_idx", "tipo", "n_ent",
                "eda", "sex", "r_def", "c_res", "clase1", "clase2", "emp_ppal",
                "fac_tri", "upm", "est_d_tri")

# ── 2. Panel at person level, complete interviews only ───────
# (the slim panel is cached too; delete it to rebuild from the raw tables)
if (file.exists(panel_file)) {
  panel <- readRDS(panel_file)
} else {
  if (file.exists(cache_file)) {
    x <- readRDS(cache_file)
  } else {
    x <- enoe_list(2023, 2026, start_q = 1, end_q = 2, tables = "sdem", quiet = FALSE)
    saveRDS(x, cache_file)
  }
  full <- enoe_panel(x, level = "person", sample = "all", filter_valid = TRUE)
  panel <- full[, intersect(keep_cols, names(full)), with = FALSE]
  setattr(panel, "enoe_checks", attr(full, "enoe_checks"))
  setattr(panel, "enoe_meta", attr(x, "enoe_meta"))
  rm(x, full); invisible(gc())
  saveRDS(panel, panel_file)
}
meta <- attr(panel, "enoe_meta")
chk  <- attr(panel, "enoe_checks")
cat("Cache:", normalizePath(cache_file, mustWork = FALSE),
    "\nDownload date:", format(meta$timestamp), "\n")
cat("Quarters loaded:", meta$n_ok, "of", meta$n_quarters, "\n")
if (length(meta$failed_keys) > 0L)
  cat("NOT AVAILABLE / FAILED:", paste(meta$failed_keys, collapse = ", "),
      "- results below cover the quarters that loaded.\n")
cat("\nDesign columns in SDEM:",
    paste(intersect(c("fac_tri", "fac_men", "upm", "est", "est_d_tri", "tipo", "mes_cal"),
                    names(panel)), collapse = ", "), "\n")
cat("emp_ppal values among the employed (clase2 == 1, 15-98), unweighted rows:\n")
print(panel[as.integer(clase2) == 1L & as.integer(eda) %in% 15:98, .N, by = .(emp_ppal)][order(emp_ppal)])

# ── 3. Transitions ───────────────────────────────────────────
has_design <- Sys.getenv("ENOER_SE", "1") != "0" &&
  all(c("upm", "est_d_tri") %in% names(panel)) && requireNamespace("survey", quietly = TRUE)
t0 <- proc.time()[["elapsed"]]
tr  <- enoe_panel_transitions(panel, age = c(15, 98), se = has_design)          # weighted
cat(sprintf("\nTransitions computed in %.0fs (se = %s)\n", proc.time()[["elapsed"]] - t0, has_design))
trR <- enoe_panel_transitions(panel, age = c(15, 98), entrants = "residual")  # residual
tr[,  `:=`(from_q = q_lab(from_period), to_q = q_lab(to_period))]
trR[, `:=`(from_q = q_lab(from_period), to_q = q_lab(to_period))]

# ── 4. Compare with the paper ────────────────────────────────
est_dest <- function(tr, view_col = "share_of_origin", se_col = "se_share_of_origin") {
  tr[from_state == "formal",
     .(chart = "dest_formal", period = from_q, state = to_state, enoeR = 100 * get(view_col),
       se_pp = if (se_col %in% names(tr)) 100 * get(se_col) else NA_real_)]
}
est_orig <- function(tr, view_col = "share_of_destination", se_col = "se_share_of_destination") {
  tr[to_state == "informal",
     .(chart = "orig_informal", period = to_q, state = from_state, enoeR = 100 * get(view_col),
       se_pp = if (se_col %in% names(tr)) 100 * get(se_col) else NA_real_)]
}
compare <- function(est, tol = 0.5) {
  m <- merge(paper[chart %in% c("dest_formal", "orig_informal")], est,
             by = c("chart", "period", "state"), all.x = TRUE)
  m[, diff_pp := enoeR - paper]
  m[, within_tol := abs(diff_pp) <= tol][]
}
fmt <- function(m) m[, `:=`(enoeR = round(enoeR, 2), se_pp = round(se_pp, 2),
                            diff_pp = round(diff_pp, 2))][]

cmpW <- compare(rbind(est_dest(tr), est_orig(tr)))
cmpR <- compare(rbind(est_dest(tr), est_orig(trR, se_col = "none")))
cmp  <- merge(cmpW[, .(chart, period, state, page, source, paper, enoeR_weighted = enoeR,
                       se_pp, diff_weighted = diff_pp)],
              cmpR[, .(chart, period, state, enoeR_residual = enoeR, diff_residual = diff_pp)],
              by = c("chart", "period", "state"))
cmp[, (c("enoeR_weighted", "diff_weighted", "enoeR_residual", "diff_residual", "se_pp")) :=
      lapply(.SD, round, 2), .SDcols = c("enoeR_weighted", "diff_weighted",
                                         "enoeR_residual", "diff_residual", "se_pp")]
cmp[, within_0.5pp := abs(diff_residual) <= 0.5]
ord <- function(d) d[order(if ("chart" %in% names(d)) d$chart else rep(1L, nrow(d)),
                           d$period, match(d$state, names(.tr_labels)))]
cat("\n=== p. 24 Destination of formal workers (% of origin; origin weights) ===\n")
print(ord(cmp[chart == "dest_formal", .(period, state, paper, enoeR = enoeR_weighted, se_pp,
                                       diff_pp = diff_weighted)]), nrows = 200)
cat("\n=== p. 26 Origin of informal workers (% of destination), both entrant variants ===\n")
print(ord(cmp[chart == "orig_informal", .(period, state, paper, weighted = enoeR_weighted,
                                         diff_w = diff_weighted, residual = enoeR_residual,
                                         diff_r = diff_residual, se_pp_w = se_pp)]), nrows = 200)
cat("\n=== Values quoted in the text ===\n")
print(ord(cmp[grepl("text", source), .(chart, period, state, paper, weighted = enoeR_weighted,
                                       residual = enoeR_residual)]))

summ <- function(m, by) m[!is.na(diff_pp), .(cells = .N, mean_abs_pp = round(mean(abs(diff_pp)), 3),
                                             max_abs_pp = round(max(abs(diff_pp)), 2),
                                             mean_diff_pp = round(mean(diff_pp), 3),
                                             share_within_0.5pp = round(mean(within_tol), 2)), by = by]
cat("\n=== Summary by chart and state (origin view: residual entrants) ===\n")
print(summ(cmpR, c("chart", "state")))
cat("\nSame, by chart and year of the x-axis quarter (residual):\n")
print(summ(cmpR[, yr := substr(period, 1, 4)], c("chart", "yr")))

# Stocks (Sankey nodes), millions: mid-columns are cross-sectional stocks
sank_est <- function(tr) rbind(
  tr[from_state %in% st, .(enoeR = sum(n) / 1e6), by = .(period = from_q, state = from_state)],
  tr[to_state %in% st & to_idx == max(to_idx), .(enoeR = sum(n_dest) / 1e6),
     by = .(period = to_q, state = to_state)],
  tr[from_state == "entra_panel", .(state = "entra_panel", enoeR = sum(n) / 1e6), by = .(period = to_q)],
  tr[to_state == "salio_panel", .(state = "salio_panel", enoeR = sum(n) / 1e6), by = .(period = to_q)],
  use.names = TRUE)
stk <- merge(paper[chart == "sankey_millions", .(period, state, paper, source)],
             sank_est(trR), by = c("period", "state"), all.x = TRUE)
stk <- merge(stk, sank_est(tr)[state == "entra_panel", .(period, state, entra_weighted = enoeR)],
             by = c("period", "state"), all.x = TRUE)
stk[, `:=`(enoeR = round(enoeR, 2), diff_M = round(enoeR - paper, 2),
           entra_weighted = round(entra_weighted, 2))]
cat("\n=== p. 23 Sankey nodes: enoeR - paper, millions (entra = residual) ===\n")
print(dcast(stk, period ~ state, value.var = "diff_M")[order(period)])
cat("Entrants, weighted vs residual vs paper (millions):\n")
print(stk[state == "entra_panel", .(period, paper, residual = enoeR, weighted = entra_weighted)])
print(stk[!is.na(diff_M), .(mean_abs_M = round(mean(abs(diff_M)), 3),
                            max_abs_M = round(max(abs(diff_M)), 2)), by = state])

fi <- tr[from_state == "formal" & to_state == "informal", .(period = from_q, flow_M = round(n / 1e6, 2))]
cat(sprintf("\nFormal -> informal flow (p. 25: ~%.1fM per quarter): range %.2f-%.2fM, mean %.2fM\n",
            paper_flow_fi, min(fi$flow_M), max(fi$flow_M), mean(fi$flow_M)))

# ── 5. Which choices matter? (sensitivity) ───────────────────
sens <- list()
add_sens <- function(name, est) {
  m <- compare(est)
  sens[[name]] <<- m[!is.na(diff_pp), .(variant = name, cells = .N,
                                        mean_abs_pp = round(mean(abs(diff_pp)), 3),
                                        max_abs_pp = round(max(abs(diff_pp)), 2)), by = chart]
}
add_sens("A. weighted entrants (dest. weights in origin view)", rbind(est_dest(tr), est_orig(tr)))
add_sens("R. residual entrants (origin-weighted flows)", rbind(est_dest(tr), est_orig(trR)))
# B. destination weights for followed persons in the destination view
trB <- copy(tr)
trB[from_state != "entra_panel", w_alt := fifelse(to_state == "salio_panel", n, n_dest)]
trB[from_state != "entra_panel", sh_alt := w_alt / sum(w_alt), by = .(from_idx, from_state)]
add_sens("B. dest. view with destination weights for the followed",
         rbind(est_dest(trB, "sh_alt", "none"), est_orig(trR, se_col = "none")))
# C. unweighted
trC <- copy(tr)
trC[from_state != "entra_panel", sh := n_unweighted / sum(n_unweighted), by = .(from_idx, from_state)]
trC[to_state != "salio_panel", sh2 := n_unweighted / sum(n_unweighted), by = .(to_idx, to_state)]
add_sens("C. unweighted", rbind(est_dest(trC, "sh", "none"), est_orig(trC, "sh2", "none")))
# D. face-to-face sample only (tipo == 1). From 2023 the phone sample has its
# own panel_id ("-t2"), so subsetting the panel equals rebuilding it.
cat("\nRows by tipo:\n"); print(panel[, .N, by = tipo])
trD <- enoe_panel_transitions(panel[tipo == 1L], entrants = "residual")
trD[, `:=`(from_q = q_lab(from_period), to_q = q_lab(to_period))]
add_sens("D. face-to-face only (tipo == 1), residual", rbind(est_dest(trD), est_orig(trD)))
# E. working age 15-64 instead of 15+
trE <- enoe_panel_transitions(panel, age = c(15, 64), entrants = "residual")
trE[, `:=`(from_q = q_lab(from_period), to_q = q_lab(to_period))]
add_sens("E. age 15-64, residual", rbind(est_dest(trE), est_orig(trE)))
cat(sprintf("\n2023T1 working-age population: 15-98 = %.2fM, 15-64 = %.2fM (paper Sankey sum: %.1fM)\n",
            tr[from_period == "2023-Q1" & from_state %in% st, sum(n)] / 1e6,
            trE[from_period == "2023-Q1" & from_state %in% st, sum(n)] / 1e6,
            sum(unlist(sankey[period == "2023T1", ..st]))))
sens <- rbindlist(sens)
cat("\n=== Sensitivity: distance to the transcribed bars (pp) ===\n"); print(sens)

# ── 6. Data-quality checks ───────────────────────────────────
cat("\nDuplicates (slot_id, quarter):", chk$duplicates,
    "| phone monthly records dropped:", chk$phone_months_dropped, "\n")
cat("Flags:\n"); print(unlist(chk$flags))
tm <- attr(tr, "enoe_transitions")
cat("Universe:", tm$universe, "| weight:", tm$weight, "\n")
cat("Skipped origins (no next quarter):",
    if (length(tm$skipped_origins)) paste(tm$skipped_origins, collapse = ", ") else "none", "\n")
cat("Unclassified persons in the universe (no_especificado):", sum(tm$unclassified$n), "\n")
cat("\nRetention t -> t+1 (design ceiling 0.80; paper footnote 2: 0.70-0.72):\n")
ret <- tm$retention[, .(from_period, n_origin, followed, retention = round(retention, 3),
                        retention_w = round(retention_w, 3))]
print(ret)
cat(sprintf("Weighted retention range: %.3f-%.3f\n", min(ret$retention_w), max(ret$retention_w)))
cat("\nWeighted retention by origin state (paper: unemployed followed less):\n")
ret_st <- dcast(tm$retention_by_state[from_state %in% st], from_period ~ from_state,
                value.var = "retention_w")
print(ret_st[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 3) else v)])

# Why does the paper follow ~0.3M more persons for origins 2023T1-T4 only?
# In 2023 INEGI reused person keys: a 5th interview (n_ent 5) in t and a
# new unit (n_ent 1) with the same key in t+1. enoeR starts a new spell
# there. Weighted persons whose reused key has the same sex and an age
# change of 0-1 years (what a key + sex + age match would link):
u15 <- panel[as.integer(eda) %in% 15:98 & as.integer(r_def) == 0L & as.integer(c_res) %in% c(1L, 3L)]
reuse <- rbindlist(lapply(sort(unique(u15$period_idx))[-uniqueN(u15$period_idx)], function(p) {
  a <- u15[period_idx == p & n_ent == 5L, .(slot_id, s0 = sex, e0 = as.integer(eda), w0 = fac_tri)]
  b <- u15[period_idx == p + 1L & n_ent == 1L, .(slot_id, s1 = sex, e1 = as.integer(eda))]
  m <- merge(a, b, by = "slot_id")
  data.table(period = q_lab(.period_label(p)), reused_key_M = round(sum(m$w0) / 1e6, 2),
             same_sex_age_M = round(m[s0 == s1 & (e1 - e0) %in% 0:1, sum(w0)] / 1e6, 3))
}))
reuse <- merge(reuse, stk[state == "salio_panel", .(period = q_lab(.period_label(
  as.integer(sub("T", "", substr(period, 1, 4))) * 4L + as.integer(substr(period, 6, 6)) - 2L)),
  salio_diff_M = diff_M)], by = "period", all.x = TRUE)
cat("\nReused keys (n_ent 5 -> 1) vs paper's extra followed (salio enoeR - paper), millions:\n")
print(reuse)
rm(u15)

# ── 7. Design-based test of attrition by origin state (annex p. 111) ──
# Rao-Scott F (survey::svychisq, statistic = "F") of origin state x salio,
# one origin quarter at a time, domain = universe. The paper's software and
# its unadjusted chi2 are not documented, so compare F / p, not the chi2.
if (has_design) {
  old <- options(survey.lonely.psu = "adjust")
  att <- rbindlist(lapply(sort(unique(panel$period_idx))[-length(unique(panel$period_idx))], function(p) {
    u <- panel[period_idx == p]
    u[, in_u := as.integer(eda) %in% 15:98 & as.integer(r_def) == 0L & as.integer(c_res) %in% c(1L, 3L)]
    u[, state := .labor_state(clase1, clase2, emp_ppal)]
    nxt <- panel[period_idx == p + 1L & as.integer(eda) %in% 15:98, panel_id]
    u[, salio := !panel_id %in% nxt]
    des <- survey::svydesign(ids = ~upm, strata = ~est_d_tri, weights = ~fac_tri,
                             data = as.data.frame(u[, .(upm, est_d_tri, fac_tri, in_u, state, salio)]),
                             nest = TRUE)
    des <- subset(des, in_u & state %in% st)
    r <- survey::svychisq(~state + salio, des, statistic = "F")
    data.table(period = q_lab(.period_label(p)), F = unname(r$statistic), p = unname(r$p.value))
  }))
  options(old)
  att <- merge(annex_attr, att, by = "period")
  att[, `:=`(F = round(F, 2), p = signif(p, 3), same_conclusion_5pct = (p < 0.05) == (paper_p < 0.05))]
  cat("\n=== Annex p. 111: attrition by origin state, Rao-Scott F ===\n"); print(att)
  fwrite(att, file.path(out_dir, "conasami_attrition_tests.csv"))
}

# ── 8. Figures ───────────────────────────────────────────────
save_png <- function(p, file, w, h) {
  ragg::agg_png(file.path(out_dir, file), width = w, height = h, units = "in", res = 200)
  print(p); invisible(grDevices::dev.off())
}
cap <- sprintf(paste0("Source: enoeR with INEGI, ENOE SDEM 2023Q1-2026Q2 (downloaded %s). ",
                      "Population 15+, fac_tri. n persons followed per quarter: %s-%s."),
               format(meta$timestamp, "%Y-%m-%d"),
               format(min(ret$followed), big.mark = ","), format(max(ret$followed), big.mark = ","))
bar_cols <- .tr_colors                                      # as on pp. 24 and 26
bar_cols[c("pnea", "desempleo")] <- c("#611232", "#A57F2C")
save_png(enoe_transitions_plot(tr, "formal", "destination", colors = bar_cols,
                               quarter_sep = "T") +
           ggplot2::labs(title = "Destino de las personas con empleo formal",
                         subtitle = paste("2023-2026. Origin quarter on the x axis; colours are",
                                          "the state in the next quarter (% of origin)"),
                         caption = cap),
         "conasami_destino_formal.png", 10, 5.8)
save_png(enoe_transitions_plot(trR, "informal", "origin", colors = bar_cols,
                               quarter_sep = "T") +
           ggplot2::labs(title = "Origen de las personas con empleo informal",
                         subtitle = paste("2023-2026. Destination quarter on the x axis; colours are",
                                          "the state in the previous quarter (% of destination;",
                                          "entrants = residual)"),
                         caption = cap),
         "conasami_origen_informal.png", 10, 5.8)
sankey_cols <- .tr_colors                                   # PNEA / desempleo as on p. 23
sankey_cols[c("pnea", "desempleo")] <- c("#A57F2C", "#D9C27A")
save_png(enoe_panel_sankey(trR, colors = sankey_cols, quarter_sep = "T") +
           ggplot2::labs(title = "Transiciones entre estados de la población en edad de trabajar",
                         subtitle = "2023-2026. Millions of persons aged 15+; entrants = residual of the stock",
                         caption = cap),
         "conasami_sankey.png", 18, 7)

fwrite(cmp, file.path(out_dir, "conasami_comparison.csv"))
fwrite(stk, file.path(out_dir, "conasami_stocks.csv"))
fwrite(sens, file.path(out_dir, "conasami_sensitivity.csv"))
fwrite(tm$retention, file.path(out_dir, "conasami_retention.csv"))
fwrite(tr,  file.path(out_dir, "conasami_transitions_weighted.csv"))
fwrite(trR, file.path(out_dir, "conasami_transitions_residual.csv"))
cat("\nFigures and tables written to", normalizePath(out_dir), "\n")
invisible(tr)
