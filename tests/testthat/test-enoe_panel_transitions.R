library(data.table)

# One SDEM row per person; every person lives in a different dwelling (CON)
mk_tr <- function(con, n_ent, eda, clase1, clase2, emp_ppal, fac_tri) {
  list(sdem = data.table(
    ENT = 9L, CON = con, V_SEL = 1L, N_HOG = 1L, H_MUD = 0L, N_REN = 1L,
    R_DEF = 0L, C_RES = 1L, EDA = eda, SEX = 1L, N_ENT = n_ent,
    CLASE1 = clase1, CLASE2 = clase2, EMP_PPAL = emp_ppal, FAC_TRI = fac_tri
  ))
}

# A: formal -> informal -> formal      (weights 100, 110, 120)
# B: formal in t1, then lost           (200)
# C: unemployed -> PNEA                (50, 60)
# D: PNEA in t1, then lost             (10)
# F: new in t2, informal               (70)
# E: 14 years old in t1 (out of universe), 15 and informal in t2 (80)
x_tr <- list(
  enoe_2023_t1 = mk_tr(con = 1:5, n_ent = c(1L, 1L, 1L, 2L, 1L),
                       eda = c(30L, 40L, 25L, 50L, 14L),
                       clase1 = c(1L, 1L, 1L, 2L, 2L), clase2 = c(1L, 1L, 2L, 4L, 4L),
                       emp_ppal = c(2L, 2L, 0L, 0L, 0L),
                       fac_tri = c(100, 200, 50, 10, 30)),
  enoe_2023_t2 = mk_tr(con = c(1L, 3L, 6L, 5L), n_ent = c(2L, 2L, 1L, 2L),
                       eda = c(30L, 25L, 33L, 15L),
                       clase1 = c(1L, 2L, 1L, 1L), clase2 = c(1L, 3L, 1L, 1L),
                       emp_ppal = c(1L, 0L, 1L, 1L),
                       fac_tri = c(110, 60, 70, 80)),
  enoe_2023_t3 = mk_tr(con = 1L, n_ent = 3L, eda = 31L, clase1 = 1L,
                       clase2 = 1L, emp_ppal = 2L, fac_tri = 120)
)

test_that("labour states follow clase1 / clase2 / emp_ppal", {
  s <- enoeR:::.labor_state(clase1 = c(1, 1, 1, 2, 2, 1, NA),
                            clase2 = c(1, 1, 2, 3, 4, 1, NA),
                            emp_ppal = c(1, 2, 0, 0, 0, NA, NA))
  expect_equal(s, c("informal", "formal", "desempleo", "pnea", "pnea",
                    "no_especificado", "no_especificado"))
})

test_that("destination shares use origin weights and sum to 1", {
  tr <- enoe_panel_transitions(enoe_panel(x_tr, "person"))
  t1 <- tr[from_period == "2023-Q1"]
  f  <- t1[from_state == "formal"]
  expect_equal(f[to_state == "informal", n], 100)          # origin weight of A
  expect_equal(f[to_state == "informal", n_dest], 110)     # destination weight
  expect_equal(f[to_state == "salio_panel", n], 200)
  expect_true(is.na(f[to_state == "salio_panel", n_dest]))
  expect_equal(f[to_state == "informal", share_of_origin], 1 / 3)
  sums <- tr[from_state != "entra_panel", sum(share_of_origin), by = .(from_idx, from_state)]
  expect_equal(sums$V1, rep(1, nrow(sums)))
  expect_equal(t1[from_state == "desempleo" & to_state == "pnea", share_of_origin], 1)
})

test_that("origin shares use destination weights and include entrants", {
  tr <- enoe_panel_transitions(enoe_panel(x_tr, "person"))
  inf <- tr[to_period == "2023-Q2" & to_state == "informal"]
  # A from formal (110), F new (70), E entered the age range (80)
  expect_equal(inf[from_state == "formal", n_dest], 110)
  expect_equal(inf[from_state == "entra_panel", n], 150)
  expect_equal(inf[from_state == "entra_panel", n_unweighted], 2L)
  expect_equal(inf[from_state == "formal", share_of_destination], 110 / 260)
  sums <- tr[to_state != "salio_panel", sum(share_of_destination), by = .(to_idx, to_state)]
  expect_equal(sums$V1, rep(1, nrow(sums)))
})

test_that("residual entrants: origin-weighted flows, entrants close the stock", {
  tr <- enoe_panel_transitions(enoe_panel(x_tr, "person"), entrants = "residual")
  inf <- tr[to_period == "2023-Q2" & to_state == "informal"]
  # stock of informal in Q2 = 110 + 70 + 80 = 260; A's flow keeps origin w 100
  expect_equal(inf[from_state == "formal", n], 100)
  expect_equal(inf[from_state == "entra_panel", n], 160)
  expect_equal(inf[from_state == "entra_panel", n_dest], 150)
  expect_equal(inf[from_state == "formal", share_of_destination], 100 / 260)
  # incoming n add up to the destination stock
  expect_equal(tr[to_period == "2023-Q2" & to_state != "salio_panel", sum(n), by = to_state]$V1,
               tr[to_period == "2023-Q2" & to_state != "salio_panel", sum(n_dest), by = to_state]$V1)
  # PNEA in Q2 has no entrants: C (50 -> 60) leaves a residual of 10
  pn <- tr[to_period == "2023-Q2" & to_state == "pnea" & from_state == "entra_panel"]
  expect_equal(pn$n, 10)
  expect_equal(pn$n_unweighted, 0L)
  # destination view unchanged
  tw <- enoe_panel_transitions(enoe_panel(x_tr, "person"))
  expect_equal(tr[from_state != "entra_panel", share_of_origin],
               tw[from_state != "entra_panel", share_of_origin])
  expect_equal(attr(tr, "enoe_transitions")$entrants, "residual")
})

test_that("stocks: sums of n give cross-sectional weighted totals", {
  tr <- enoe_panel_transitions(enoe_panel(x_tr, "person"))
  st <- tr[from_period == "2023-Q1" & from_state != "entra_panel",
           .(n = sum(n)), by = from_state]
  expect_equal(st[from_state == "formal", n], 300)
  expect_equal(st[from_state == "pnea", n], 10)   # E (age 14) excluded
  st2 <- tr[to_period == "2023-Q2" & to_state != "salio_panel",
            .(n = sum(n_dest)), by = to_state]
  expect_equal(st2[to_state == "informal", n], 260)
})

test_that("age range is a parameter", {
  tr <- enoe_panel_transitions(enoe_panel(x_tr, "person"), age = c(12, 98))
  e <- tr[from_period == "2023-Q1" & from_state == "pnea"]
  expect_equal(sum(e$n), 40)
  expect_equal(e[to_state == "informal", n], 30)   # E now followed
})

test_that("no transitions across gaps between quarters", {
  y <- list(
    enoe_2019_t4 = mk_tr(1L, 1L, 30L, 1L, 1L, 2L, 100),
    enoe_2020_t1 = mk_tr(1L, 2L, 30L, 1L, 1L, 1L, 100),
    enoe_2020_t3 = mk_tr(1L, 4L, 31L, 1L, 1L, 1L, 100)
  )
  p <- enoe_panel(y, "person")
  expect_message(tr <- enoe_panel_transitions(p), "2020-Q1")
  expect_equal(unique(tr$from_period), "2019-Q4")
  expect_equal(attr(tr, "enoe_transitions")$skipped_origins, "2020-Q1")
  expect_error(enoe_panel_transitions(p[period_idx != min(period_idx)]),
               "consecutive")
})

test_that("retention and state rules are attached", {
  tr <- enoe_panel_transitions(enoe_panel(x_tr, "person"))
  meta <- attr(tr, "enoe_transitions")
  r1 <- meta$retention[from_period == "2023-Q1"]
  expect_equal(r1$retention, 2 / 4)                 # A and C of A, B, C, D (E is 14)
  expect_equal(r1$retention_w, 150 / 360)
  expect_true(all(c("formal", "informal", "salio_panel") %in% attr(tr, "enoe_states")$state))
})

test_that("input checks", {
  expect_error(enoe_panel_transitions(data.table(a = 1)), "missing")
  p <- enoe_panel(x_tr, "person")
  expect_error(enoe_panel_transitions(p, age = 15), "age")
  expect_error(enoe_panel_transitions(p, weight = "nope"), "weight")
})

test_that("transition plots and Sankey are ggplot objects", {
  skip_if_not_installed("ggplot2")
  p  <- enoe_panel(x_tr, "person")
  tr <- enoe_panel_transitions(p)
  expect_s3_class(enoe_transitions_plot(tr, "formal", "destination"), "ggplot")
  expect_s3_class(enoe_transitions_plot(tr, "informal", "origin"), "ggplot")
  expect_s3_class(enoe_panel_sankey(tr), "ggplot")
  expect_s3_class(enoe_panel_sankey(p, entry_exit = FALSE, min_flow = 75), "ggplot")
  # build without errors
  expect_silent(ggplot2::ggplot_build(enoe_panel_sankey(tr)))
  expect_silent(ggplot2::ggplot_build(enoe_transitions_plot(tr, "formal")))
})

test_that("plots use English labels and selectable palettes", {
  skip_if_not_installed("ggplot2")
  p  <- enoe_panel(x_tr, "person")
  tr <- enoe_panel_transitions(p)
  g  <- enoe_transitions_plot(tr, "formal", "destination", palette = "okabe_ito")
  expect_true("Left panel" %in% levels(g$data$cat))
  fills <- ggplot2::ggplot_build(g)$data[[1]]$fill
  expect_true(.tr_palettes$okabe_ito[["informal"]] %in% fills)
  g1 <- enoe_transitions_plot(tr, "informal", "destination")
  expect_true("Formal" %in% levels(g1$data$cat))
  g2 <- enoe_transitions_plot(tr, "informal", "origin", palette = "arctic",
                              colors = c(formal = "#123456"))
  expect_true("#123456" %in% ggplot2::ggplot_build(g2)$data[[1]]$fill)
  expect_true("Entered panel" %in% levels(g2$data$cat))
  for (pal in names(.tr_palettes))
    expect_silent(ggplot2::ggplot_build(enoe_panel_sankey(tr, palette = pal)))
  expect_error(enoe_panel_sankey(tr, palette = "nope"))
  expect_error(enoe_transitions_plot(tr, colors = c(foo = "red")), "named by state")
})

test_that("design-based SEs are added with se = TRUE", {
  skip_if_not_installed("survey")
  p <- enoe_panel(x_tr, "person")
  expect_error(enoe_panel_transitions(p, se = TRUE), "Design column")
  set(p, j = "upm", value = as.integer(p$con))
  set(p, j = "est_d_tri", value = 1L)
  tr <- enoe_panel_transitions(p, se = TRUE)
  expect_true(all(c("se_share_of_origin", "se_share_of_destination") %in% names(tr)))
  expect_true(all(tr$se_share_of_origin >= 0, na.rm = TRUE))
  expect_true(all(is.na(tr[from_state == "entra_panel", se_share_of_origin])))
  expect_false(anyNA(tr[from_state == "formal", se_share_of_origin]))
})

test_that("fac is used before 2020 Q3 and fac_tri from then on", {
  p <- enoe_panel(enoe_toy, level = "person", filter_valid = TRUE)
  # shift the quarters so that only the first one falls before 2020 Q3
  p <- p[period_idx %in% sort(unique(period_idx))[1:3]]
  first <- min(p$period_idx)
  set(p, j = "period_idx", value = p$period_idx - first + 2020L * 4L + 1L)
  ref <- copy(p)
  old <- p$period_idx < 2020L * 4L + 2L
  set(p, j = "fac", value = ifelse(old, p$fac_tri, NA_integer_))
  set(p, j = "est_d", value = ifelse(old, p$est_d_tri, NA_integer_))
  set(p, i = which(old), j = "fac_tri", value = NA_integer_)
  set(p, i = which(old), j = "est_d_tri", value = NA_integer_)

  a <- suppressMessages(enoe_panel_transitions(ref))
  b <- suppressMessages(enoe_panel_transitions(p))
  expect_equal(b$n, a$n)
  expect_equal(attr(b, "enoe_transitions")$weight, "fac_tri (fac before 2020 Q3)")
  # an explicit column is used as it is
  expect_error(suppressMessages(enoe_panel_transitions(p, weight = "fac_tri")),
               "missing values in the universe")
  skip_if_not_installed("survey")
  a <- suppressMessages(enoe_panel_transitions(ref, se = TRUE))
  b <- suppressMessages(enoe_panel_transitions(p, se = TRUE))
  expect_equal(b$se_share_of_origin, a$se_share_of_origin)
})
