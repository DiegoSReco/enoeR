# enoe_panel_load() is tested offline: enoe_list() is replaced by enoe_toy.
fake_list <- function(calls = new.env()) {
  function(start_year, end_year, start_q, end_q, tables, quiet, ...) {
    key <- sprintf("enoe_%d_t%d", start_year, start_q)
    calls$n <- c(calls$n, key)
    stats::setNames(list(enoe_toy[[key]]), key)
  }
}
toy_range <- function() {
  p <- .enoe_parse_period(names(enoe_toy))
  i <- p$year * 4L + p$quarter
  list(y0 = p$year[which.min(i)], q0 = p$quarter[which.min(i)],
       y1 = p$year[which.max(i)], q1 = p$quarter[which.max(i)])
}

test_that("enoe_panel_load() gives the same panel as enoe_panel()", {
  testthat::local_mocked_bindings(enoe_list = fake_list())
  r <- toy_range()
  for (lv in c("person", "household")) for (fv in c(FALSE, TRUE)) {
    a <- enoe_panel(enoe_toy, level = lv, filter_valid = fv)
    b <- enoe_panel_load(r$y0, r$y1, r$q0, r$q1, level = lv,
                         tables = names(enoe_toy[[1L]]),
                         filter_valid = fv, quiet = TRUE)
    expect_equal(b, a)
  }
})

test_that("vars keeps the panel columns and warns on unknown names", {
  testthat::local_mocked_bindings(enoe_list = fake_list())
  r <- toy_range()
  full <- enoe_panel(enoe_toy, "person")
  expect_warning(
    p <- enoe_panel_load(r$y0, r$y1, r$q0, r$q1, vars = "nope",
                         tables = names(enoe_toy[[1L]]), quiet = TRUE),
    "nope")
  expect_true(all(names(p) %in% names(full)))
  expect_equal(p$panel_id, full$panel_id)
  expect_equal(p$n_ent_ok, full$n_ent_ok)
})

test_that("the cache avoids a second download", {
  calls <- new.env()
  testthat::local_mocked_bindings(enoe_list = fake_list(calls))
  r <- toy_range()
  dir <- tempfile("cache")
  on.exit(unlink(dir, recursive = TRUE))
  a <- enoe_panel_load(r$y0, r$y1, r$q0, r$q1, cache_dir = dir, quiet = TRUE,
                       tables = "sdem")
  n <- length(calls$n)
  b <- enoe_panel_load(r$y0, r$y1, r$q0, r$q1, cache_dir = dir, quiet = TRUE,
                       tables = "sdem")
  expect_equal(length(calls$n), n)
  expect_equal(b, a)
})

test_that("building a panel does not modify the input", {
  x <- list(
    enoe_2023_t1 = list(sdem = data.table::data.table(
      CVE_ENT = 1L, CON = 1L, V_SEL = 1L, N_HOG = 1L, H_MUD = 0L, N_REN = 1:3,
      N_ENT = 1L, R_DEF = 0L, C_RES = 1L, EDA = c(30L, 40L, 50L))),
    enoe_2023_t2 = list(sdem = data.table::data.table(
      CVE_ENT = 1L, CON = 1L, V_SEL = 1L, N_HOG = 1L, H_MUD = 0L, N_REN = 1:3,
      N_ENT = 2L, R_DEF = 0L, C_RES = 1L, EDA = c(30L, 40L, 50L))))
  before <- lapply(x, function(q) data.table::copy(q$sdem))
  joined <- lapply(x, enoe_join, level = "person", checks = FALSE)
  joined_before <- lapply(joined, data.table::copy)
  p1 <- enoe_panel(x, "person", filter_valid = TRUE)
  p2 <- enoe_panel(joined, "person")
  p1[1L, eda := 99L]
  p2[1L, eda := 99L]
  for (k in names(x)) {
    expect_equal(x[[k]]$sdem, before[[k]])
    expect_equal(joined[[k]], joined_before[[k]])
  }
})

test_that("joins by reference match merge()", {
  q <- enoe_toy[[1L]]
  got <- enoe_join(q, "person", checks = FALSE)
  expect_equal(nrow(got), nrow(q$sdem))
  want <- data.table::copy(q$sdem)
  data.table::setnames(want, tolower(names(want)))
  for (nm in setdiff(names(q), "sdem")) {
    y <- data.table::copy(q[[nm]])
    data.table::setnames(y, tolower(names(y)))
    keys <- .join_keys(names(want), names(y), .tbl_level[[nm]], nm)
    y <- unique(y, by = keys)
    dup <- setdiff(intersect(names(want), names(y)), keys)
    if (length(dup)) data.table::set(y, j = dup, value = NULL)
    want <- merge(want, y, by = keys, all.x = TRUE, sort = FALSE)
  }
  expect_equal(got, want)
})
