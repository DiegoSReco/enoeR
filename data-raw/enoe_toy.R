# ============================================================
#  data-raw/enoe_toy.R
#  Build `enoe_toy`: a small SYNTHETIC object shaped like the output
#  of enoe_list(), used in examples and tests that must run offline.
#
#  It is NOT INEGI data. Values are random draws; only the structure
#  (table names, identification keys, rotation of dwellings over five
#  interviews, precoded labour fields and weights) follows the ENOE.
#
#  Run from the package root:  Rscript data-raw/enoe_toy.R
# ============================================================

library(data.table)
set.seed(20231)

quarters <- 1:4                       # 2023 Q1 - Q4
n_per_group <- 12L                    # dwellings per rotation group
starts <- -3:4                        # first interview, relative quarter

# ── Dwellings: each is interviewed up to five consecutive quarters ─────────
dw <- CJ(start = starts, k = seq_len(n_per_group))
dw[, `:=`(
  ent = sample(c(9L, 15L, 19L), .N, replace = TRUE),
  con = 1000L + seq_len(.N),
  v_sel = 1L,
  upm = 500L + (seq_len(.N) - 1L) %/% 4L,  # 4 dwellings per PSU
  n_pers = sample(1:3, .N, replace = TRUE, prob = c(0.3, 0.4, 0.3)),
  fac_tri = as.integer(round(runif(.N, 200, 600))),
  drop_at = ifelse(runif(.N) < 0.15, sample(2:5, .N, replace = TRUE), 99L)
)]
dw[, est_d_tri := ent * 10L + upm %% 3L]

# ── Persons: one household per dwelling ─────────────────────────────────────
pp <- dw[rep(seq_len(.N), n_pers)]
pp[, n_ren := seq_len(.N), by = con]
pp[, `:=`(
  sex = sample(1:2, .N, replace = TRUE),
  eda0 = sample(c(8:14, 15:80), .N, replace = TRUE)
)]

# Labour states: 1 formal, 2 informal, 3 desempleo, 4 PNEA
p_trans <- rbind(
  c(0.85, 0.08, 0.02, 0.05),
  c(0.08, 0.75, 0.03, 0.14),
  c(0.20, 0.35, 0.25, 0.20),
  c(0.03, 0.10, 0.02, 0.85)
)
draw_state <- function(prev) {
  vapply(prev, function(s) sample(1:4, 1L, prob = p_trans[s, ]), integer(1L))
}

rows <- list()
for (q in quarters) {
  # dwellings in sample this quarter and not yet lost to attrition
  d <- pp[q >= start & q <= start + 4L]
  d[, n_ent := q - start + 1L]
  d <- d[n_ent < drop_at]
  d[, `:=`(quarter = q, eda = eda0 + as.integer(q >= 3L & con %% 4L == 0L))]
  rows[[q]] <- d
}
long <- rbindlist(rows)
setorder(long, con, n_ren, quarter)

# States evolve along each person's own observations
long[, state := {
  s <- integer(.N)
  s[1L] <- sample(1:4, 1L, prob = c(0.27, 0.32, 0.02, 0.39))
  if (.N > 1L) for (i in 2:.N) s[i] <- draw_state(s[i - 1L])
  s
}, by = .(con, n_ren)]

long[, `:=`(
  clase1   = fifelse(state %in% 1:3, 1L, 2L),
  clase2   = fcase(state %in% 1:2, 1L, state == 3L, 2L,
                   state == 4L, sample(3:4, .N, replace = TRUE)),
  emp_ppal = fcase(state == 1L, 2L, state == 2L, 1L, default = 0L)
)]
# Under 15: outside the labour universe; labour fields left missing
long[eda < 15L, `:=`(clase1 = NA_integer_, clase2 = NA_integer_,
                     emp_ppal = NA_integer_)]

up <- function(dt) setnames(dt, toupper(names(dt)))

make_quarter <- function(q) {
  d <- long[quarter == q]
  common <- d[, .(CD_A = 1L, ENT = ent, CON = con, V_SEL = v_sel,
                  TIPO = 1L, MES_CAL = 3L * q - 2L)]
  sdem <- cbind(common, d[, .(
    N_HOG = 1L, H_MUD = 0L, N_REN = n_ren, R_DEF = 0L, C_RES = 1L,
    EDA = eda, SEX = sex, N_ENT = n_ent, UPM = upm, EST_D_TRI = est_d_tri,
    CLASE1 = clase1, CLASE2 = clase2, EMP_PPAL = emp_ppal, FAC_TRI = fac_tri
  )])
  coe <- sdem[EDA >= 12L, .(CD_A, ENT, CON, V_SEL, TIPO, MES_CAL, N_HOG,
                            H_MUD, N_REN, N_ENT, FAC_TRI,
                            P1 = fifelse(CLASE2 %in% 1L, 1L, 2L))]
  hog <- unique(sdem[, .(CD_A, ENT, CON, V_SEL, TIPO, MES_CAL, N_HOG, H_MUD,
                         R_DEF, N_ENT, FAC_TRI)])
  viv <- unique(sdem[, .(CD_A, ENT, CON, V_SEL, TIPO, MES_CAL, N_ENT,
                         UPM, EST_D_TRI, FAC_TRI)])
  list(sdem = sdem, coe1t = coe, hog = hog, viv = viv)
}

enoe_toy <- lapply(quarters, make_quarter)
names(enoe_toy) <- sprintf("enoe_2023_t%d", quarters)
attr(enoe_toy, "enoe_meta") <- list(
  start_year = 2023L, end_year = 2023L, start_q = 1L, end_q = 4L,
  tables = c("sdem", "coe1t", "hog", "viv"),
  n_quarters = 4L, n_ok = 4L, n_failed = 0L, failed_keys = character(),
  timestamp = as.POSIXct("2023-12-31 00:00:00", tz = "UTC")
)

vapply(enoe_toy, function(q) nrow(q$sdem), integer(1L))
usethis_available <- requireNamespace("usethis", quietly = TRUE)
if (usethis_available) {
  usethis::use_data(enoe_toy, overwrite = TRUE, compress = "xz")
} else {
  dir.create("data", showWarnings = FALSE)
  save(enoe_toy, file = "data/enoe_toy.rda", compress = "xz")
}
