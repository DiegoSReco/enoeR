# ============================================================
#  data-raw/readme_figures.R
#  README figures of the labour-state transitions:
#    man/figures/transitions-destination-formal.png  (palette "okabe_ito")
#    man/figures/transitions-sankey.png              (palette "okabe_ito")
#
#  Uses the slim person-level panel 2023 Q1 - 2026 Q2 cached by
#  data-raw/replicate_conasami_transitions.R (run that script first).
#  Run from the package root:
#    ENOER_CACHE=C:/Users/Diego/enoeR_cache Rscript data-raw/readme_figures.R
# ============================================================

pkgload::load_all(".", quiet = TRUE)

cache_dir  <- Sys.getenv("ENOER_CACHE", tempdir())
panel_file <- file.path(cache_dir, "enoe_2023q1_2026q2_panel_person_slim.rds")
if (!file.exists(panel_file))
  stop("Cached panel not found: run data-raw/replicate_conasami_transitions.R first.")
panel <- readRDS(panel_file)
meta  <- attr(panel, "enoe_meta")

tr  <- enoe_panel_transitions(panel, age = c(15, 98))                         # weighted
trR <- enoe_panel_transitions(panel, age = c(15, 98), entrants = "residual")  # Sankey

cap <- sprintf(paste0("Source: enoeR with INEGI, ENOE SDEM 2023Q1-2026Q2 ",
                      "(downloaded %s). Population 15+, fac_tri. Created by @DiegoSReco."),
               format(meta$timestamp, "%Y-%m-%d"))

save_png <- function(p, file, w, h) {
  ragg::agg_png(file.path("man", "figures", file), width = w, height = h,
                units = "in", res = 100)
  print(p); invisible(grDevices::dev.off())
}

save_png(enoe_transitions_plot(tr, "formal", "destination",
                               palette = "okabe_ito", quarter_sep = "Q") +
           ggplot2::labs(caption = cap),
         "transitions-destination-formal.png", 10, 5.8)

save_png(enoe_panel_sankey(trR, palette = "okabe_ito") +
           ggplot2::labs(subtitle = paste("2023-2026. Millions of persons aged 15+;",
                                          "ribbons link consecutive quarters"),
                         caption = cap),
         "transitions-sankey.png", 18, 7)
