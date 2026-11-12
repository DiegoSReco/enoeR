# ============================================================
#  cheatsheet/build.R
#  Builds the enoeR cheat sheet (US Letter landscape, 2 pages):
#    cheatsheet/enoeR-cheatsheet.html  (source, edit this)
#    cheatsheet/enoeR-cheatsheet.pdf   (printed with headless Chrome / Edge)
#    cheatsheet/enoeR-cheatsheet-p1.png, -p2.png (1100 x 850 previews)
#
#  Run from the package root:
#    "C:/Program Files/R/R-4.5.2/bin/Rscript.exe" cheatsheet/build.R
#
#  Needs: magick and Google Chrome, Chromium or Microsoft Edge (headless
#  printing). Set CHROME_PATH to use a specific browser.
#  Steps:
#    1. Refresh cheatsheet/img/ (logo from man/figures; transition figures
#       from data-raw/output/ when that git-ignored folder exists, otherwise
#       the committed copies are used).
#    2. Fill version, date and URL in the HTML footer from DESCRIPTION.
#    3. Check that no column overflows (headless Chrome --dump-dom).
#    4. Print to PDF, check it has exactly 2 pages, write PNG previews.
#    5. Check that every function on the sheet is exported
#       (cheatsheet/check_functions.R).
# ============================================================

stopifnot(file.exists("DESCRIPTION"))            # run from the package root
for (p in c("magick")) if (!requireNamespace(p, quietly = TRUE)) stop("Install '", p, "'.")

cs_dir   <- "cheatsheet"
html     <- file.path(cs_dir, "enoeR-cheatsheet.html")
pdf      <- file.path(cs_dir, "enoeR-cheatsheet.pdf")
img_dir  <- file.path(cs_dir, "img")
dir.create(img_dir, showWarnings = FALSE)

# ── 1. Images ────────────────────────────────────────────────
logo <- magick::image_read(file.path("man", "figures", "logo.png"))
magick::image_write(magick::image_scale(logo, "x400"), file.path(img_dir, "logo.png"))

# Downscaled copies (about 2x the printed size), so the folder stays small.
# (Colour quantisation is avoided: it darkened the palette.)
figs <- c(conasami_destino_formal.png = "1000x",
          conasami_sankey.png = "1800x")
src_dir <- file.path("data-raw", "output")
for (f in names(figs)) {
  src <- file.path(src_dir, f)
  if (file.exists(src)) {
    im <- magick::image_scale(magick::image_read(src), figs[[f]])
    magick::image_write(im, file.path(img_dir, f), format = "png", depth = 8)
  } else if (!file.exists(file.path(img_dir, f))) {
    stop("Missing ", f, ": run data-raw/replicate_conasami_transitions.R first.")
  }
}

# ── 2. Footer fields from DESCRIPTION ────────────────────────
desc    <- read.dcf("DESCRIPTION", fields = c("Package", "Version", "URL", "License"))
version <- desc[1, "Version"]
url     <- trimws(strsplit(desc[1, "URL"], ",")[[1]][1])
if (grepl("your-username", url, fixed = TRUE)) {
  # DESCRIPTION still has the template URL; use the repository named in the
  # README installation instructions until DESCRIPTION is fixed.
  warning("DESCRIPTION URL is a placeholder (", url, "); using github.com/DiegoSReco/enoeR.")
  url <- "https://github.com/DiegoSReco/enoeR"
}
fields <- c(version = version,
            updated = format(Sys.Date(), "%Y-%m-%d"),
            url     = sub("^https?://", "", url),
            license = desc[1, "License"])

txt <- readLines(html, encoding = "UTF-8", warn = FALSE)
for (k in names(fields)) {
  pat <- sprintf('(<span data-fill="%s">)[^<]*(</span>)', k)
  txt <- gsub(pat, paste0("\\1", fields[[k]], "\\2"), txt)
}
txt <- gsub('(<a data-fill-href="url" href=")[^"]*(")', paste0("\\1", url, "\\2"), txt)
con <- file(html, open = "wb"); writeLines(enc2utf8(txt), con, useBytes = TRUE); close(con)  # UTF-8, LF

# ── 3. Browser ───────────────────────────────────────────────
find_browser <- function() {
  cand <- c(Sys.getenv("CHROME_PATH"),
            "C:/Program Files/Google/Chrome/Application/chrome.exe",
            "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe",
            "C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe",
            "C:/Program Files/Microsoft/Edge/Application/msedge.exe",
            "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome",
            Sys.which(c("google-chrome", "chromium", "chromium-browser", "microsoft-edge")))
  cand <- cand[nzchar(cand) & file.exists(cand)]
  if (length(cand) == 0L) stop("No Chrome/Edge found; set CHROME_PATH.")
  cand[1L]
}
browser  <- find_browser()
file_url <- paste0("file:///", gsub("\\\\", "/", normalizePath(html)))
profile  <- tempfile("chrome-profile")
base_args <- c("--headless=new", "--disable-gpu", "--no-first-run",
               "--allow-file-access-from-files",
               shQuote(paste0("--user-data-dir=", profile)))

# Overflow check: the page script marks overflowing boxes with data-overflow.
dom <- system2(browser, c(base_args, "--virtual-time-budget=3000", "--dump-dom",
                          shQuote(file_url)), stdout = TRUE, stderr = FALSE)
over <- regmatches(dom, regexpr('data-overflow="[^"]+"', dom))
if (length(over) > 0L)
  warning("Overflowing boxes: ", paste(unique(over), collapse = "; "))

# ── 4. PDF and previews ──────────────────────────────────────
if (file.exists(pdf)) invisible(file.remove(pdf))
system2(browser, c(base_args, "--no-pdf-header-footer", "--print-to-pdf-no-header",
                   shQuote(paste0("--print-to-pdf=", normalizePath(pdf, mustWork = FALSE))),
                   shQuote(file_url)), stdout = FALSE, stderr = FALSE)
if (!file.exists(pdf)) stop("The browser did not write ", pdf)

# Page count from the PDF page objects (no ghostscript / pdftools needed).
raw_pdf <- readBin(pdf, "raw", file.info(pdf)$size)
pdf_txt <- rawToChar(raw_pdf[raw_pdf != as.raw(0)])
n_pages <- length(gregexpr("/Type\\s*/Page(?![a-zA-Z])", pdf_txt, perl = TRUE, useBytes = TRUE)[[1]])
if (n_pages != 2L) stop("The cheat sheet has ", n_pages, " pages; it must have 2.")

# Previews: screenshot of the HTML (two 11 x 8.5 in pages stacked = 1056 x 1632
# CSS px), cut in two and scaled to 1100 x 850 (Posit's thumbnail size).
shot <- tempfile(fileext = ".png")
system2(browser, c(base_args, "--hide-scrollbars", "--force-device-scale-factor=2",
                   "--window-size=1056,1632", "--virtual-time-budget=3000",
                   shQuote(paste0("--screenshot=", shot)), shQuote(file_url)),
        stdout = FALSE, stderr = FALSE)
if (!file.exists(shot)) stop("The browser did not write the screenshot.")
full <- magick::image_read(shot)
w <- magick::image_info(full)$width
h <- magick::image_info(full)$height %/% 2
for (i in 1:2) {
  pg <- magick::image_crop(full, sprintf("%dx%d+0+%d", w, h, (i - 1) * h))
  magick::image_write(magick::image_scale(pg, "1100x850!"),
                      file.path(cs_dir, sprintf("enoeR-cheatsheet-p%d.png", i)), format = "png")
}
message("Wrote ", pdf, " (", n_pages, " pages, ", desc[1, "Package"], " ", version,
        ", updated ", fields[["updated"]], ") with ", basename(browser))

# ── 5. Exported functions ────────────────────────────────────
source(file.path(cs_dir, "check_functions.R"))
