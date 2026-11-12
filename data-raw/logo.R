# ============================================================
#  data-raw/logo.R
#  Builds the enoeR hex sticker: man/figures/logo.svg (hand-written SVG)
#  and man/figures/logo.png (rasterised with magick's librsvg delegate).
#
#  Run from the package root:
#    "C:/Program Files/R/R-4.5.2/bin/Rscript.exe" data-raw/logo.R
#
#  Design: an original flat-vector worker (hard hat, hi-vis vest) pointing at
#  an ascending bar chart whose last bar is stacked with the four labour
#  states used by enoe_panel_transitions() (.tr_colors in
#  R/enoe_panel_transitions.R): formal, informal, desempleo, PNEA.
#  Geometry follows the hexSticker convention (pointy top, width/height =
#  sqrt(3)/2), drawn on a 1200 x 1386 canvas with a transparent background.
#  Needs: magick (built with rsvg; check magick::magick_config()$rsvg).
# ============================================================

stopifnot(file.exists("DESCRIPTION"))            # run from the package root
if (!requireNamespace("magick", quietly = TRUE)) stop("Install 'magick'.")
if (!isTRUE(magick::magick_config()$rsvg)) stop("magick was built without rsvg.")

out_dir <- file.path("man", "figures")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# Palette: labour states copied from .tr_colors (keep in sync), plus sticker
# colours.
col <- list(
  formal    = "#9F2241",
  informal  = "#1E5B4F",
  desempleo = "#D4AF37",
  pnea      = "#8B6B3D",
  bg        = "#FBF6EC",
  border    = "#9F2241",
  ink       = "#24312D",
  helmet    = "#E8B923",
  helmet_dk = "#C29516",
  skin      = "#B9784A",
  shirt     = "#1E5B4F",
  vest      = "#EE7A22",
  stripe    = "#F4EFE6",
  pants     = "#2E3A46",
  boots     = "#3A2A1E",
  bar_light = "#D9B9C1",
  bar_mid   = "#C37C8E"
)

W <- 1200
H <- round(W * 2 / sqrt(3))                     # 1386: regular pointy-top hexagon
hex_pts <- function(inset) {
  # vertices of a regular hexagon shrunk by `inset` (in px) toward the centre
  cx <- W / 2; cy <- H / 2; r <- H / 2 - inset / cos(pi / 6)
  a  <- pi / 2 + seq(0, 5) * pi / 3
  paste(sprintf("%.1f,%.1f", cx + r * cos(a) * 1, cy - r * sin(a)), collapse = " ")
}

# Bars: x, height (baseline y = 960); last bar stacked by labour state
base_y <- 960
bars <- data.frame(x = c(640, 728, 816, 904), w = 72,
                   h = c(150, 245, 345, 470),
                   fill = c(col$bar_light, col$bar_mid, col$formal, NA))
stack <- data.frame(state = c("formal", "informal", "desempleo", "pnea"),
                    h = c(205, 135, 50, 80))
stack$y1 <- base_y - cumsum(stack$h)
bar_svg <- c(
  sprintf('<rect x="%d" y="%d" width="%d" height="%d" rx="6" fill="%s"/>',
          bars$x[1:3], base_y - bars$h[1:3], bars$w[1:3], bars$h[1:3] + 6,
          bars$fill[1:3]),
  sprintf('<rect x="%d" y="%d" width="%d" height="%d" fill="%s"/>',
          bars$x[4], stack$y1, bars$w[4], stack$h, unlist(col[stack$state])),
  # thin separators between stacked segments
  sprintf('<line x1="%d" x2="%d" y1="%d" y2="%d" stroke="%s" stroke-width="5"/>',
          bars$x[4], bars$x[4] + bars$w[4], stack$y1[1:3], stack$y1[1:3], col$bg)
)

svg <- c(
  sprintf('<svg xmlns="http://www.w3.org/2000/svg" width="%d" height="%d" viewBox="0 0 %d %d">',
          W, H, W, H),
  '<title>enoeR hex logo</title>',
  # hexagon: border then fill
  sprintf('<polygon points="%s" fill="%s"/>', hex_pts(0), col$border),
  sprintf('<polygon points="%s" fill="%s"/>', hex_pts(34), col$bg),

  # drawing group, lifted to leave room for the name
  '<g transform="translate(-72,-171) scale(1.1)">',
  # ground
  sprintf('<rect x="250" y="%d" width="760" height="12" rx="6" fill="%s"/>', base_y, col$ink),

  bar_svg,

  # ---- worker (drawn back to front) ----
  # legs and boots
  sprintf('<rect x="331" y="735" width="54" height="205" rx="14" fill="%s"/>', col$pants),
  sprintf('<rect x="395" y="735" width="54" height="205" rx="14" fill="%s"/>', col$pants),
  sprintf('<rect x="318" y="918" width="78" height="44" rx="16" fill="%s"/>', col$boots),
  sprintf('<rect x="392" y="918" width="78" height="44" rx="16" fill="%s"/>', col$boots),
  # left arm hanging (sleeve + hand)
  sprintf('<line x1="318" y1="590" x2="292" y2="720" stroke="%s" stroke-width="44" stroke-linecap="round"/>', col$shirt),
  sprintf('<circle cx="290" cy="748" r="23" fill="%s"/>', col$skin),
  # right arm raised, pointing at the chart
  sprintf('<line x1="452" y1="590" x2="548" y2="500" stroke="%s" stroke-width="44" stroke-linecap="round"/>', col$shirt),
  sprintf('<circle cx="572" cy="478" r="24" fill="%s"/>', col$skin),
  sprintf('<line x1="580" y1="470" x2="612" y2="440" stroke="%s" stroke-width="16" stroke-linecap="round"/>', col$skin),
  # torso: shirt, vest, V-neck, reflective stripes, belt
  sprintf('<rect x="310" y="550" width="160" height="200" rx="34" fill="%s"/>', col$shirt),
  sprintf('<path d="M310,600 Q310,552 352,552 L372,552 L390,640 L408,552 L428,552 Q470,552 470,600 L470,716 Q470,750 436,750 L344,750 Q310,750 310,716 Z" fill="%s"/>', col$vest),
  sprintf('<rect x="310" y="668" width="160" height="20" fill="%s"/>', col$stripe),
  sprintf('<rect x="352" y="600" width="16" height="150" fill="%s"/>', col$stripe),
  sprintf('<rect x="412" y="600" width="16" height="150" fill="%s"/>', col$stripe),
  sprintf('<rect x="318" y="736" width="144" height="16" rx="6" fill="%s"/>', col$ink),
  # neck and head
  sprintf('<rect x="372" y="522" width="36" height="36" rx="8" fill="%s"/>', col$skin),
  sprintf('<circle cx="390" cy="478" r="62" fill="%s"/>', col$skin),
  # hard hat: dome, ridge, brim
  sprintf('<path d="M318,470 A72,72 0 0 1 462,470 Z" fill="%s"/>', col$helmet),
  sprintf('<rect x="380" y="398" width="20" height="72" rx="8" fill="%s"/>', col$helmet_dk),
  sprintf('<rect x="298" y="458" width="184" height="26" rx="13" fill="%s"/>', col$helmet_dk),
  '</g>',

  # ---- package name ----
  sprintf(paste0('<text x="600" y="1112" text-anchor="middle" ',
                 'font-family="Segoe UI, Arial, Helvetica, sans-serif" ',
                 'font-weight="700" font-size="190" fill="%s">enoeR</text>'), col$ink),
  '</svg>'
)

svg_file <- file.path(out_dir, "logo.svg")
writeLines(svg, svg_file, useBytes = TRUE)

# image_read() uses ImageMagick's built-in librsvg delegate (the R package
# 'rsvg', needed by image_read_svg(), is not required). density 96 = 1 px/unit.
img <- magick::image_read(svg_file, density = 96)
# ImageMagick's delegate paints a white page behind the SVG, so the outside of
# the hexagon is made transparent with an anti-aliased mask of the same hexagon.
mask_svg <- tempfile(fileext = ".svg")
writeLines(c(
  sprintf('<svg xmlns="http://www.w3.org/2000/svg" width="%d" height="%d" viewBox="0 0 %d %d">',
          W, H, W, H),
  sprintf('<rect width="%d" height="%d" fill="black"/>', W, H),
  sprintf('<polygon points="%s" fill="white"/>', hex_pts(0)),
  '</svg>'), mask_svg)
mask <- magick::image_read(mask_svg, density = 96)
mask <- magick::image_convert(mask, type = "grayscale", matte = FALSE)
img  <- magick::image_composite(img, mask, operator = "CopyOpacity")
stopifnot(as.integer(magick::image_data(img, "rgba")[4, 1, 1]) == 0L)   # corner transparent
magick::image_write(img, file.path(out_dir, "logo.png"), format = "png")

# Small preview (README height: 139 px) to check legibility; not shipped.
prev <- magick::image_scale(img, "x139")
prev_dir <- Sys.getenv("ENOER_PREVIEW_DIR", tempdir())
magick::image_write(prev, file.path(prev_dir, "logo_139.png"), format = "png")
message("Wrote ", svg_file, " and ", file.path(out_dir, "logo.png"),
        " (", paste(dim(magick::image_data(img))[2:3], collapse = " x "), " px)")
message("139 px preview: ", file.path(prev_dir, "logo_139.png"))
