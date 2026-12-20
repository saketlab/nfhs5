#!/usr/bin/env Rscript
# Hex sticker and favicons for nfhs1 to nfhs5.
# The same file is in data-raw/ of each package. Edit one, then copy it to all five.
# The package name comes from DESCRIPTION. logo_old.R is the previous design.
#
# One idea: the health of a household. A mother, a child and a health cross in a house.
# Flat fills only: no gradients, shadows, bevels or outlines.
#
# Usage, from the package root: Rscript data-raw/logo.R
# Writes man/figures/logo.{svg,png}, pkgdown/assets/logo.png and pkgdown/favicon/.
library(ggplot2)
library(hexSticker)

pkg <- read.dcf("DESCRIPTION", fields = "Package")[[1]]
stopifnot(grepl("^nfhs[0-9]+$", pkg))
fig <- "man/figures"
fav <- "pkgdown/favicon"
for (d in c(fig, fav, "pkgdown/assets")) dir.create(d, recursive = TRUE, showWarnings = FALSE)

# Contrast of the field is almost equal on white (4.5:1) and on a dark page (4.2:1).
blue <- "#1476DC" # field, cross
deep <- "#0B4FA8" # border
cream <- "#FFF6E5" # house, name
marigold <- "#F5A623" # mother, child

sysfonts::font_add_google("Albert Sans", "albert", regular.wt = 600, bold.wt = 700)
showtext::showtext_auto()

# A polygon with circular corners of radius r, so corners do not depend on line width.
rounded <- function(x, y, r) {
  p <- sf::st_polygon(list(cbind(c(x, x[1]), c(y, y[1]))))
  p <- sf::st_buffer(sf::st_buffer(p, -r, nQuadSegs = 60), r, nQuadSegs = 60)
  stats::setNames(as.data.frame(sf::st_coordinates(p)[, 1:2]), c("x", "y"))
}

# A person: a round head over a domed body that stands on the floor (y = 0).
head_of <- function(cx, r, top) {
  t <- seq(0, 2 * pi, length.out = 240)
  data.frame(x = cx + r * cos(t), y = top - r + r * sin(t))
}
body_of <- function(cx, w, h) {
  t <- seq(0, pi, length.out = 180)
  data.frame(x = c(cx + w / 2, cx + w / 2 * cos(t), cx - w / 2), y = c(0, h - w / 2 + w / 2 * sin(t), 0))
}

house <- rounded(x = c(-3.3, 3.3, 3.3, 0, -3.3), y = c(0, 0, 3.7, 6.5, 3.7), r = 0.4)
# The pair is centred on the house axis; every gap (head to body, mother to child) is 0.3.
mother <- list(head_of(-0.9, 0.74, 4.5), body_of(-0.9, 2.3, 2.72))
child <- list(head_of(1.3, 0.52, 2.84), body_of(1.3, 1.5, 1.5))
# The cross is above the child. It is not red, because the red cross is a protected emblem.
cross <- rounded(
  x = 1.3 + c(-.21, .21, .21, .62, .62, .21, .21, -.21, -.21, -.62, -.62, -.21),
  y = 3.95 + c(.62, .62, .21, .21, -.21, -.21, -.62, -.62, -.21, -.21, .21, .21), r = 0.07
)
fill_with <- function(shapes, fill) lapply(shapes, function(d) geom_polygon(data = d, aes(x, y), fill = fill))

mark <- ggplot() +
  fill_with(list(house), cream) +
  fill_with(c(mother, child), marigold) +
  fill_with(list(cross), blue) +
  theme_void() +
  theme_transparent()

hex_svg <- function(file, name, ...) {
  sticker(
    mark + coord_fixed(xlim = c(-3.5, 3.5), ylim = c(-0.1, 6.6), expand = FALSE),
    package = name, p_family = "albert", p_fontface = "bold", p_color = cream,
    h_fill = blue, h_color = deep, h_size = 2.2, filename = file, ...
  )
}

# Remove the background: crop the SVG to the hex, w x h units. hexSticker draws the hex
# slightly squat, thus the crop is stretched to a regular hexagon. `pad` centres it in a square.
crop_svg <- function(file, w, h, pad = 0) {
  svg <- paste(readLines(file, warn = FALSE), collapse = "\n")
  box <- as.numeric(strsplit(sub("(?s).*?viewBox='([^']+)'.*", "\\1", svg, perl = TRUE), " ")[[1]])
  px <- 4000
  alpha <- magick::image_data(magick::image_read(rsvg::rsvg_png(charToRaw(svg), width = px)), "rgba")[4, , ] > as.raw(127)
  x <- range(which(rowSums(alpha) > 0)) + c(-1, 0)
  y <- range(which(colSums(alpha) > 0)) + c(-1, 0)
  u <- box[3] / px
  inner <- sub(
    "<svg [^>]*>",
    sprintf(
      "<svg xmlns='http://www.w3.org/2000/svg' xmlns:xlink='http://www.w3.org/1999/xlink' class='svglite' x='%g' width='%g' height='%g' viewBox='%.4f %.4f %.4f %.4f' preserveAspectRatio='none'>",
      pad, w, h, x[1] * u, y[1] * u, diff(x) * u, diff(y) * u
    ),
    sub("^<\\?xml[^>]*>\\s*", "", svg)
  )
  total <- w + 2 * pad
  writeLines(sprintf(
    "<svg xmlns='http://www.w3.org/2000/svg' width='%g' height='%g' viewBox='0 0 %g %g'>\n%s\n</svg>",
    total, h, total, h, inner
  ), file)
}

# Logo
logo <- file.path(fig, "logo.svg")
# The name has the same size in the logos of all the packages. Keep 4 in each script.
hex_svg(logo, pkg, p_size = 4, p_y = 0.52, s_x = 1, s_y = 1.18, s_width = 1.05, s_height = 1.0)
crop_svg(logo, 1040, 1200)
# The round number has the colour of the figures. Each character is one path; the number is the last.
svg <- readLines(logo)
glyphs <- grep("^<path d=", svg)
stopifnot(length(glyphs) == nchar(pkg), grepl(cream, svg[max(glyphs)], fixed = TRUE))
svg[max(glyphs)] <- sub(cream, marigold, svg[max(glyphs)], fixed = TRUE)
writeLines(svg, logo)
rsvg::rsvg_png(logo, file.path(fig, "logo.png"), width = 1040, height = 1200)
file.copy(file.path(fig, "logo.png"), "pkgdown/assets/logo.png", overwrite = TRUE)

# Browser tab: the hex and the house. The name is not legible at this size.
icon <- file.path(fav, "favicon.svg")
hex_svg(icon, "", p_size = 1, s_x = 1, s_y = 1.04, s_width = 1.35, s_height = 1.3)
crop_svg(icon, 1040, 1200, pad = 80)
rsvg::rsvg_png(icon, file.path(fav, "favicon-96x96.png"), width = 96, height = 96)
ico <- lapply(c(16, 32, 48), function(px) magick::image_read(rsvg::rsvg_png(icon, width = px, height = px)))
magick::image_write(do.call(c, ico), file.path(fav, "favicon.ico"), format = "ico")

# Home screen: an opaque square, because the system cuts the corners.
# The house stays in the central safe circle (80% of the width).
home <- mark +
  coord_fixed(xlim = c(-6, 6), ylim = c(-2.75, 9.25), expand = FALSE) +
  theme(plot.background = element_rect(fill = blue, colour = NA), plot.margin = margin(0, 0, 0, 0))
home_icons <- c("apple-touch-icon" = 180, "web-app-manifest-192x192" = 192, "web-app-manifest-512x512" = 512)
for (n in names(home_icons)) {
  ggsave(file.path(fav, paste0(n, ".png")), home,
    width = home_icons[[n]], height = home_icons[[n]],
    units = "px", dpi = 72, bg = blue, device = ragg::agg_png
  )
}
manifest <- file.path(fav, "site.webmanifest")
writeLines(gsub('(_color": ")#[0-9A-Fa-f]{6}', paste0("\\1", blue), readLines(manifest)), manifest)
