# -----------------------------------------------------------------------------
# Colours
# -----------------------------------------------------------------------------

#' Colorblind-safe named colours for NFHS-5 plots
#'
#' A named character vector drawn from the Wong (2011) colorblind-safe palette.
#' Names cover the demographic groups and socioeconomic categories that appear
#' most often in NFHS-5 analyses.
#'
#' Use with `ggplot2::scale_colour_manual(values = nfhs5_colours[...])` or
#' `ggplot2::scale_fill_manual(values = nfhs5_colours[...])`.
#'
#' @format A named character vector.
#' @return A named character vector of hex colour codes.
#' @seealso [nfhs5_palettes], [scale_fill_nfhs5()], [scale_colour_nfhs5()]
#' @export
#'
#' @examples
#' nfhs5_colours["Urban"]
#' nfhs5_colours[c("Poorest", "Richest")]
nfhs5_colours <- c(
  # Demographic groups
  Children = "#0072B2",
  Mothers = "#D55E00",
  Fathers = "#009E73",
  Male = "#0072B2",
  Female = "#D55E00",
  Urban = "#0072B2",
  Rural = "#009E73",
  # Anemia severity (light orange -> deep red)
  `not anemic` = "#6BAED6",
  mild = "#FDAE6B",
  moderate = "#E6550D",
  severe = "#A63603",
  # Wealth quintiles (green -> blue spectrum)
  Poorest = "#1A9850",
  Poorer = "#91CF60",
  Middle = "#FEE08B",
  Richer = "#FC8D59",
  Richest = "#D73027"
)


# -----------------------------------------------------------------------------
# Palettes
# -----------------------------------------------------------------------------

#' Curated palettes for NFHS-5 visualisations
#'
#' A named list of character vectors, each a ready-to-use colour ramp.
#'
#' **Sequential**
#'
#' | Name | Stops | Use |
#' |------|-------|-----|
#' | `qualitative` | 8 (Okabe-Ito) | Unordered categories (state, district, religion) |
#' | `sequential_blue` | 5 | Continuous variables on a white background |
#' | `sequential_warm` | 5 | Prevalence / risk maps |
#' | `sequential_green` | 5 | Positive outcomes (coverage, access) |
#'
#' **Diverging** (all 7-stop ColorBrewer ramps, light midpoint)
#'
#' | Name | Colours | Best for |
#' |------|---------|----------|
#' | `diverging` | Blue-white-red (RdBu) | Generic change-from-baseline |
#' | `diverging_spectral` | Red-yellow-green-blue (Spectral) | Multi-class divergence |
#' | `diverging_rdylbu` | Red-yellow-blue | Temperature / index maps |
#' | `diverging_piyg` | Pink-white-green | Binary contrast |
#' | `diverging_prgn` | Purple-white-green | Binary contrast (alt) |
#' | `diverging_brbg` | Brown-white-teal | Land-use / environment |
#'
#' Pass any name to [scale_fill_nfhs5_c()] or [scale_colour_nfhs5_c()],
#' or a raw character vector of hex colours.
#'
#' @format A named list of character vectors.
#' @return A named list of character vectors of hex colour codes.
#' @seealso [nfhs5_colours], [scale_fill_nfhs5()], [scale_fill_nfhs5_c()]
#' @export
#'
#' @examples
#' nfhs5_palettes$qualitative
#' nfhs5_palettes$diverging_spectral
nfhs5_palettes <- list(
  # Okabe-Ito 8-colour palette (colorblind-safe)
  qualitative = c(
    "#E69F00", "#56B4E9", "#009E73", "#F0E442",
    "#0072B2", "#D55E00", "#CC79A7", "#000000"
  ),
  # Sequential: light -> dark
  sequential_blue = c("#EFF3FF", "#BDD7E7", "#6BAED6", "#3182BD", "#08519C"),
  sequential_warm = c("#FFFFB2", "#FECC5C", "#FD8D3C", "#F03B20", "#BD0026"),
  sequential_green = c("#EDF8E9", "#BAE4B3", "#74C476", "#31A354", "#006D2C"),
  # Diverging (7-stop ColorBrewer ramps)
  diverging = c(
    "#2166AC", "#4393C3", "#92C5DE", "#F7F7F7",
    "#F4A582", "#D6604D", "#B2182B"
  ),
  diverging_spectral = c(
    "#D53E4F", "#F46D43", "#FDAE61", "#FFFFBF",
    "#E6F598", "#ABDDA4", "#3288BD"
  ),
  diverging_rdylbu = c(
    "#D73027", "#F46D43", "#FDAE61", "#FFFFBF",
    "#ABD9E9", "#74ADD1", "#4575B4"
  ),
  diverging_piyg = c(
    "#C51B7D", "#DE77AE", "#F1B6DA", "#F7F7F7",
    "#B8E186", "#7FBC41", "#4D9221"
  ),
  diverging_prgn = c(
    "#762A83", "#9970AB", "#C2A5CF", "#F7F7F7",
    "#ACD39E", "#5AAE61", "#1B7837"
  ),
  diverging_brbg = c(
    "#8C510A", "#BF812D", "#DFC27D", "#F5F5F5",
    "#80CDC1", "#35978F", "#01665E"
  )
)


.nfhs5_pal <- function(palette) {
  if (is.character(palette) && length(palette) == 1L && palette %in% names(nfhs5_palettes)) {
    nfhs5_palettes[[palette]]
  } else if (is.character(palette) && length(palette) > 1L) {
    palette
  } else {
    cli::cli_abort(
      c(
        "!" = "{.arg palette} must be a name in {.fn nfhs5_palettes} or a character vector of colours.",
        "i" = "Available names: {.val {names(nfhs5_palettes)}}"
      )
    )
  }
}


#' Discrete fill scale using the NFHS-5 qualitative palette
#'
#' Applies the Okabe-Ito colorblind-safe palette to discrete fill aesthetics.
#' `palette` may be any name in [nfhs5_palettes] or a raw character vector of
#' hex colours.
#'
#' @param palette Name from [nfhs5_palettes] or a character vector of colours.
#'   Default `"qualitative"`.
#' @param ... Passed to [ggplot2::scale_fill_manual()].
#' @return A ggplot2 scale.
#' @export
#' @seealso [scale_colour_nfhs5()], [scale_fill_nfhs5_c()], [nfhs5_palettes]
#'
#' @examples
#' \dontrun{
#' ggplot(df, aes(x, y, fill = group)) +
#'   geom_col() +
#'   scale_fill_nfhs5()
#' }
scale_fill_nfhs5 <- function(palette = "qualitative", ...) {
  ggplot2::scale_fill_manual(values = .nfhs5_pal(palette), ...)
}


#' Discrete colour scale using the NFHS-5 qualitative palette
#'
#' @inheritParams scale_fill_nfhs5
#' @return A ggplot2 scale.
#' @export
#'
#' @examples
#' \dontrun{
#' ggplot(df, aes(x, y, colour = group)) +
#'   geom_point() +
#'   scale_colour_nfhs5()
#' }
scale_colour_nfhs5 <- function(palette = "qualitative", ...) {
  ggplot2::scale_colour_manual(values = .nfhs5_pal(palette), ...)
}


#' Continuous fill scale using an NFHS-5 sequential or diverging palette
#'
#' Wraps [ggplot2::scale_fill_gradientn()]. For choropleth maps and heatmaps.
#'
#' `palette` takes any name from [nfhs5_palettes] or a character vector of
#' hex colours.
#'
#' @param palette Name from [nfhs5_palettes] or a character vector of colours.
#'   Default `"sequential_blue"`. Diverging options: `"diverging"`,
#'   `"diverging_spectral"`, `"diverging_rdylbu"`, `"diverging_piyg"`,
#'   `"diverging_prgn"`, `"diverging_brbg"`.
#' @param ... Passed to [ggplot2::scale_fill_gradientn()].
#' @return A ggplot2 scale.
#' @export
#' @seealso [scale_fill_nfhs5()], [scale_colour_nfhs5_c()], [nfhs5_palettes]
#'
#' @examples
#' \dontrun{
#' ggplot(map_sf, aes(fill = pct_anemic)) +
#'   geom_sf() +
#'   scale_fill_nfhs5_c("sequential_warm")
#'
#' ggplot(map_sf, aes(fill = change)) +
#'   geom_sf() +
#'   scale_fill_nfhs5_c("diverging_spectral", midpoint = 0)
#'
#' scale_fill_nfhs5_c(c("#ffffff", "#08519C"))
#' }
scale_fill_nfhs5_c <- function(palette = "sequential_blue", ...) {
  ggplot2::scale_fill_gradientn(colours = .nfhs5_pal(palette), ...)
}


#' Continuous colour scale using an NFHS-5 sequential or diverging palette
#'
#' @inheritParams scale_fill_nfhs5_c
#' @return A ggplot2 scale.
#' @export
#'
#' @examples
#' \dontrun{
#' ggplot(df, aes(x, y, colour = value)) +
#'   geom_point() +
#'   scale_colour_nfhs5_c("diverging_spectral")
#' }
scale_colour_nfhs5_c <- function(palette = "sequential_blue", ...) {
  ggplot2::scale_colour_gradientn(colours = .nfhs5_pal(palette), ...)
}


#' Diverging fill scale centered at a midpoint
#'
#' Wraps [ggplot2::scale_fill_gradient2()] using the three anchor colours from
#' `nfhs5_palettes$diverging` (blue-white-red). Use for choropleth maps where
#' the colour ramp should be centred at a specific data value, such as the
#' national mean.
#'
#' Unlike [scale_fill_nfhs5_c()], which wraps `scale_fill_gradientn()`, this
#' function supports a `midpoint` argument that pins the neutral colour to a
#' specific data value.
#'
#' @param midpoint Data value mapped to the mid colour (`"#F7F7F7"`). Default
#'   `0`.
#' @param ... Passed to [ggplot2::scale_fill_gradient2()].
#'
#' @return A ggplot2 scale.
#' @export
#' @seealso [scale_fill_nfhs5_c()], [nfhs5_palettes]
#'
#' @examples
#' \dontrun{
#' national_mean <- mean(state_df$prevalence)
#'
#' ggplot(map_sf, aes(fill = prevalence)) +
#'   geom_sf(colour = "white", linewidth = 0.25) +
#'   scale_fill_nfhs5_diverging(
#'     midpoint = national_mean,
#'     name     = "% prevalence",
#'     na.value = "grey85",
#'     labels   = scales::label_number(suffix = "%")
#'   )
#' }
scale_fill_nfhs5_diverging <- function(midpoint = 0, ...) {
  pal <- nfhs5_palettes$diverging
  ggplot2::scale_fill_gradient2(
    low      = pal[[1L]],
    mid      = pal[[4L]],
    high     = pal[[7L]],
    midpoint = midpoint,
    ...
  )
}


#' Percentage-formatted x axis
#'
#' Shorthand for `scale_x_continuous(labels = scales::label_number(suffix =
#' "%"))`. Use wherever an x axis shows percentages (0-100 scale, not 0-1).
#'
#' @param ... Passed to [ggplot2::scale_x_continuous()].
#' @return A ggplot2 scale.
#' @export
#' @seealso [scale_y_percent()]
#'
#' @examples
#' \dontrun{
#' ggplot(df, aes(rice_pct, diabetes_prev)) +
#'   geom_point() +
#'   scale_x_percent() +
#'   scale_y_percent()
#' }
scale_x_percent <- function(...) {
  ggplot2::scale_x_continuous(labels = scales::label_number(suffix = "%"), ...)
}


#' Percentage-formatted y axis
#'
#' Shorthand for `scale_y_continuous(labels = scales::label_number(suffix =
#' "%"))`. Use wherever a y axis shows percentages (0-100 scale, not 0-1).
#'
#' @param ... Passed to [ggplot2::scale_y_continuous()].
#' @return A ggplot2 scale.
#' @export
#' @seealso [scale_x_percent()]
#'
#' @examples
#' \dontrun{
#' ggplot(df, aes(rice_pct, diabetes_prev)) +
#'   geom_point() +
#'   scale_x_percent() +
#'   scale_y_percent()
#' }
scale_y_percent <- function(...) {
  ggplot2::scale_y_continuous(labels = scales::label_number(suffix = "%"), ...)
}


# -----------------------------------------------------------------------------
# Theme
# -----------------------------------------------------------------------------

#' ggplot2 theme for NFHS-5 plots
#'
#' Built on [ggplot2::theme_minimal()]. Left-aligned bold titles, muted
#' subtitles and captions, light major gridlines, no minor grid.
#'
#' @param base_size Base font size in points. Default `12`.
#' @param base_family Base font family. Default `"Arial"`.
#'
#' @return A [ggplot2::theme] object.
#' @export
#'
#' @examples
#' \dontrun{
#' library(ggplot2)
#' ggplot(mtcars, aes(wt, mpg)) +
#'   geom_point() +
#'   labs(title = "Example") +
#'   theme_nfhs5()
#' }
theme_nfhs5 <- function(base_size = 12, base_family = "Arial") {
  ggplot2::theme_minimal(base_size = base_size, base_family = base_family) %+replace%
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        face = "bold", size = ggplot2::rel(1.1),
        hjust = 0, margin = ggplot2::margin(b = 6)
      ),
      plot.subtitle = ggplot2::element_text(
        size = ggplot2::rel(0.9), colour = "#555555",
        hjust = 0, margin = ggplot2::margin(b = 10)
      ),
      plot.caption = ggplot2::element_text(
        size = ggplot2::rel(0.75), colour = "#888888",
        hjust = 1, margin = ggplot2::margin(t = 8)
      ),
      axis.title = ggplot2::element_text(
        size = ggplot2::rel(0.9), colour = "#333333"
      ),
      axis.text = ggplot2::element_text(
        size = ggplot2::rel(0.85), colour = "#444444"
      ),
      panel.grid.major = ggplot2::element_line(colour = "#e8e8e8", linewidth = 0.4),
      panel.grid.minor = ggplot2::element_blank(),
      legend.position = "top",
      legend.title = ggplot2::element_blank(),
      legend.key.width = ggplot2::unit(1.6, "lines"),
      legend.text = ggplot2::element_text(size = ggplot2::rel(0.88)),
      strip.text = ggplot2::element_text(face = "bold", size = ggplot2::rel(0.9)),
      plot.margin = ggplot2::margin(12, 14, 10, 10)
    )
}
