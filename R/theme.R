#' Colorblind-safe named colors for NFHS-5 plots
#'
#' A named character vector from the Wong (2011) colorblind-safe palette.
#' The names are the demographic groups and socioeconomic categories that
#' occur most frequently in NFHS-5 analyses.
#'
#' Use with `ggplot2::scale_colour_manual(values = nfhs5_colours[...])` or
#' `ggplot2::scale_fill_manual(values = nfhs5_colours[...])`.
#'
#' @format A named character vector.
#' @return A named character vector of hex color codes.
#' @seealso [nfhs5_palettes], [scale_fill_nfhs5()], [scale_colour_nfhs5()]
#' @export
#'
#' @examples
#' nfhs5_colours["Urban"]
#' nfhs5_colours[c("Poorest", "Richest")]
nfhs5_colours <- c(
  Children = "#0072B2",
  Mothers = "#D55E00",
  Fathers = "#009E73",
  Male = "#0072B2",
  Female = "#D55E00",
  Urban = "#0072B2",
  Rural = "#009E73",
  `not anemic` = "#6BAED6",
  mild = "#FDAE6B",
  moderate = "#E6550D",
  severe = "#A63603",
  Poorest = "#1A9850",
  Poorer = "#91CF60",
  Middle = "#FEE08B",
  Richer = "#FC8D59",
  Richest = "#D73027"
)


#' Curated palettes for NFHS-5 visualizations
#'
#' A named list of character vectors. Each vector is a color ramp.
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
#' | Name | Colors | Best for |
#' |------|---------|----------|
#' | `diverging` | Blue-white-red (RdBu) | Generic change-from-baseline |
#' | `diverging_spectral` | Red-yellow-green-blue (Spectral) | Multi-class divergence |
#' | `diverging_rdylbu` | Red-yellow-blue | Temperature / index maps |
#' | `diverging_piyg` | Pink-white-green | Binary contrast |
#' | `diverging_prgn` | Purple-white-green | Binary contrast (alt) |
#' | `diverging_brbg` | Brown-white-teal | Land-use / environment |
#'
#' Give a name to [scale_fill_nfhs5_c()] or [scale_colour_nfhs5_c()].
#' These functions also accept a character vector of hex colors.
#'
#' @format A named list of character vectors.
#' @return A named list of character vectors of hex color codes.
#' @seealso [nfhs5_colours], [scale_fill_nfhs5()], [scale_fill_nfhs5_c()]
#' @export
#'
#' @examples
#' nfhs5_palettes$qualitative
#' nfhs5_palettes$diverging_spectral
nfhs5_palettes <- list(
  qualitative = c(
    "#E69F00", "#56B4E9", "#009E73", "#F0E442",
    "#0072B2", "#D55E00", "#CC79A7", "#000000"
  ),
  sequential_blue = c("#EFF3FF", "#BDD7E7", "#6BAED6", "#3182BD", "#08519C"),
  sequential_warm = c("#FFFFB2", "#FECC5C", "#FD8D3C", "#F03B20", "#BD0026"),
  sequential_green = c("#EDF8E9", "#BAE4B3", "#74C476", "#31A354", "#006D2C"),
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
        "!" = "{.arg palette} must be a name in {.fn nfhs5_palettes} or a character vector of colors.",
        "i" = "Available names: {.val {names(nfhs5_palettes)}}"
      )
    )
  }
}


#' Discrete fill scale with the NFHS-5 qualitative palette
#'
#' Applies the Okabe-Ito colorblind-safe palette to discrete fill aesthetics.
#' `palette` can be a name in [nfhs5_palettes] or a raw character vector of
#' hex colors.
#'
#' @param palette Name from [nfhs5_palettes] or a character vector of colors.
#'   Default `"qualitative"`.
#' @param ... Goes to [ggplot2::scale_fill_manual()].
#' @return A ggplot2 scale.
#' @export
#' @seealso [scale_colour_nfhs5()], [scale_fill_nfhs5_c()], [nfhs5_palettes]
#'
#' @examples
#' library(ggplot2)
#' df <- data.frame(x = c("a", "b", "c"), y = c(3, 5, 2), group = c("a", "b", "c"))
#' ggplot(df, aes(x, y, fill = group)) +
#'   geom_col() +
#'   scale_fill_nfhs5()
scale_fill_nfhs5 <- function(palette = "qualitative", ...) {
  ggplot2::scale_fill_manual(values = .nfhs5_pal(palette), ...)
}


#' Discrete color scale with the NFHS-5 qualitative palette
#'
#' @inheritParams scale_fill_nfhs5
#' @return A ggplot2 scale.
#' @export
#'
#' @examples
#' library(ggplot2)
#' df <- data.frame(x = 1:6, y = c(2, 4, 3, 5, 4, 6), group = rep(c("a", "b"), 3))
#' ggplot(df, aes(x, y, colour = group)) +
#'   geom_point() +
#'   scale_colour_nfhs5()
scale_colour_nfhs5 <- function(palette = "qualitative", ...) {
  ggplot2::scale_colour_manual(values = .nfhs5_pal(palette), ...)
}


#' Continuous fill scale with an NFHS-5 sequential or diverging palette
#'
#' Calls [ggplot2::scale_fill_gradientn()]. Use it for choropleth maps and heatmaps.
#'
#' `palette` accepts a name from [nfhs5_palettes] or a character vector of
#' hex colors.
#'
#' @param palette Name from [nfhs5_palettes] or a character vector of colors.
#'   Default `"sequential_blue"`. Diverging options: `"diverging"`,
#'   `"diverging_spectral"`, `"diverging_rdylbu"`, `"diverging_piyg"`,
#'   `"diverging_prgn"`, `"diverging_brbg"`.
#' @param ... Goes to [ggplot2::scale_fill_gradientn()].
#' @return A ggplot2 scale.
#' @export
#' @seealso [scale_fill_nfhs5()], [scale_colour_nfhs5_c()], [nfhs5_palettes]
#'
#' @examples
#' library(ggplot2)
#' grid <- expand.grid(x = 1:5, y = 1:5)
#' grid$value <- grid$x * grid$y
#' ggplot(grid, aes(x, y, fill = value)) +
#'   geom_tile() +
#'   scale_fill_nfhs5_c("sequential_warm")
#'
#' scale_fill_nfhs5_c(c("#ffffff", "#08519C"))
scale_fill_nfhs5_c <- function(palette = "sequential_blue", ...) {
  ggplot2::scale_fill_gradientn(colours = .nfhs5_pal(palette), ...)
}


#' Continuous color scale with an NFHS-5 sequential or diverging palette
#'
#' @inheritParams scale_fill_nfhs5_c
#' @return A ggplot2 scale.
#' @export
#'
#' @examples
#' library(ggplot2)
#' df <- data.frame(x = 1:10, y = (1:10)^2, value = -4:5)
#' ggplot(df, aes(x, y, colour = value)) +
#'   geom_point() +
#'   scale_colour_nfhs5_c("diverging_spectral")
scale_colour_nfhs5_c <- function(palette = "sequential_blue", ...) {
  ggplot2::scale_colour_gradientn(colours = .nfhs5_pal(palette), ...)
}


#' Diverging fill scale centered at a midpoint
#'
#' Calls [ggplot2::scale_fill_gradient2()] with the three anchor colors from
#' `nfhs5_palettes$diverging` (blue-white-red). Use it for choropleth maps
#' when the center of the color ramp must be at a specific data value, for
#' example the national mean. The `midpoint` argument sets this value.
#' [scale_fill_nfhs5_c()] does not have this argument.
#'
#' @param midpoint Data value for the middle color (`"#F7F7F7"`). Default
#'   `0`.
#' @param ... Goes to [ggplot2::scale_fill_gradient2()].
#'
#' @return A ggplot2 scale.
#' @export
#' @seealso [scale_fill_nfhs5_c()], [nfhs5_palettes]
#'
#' @examples
#' library(ggplot2)
#' df <- data.frame(state = LETTERS[1:6], prevalence = c(31, 42, 38, 55, 27, 46))
#' ggplot(df, aes(state, prevalence, fill = prevalence)) +
#'   geom_col() +
#'   scale_fill_nfhs5_diverging(midpoint = mean(df$prevalence), name = "% prevalence")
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
#' Short form of `scale_x_continuous(labels = scales::label_number(suffix =
#' "%"))`. Use it when an x axis shows percentages (0-100 scale, not 0-1).
#'
#' @param ... Goes to [ggplot2::scale_x_continuous()].
#' @return A ggplot2 scale.
#' @export
#' @seealso [scale_y_percent()]
#'
#' @examples
#' library(ggplot2)
#' df <- data.frame(rice_pct = c(20, 45, 70), diabetes_prev = c(8, 11, 15))
#' ggplot(df, aes(rice_pct, diabetes_prev)) +
#'   geom_point() +
#'   scale_x_percent() +
#'   scale_y_percent()
scale_x_percent <- function(...) {
  ggplot2::scale_x_continuous(labels = scales::label_number(suffix = "%"), ...)
}


#' Percentage-formatted y axis
#'
#' Short form of `scale_y_continuous(labels = scales::label_number(suffix =
#' "%"))`. Use it when a y axis shows percentages (0-100 scale, not 0-1).
#'
#' @param ... Goes to [ggplot2::scale_y_continuous()].
#' @return A ggplot2 scale.
#' @export
#' @seealso [scale_x_percent()]
#'
#' @examples
#' library(ggplot2)
#' df <- data.frame(rice_pct = c(20, 45, 70), diabetes_prev = c(8, 11, 15))
#' ggplot(df, aes(rice_pct, diabetes_prev)) +
#'   geom_point() +
#'   scale_y_percent()
scale_y_percent <- function(...) {
  ggplot2::scale_y_continuous(labels = scales::label_number(suffix = "%"), ...)
}


#' ggplot2 theme for NFHS-5 plots
#'
#' Based on [ggplot2::theme_minimal()]. It has left-aligned bold titles, muted
#' subtitles and captions, light major gridlines and no minor gridlines.
#'
#' @param base_size Base font size in points. Default `12`.
#' @param base_family Base font family. Default `""`, the default of the graphics device.
#'
#' @return A [ggplot2::theme] object.
#' @export
#'
#' @examples
#' library(ggplot2)
#' ggplot(mtcars, aes(wt, mpg)) +
#'   geom_point() +
#'   labs(title = "Example") +
#'   theme_nfhs5()
theme_nfhs5 <- function(base_size = 12, base_family = "") {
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
      panel.grid.major = ggplot2::element_line(colour = "#e8e8e8", linewidth = 0.4, inherit.blank = TRUE),
      panel.grid.minor = ggplot2::element_blank(),
      legend.position = "top",
      legend.title = ggplot2::element_blank(),
      legend.key.width = ggplot2::unit(1.6, "lines"),
      legend.text = ggplot2::element_text(size = ggplot2::rel(0.88)),
      strip.text = ggplot2::element_text(face = "bold", size = ggplot2::rel(0.9)),
      plot.margin = ggplot2::margin(12, 14, 10, 10)
    )
}


#' ggplot2 theme for NFHS-5 choropleth maps
#'
#' [theme_nfhs5()] without axis text, axis titles or gridlines. On `geom_sf()`
#' maps, the axis scale has no use.
#'
#' @param base_size Base font size in points. Default `12`.
#' @param base_family Base font family. Default `""`, the default of the graphics device.
#' @param legend_position Goes to `theme(legend.position = ...)`. Default
#'   `"top"`.
#'
#' @return A [ggplot2::theme] object.
#' @export
#'
#' @examples
#' library(ggplot2)
#' grid <- expand.grid(x = 1:5, y = 1:5)
#' grid$value <- grid$x + grid$y
#' ggplot(grid, aes(x, y, fill = value)) +
#'   geom_tile() +
#'   scale_fill_nfhs5_c("sequential_warm") +
#'   theme_nfhs5_map()
theme_nfhs5_map <- function(base_size = 12, base_family = "", legend_position = "top") {
  theme_nfhs5(base_size = base_size, base_family = base_family) %+replace%
    ggplot2::theme(
      axis.text        = ggplot2::element_blank(),
      axis.title       = ggplot2::element_blank(),
      panel.grid       = ggplot2::element_blank(),
      legend.position  = legend_position
    )
}
