#' Ranked horizontal bar chart, one bar for each category
#'
#' Shows horizontal bars, sorted by value. If `df` has
#' `<value>_low`/`<value>_high` columns (as from [nfhs5_svyby()]) and
#' `text = FALSE`, the chart shows 95% error bars.
#'
#' @param df Data frame, usually the output of [nfhs5_svyby()], decoded with
#'   [nfhs5_decode()].
#' @param value Column to plot (bare name).
#' @param category Column with the name of each bar. Default `v024_label`.
#' @param fill Bar color. Default `nfhs5_colours[["Urban"]]`.
#' @param text If `TRUE`, show the value of each bar as `"12%"`, with no
#'   error bars. Default `FALSE`.
#' @return A ggplot object.
#' @export
#'
#' @examples
#' df <- data.frame(state = c("A", "B", "C", "D"), pct = c(52, 61, 47, 58))
#' df$pct_low <- df$pct - 3
#' df$pct_high <- df$pct + 3
#' nfhs5_plot_ranked_bar(df, pct, category = state) + scale_y_percent()
nfhs5_plot_ranked_bar <- function(df, value, category = v024_label,
                                  fill = nfhs5_colours[["Urban"]], text = FALSE) {
  v <- rlang::as_name(rlang::enquo(value))
  low <- paste0(v, "_low")
  high <- paste0(v, "_high")

  p <- ggplot2::ggplot(df, ggplot2::aes(x = stats::reorder({{ category }}, {{ value }}), y = {{ value }})) +
    ggplot2::geom_col(fill = fill, width = 0.7)
  if (text) {
    p <- p + ggplot2::geom_text(ggplot2::aes(label = sprintf("%.0f%%", {{ value }})), hjust = -0.15, size = 2.8)
  } else if (all(c(low, high) %in% names(df))) {
    p <- p + ggplot2::geom_errorbar(
      ggplot2::aes(ymin = .data[[low]], ymax = .data[[high]]),
      width = 0.4, linewidth = 0.5
    )
  }
  p + ggplot2::coord_flip() + ggplot2::labs(x = NULL) + theme_nfhs5(base_size = 10)
}


#' State or district choropleth
#'
#' Attaches geometry with [nfhs5_attach_geometry()] and draws a filled map
#' with [scale_fill_nfhs5_c()] and [theme_nfhs5_map()]. District maps also
#' show white state outlines.
#'
#' @param df Data frame with `v024` (state) or `sdist` (district).
#' @param value Column for the fill (bare name).
#' @param level `"state"` or `"district"`.
#' @param palette Goes to [scale_fill_nfhs5_c()]. Default `"sequential_warm"`.
#' @param name Legend title.
#' @param facet Optional column (bare name) for small multiples. `df` then has
#'   one row for each area and value of `facet`. Each panel shows all the
#'   areas, and areas with no data are gray. All panels use one fill scale.
#' @param ... More arguments for [scale_fill_nfhs5_c()] (for example `limits`).
#' @return A ggplot object.
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs5.data_dir")) && requireNamespace("sf", quietly = TRUE)
#' df <- data.frame(v024 = nfhs5_mcp_list_states()$state_code)
#' df$value <- seq_len(nrow(df))
#' nfhs5_plot_map(df, value, name = "Example")
nfhs5_plot_map <- function(df, value, level = c("state", "district"),
                           palette = "sequential_warm", name = ggplot2::waiver(), facet = NULL, ...) {
  level <- match.arg(level)
  facet <- rlang::enquo(facet)
  if (rlang::quo_is_null(facet)) {
    map_sf <- nfhs5_attach_geometry(df, level = level)
  } else {
    # Attach the geometry to each panel. Thus each panel has all the areas
    f <- rlang::as_name(facet)
    keys <- if (is.factor(df[[f]])) factor(levels(droplevels(df[[f]])), levels(df[[f]])) else unique(df[[f]])
    map_sf <- do.call(rbind, lapply(seq_along(keys), function(i) {
      part <- nfhs5_attach_geometry(df[df[[f]] %in% keys[i], setdiff(names(df), f)], level = level)
      part[[f]] <- keys[i]
      part
    }))
  }

  p <- ggplot2::ggplot(map_sf)
  if (level == "state") {
    p <- p + ggplot2::geom_sf(ggplot2::aes(fill = {{ value }}), colour = "white", linewidth = 0.3)
  } else {
    states <- .nfhs5_state_geo(.nfhs5_geo_paths()$state)
    p <- p +
      ggplot2::geom_sf(ggplot2::aes(fill = {{ value }}), colour = NA) +
      ggplot2::geom_sf(data = states, fill = NA, colour = "white", linewidth = 0.35)
  }
  if (!rlang::quo_is_null(facet)) p <- p + ggplot2::facet_wrap(ggplot2::vars(!!facet))
  p +
    scale_fill_nfhs5_c(palette, name = name, na.value = "grey90", ...) +
    theme_nfhs5_map()
}


#' Radar plot of a share across calendar months
#'
#' Draws the monthly shares of each group as a closed polygon with straight
#' edges. January is at the top and the months go clockwise, on rings of
#' equal percentage. A darker dashed ring shows an equal share (100 / 12).
#' Months outside this ring are over-represented. To compare groups side by
#' side, facet the result.
#'
#' @param df Data frame with `month` (1-12) and a value column, usually the
#'   output of [nfhs5_month_share()].
#' @param value Column with the share in percent (bare name). Default `pct`.
#' @param group Optional column (bare name). The plot draws one polygon, with
#'   its own color, for each group.
#' @param month_labels If `TRUE` (default), show the month at each spoke. Use
#'   `"initial"` for single letters in small multiples.
#' @param ring_labels If `TRUE` (default), show labels on the percentage
#'   rings. In small multiples, set it to `FALSE` and give the scale in a subtitle.
#' @param palette Colors for `group`: a name in [nfhs5_palettes] or a
#'   character vector, with optional group names. Default `"qualitative"`.
#' @param colour Color of the single polygon when `group` is `NULL`.
#' @return A ggplot object.
#' @export
#' @seealso [nfhs5_month_share()]
#'
#' @examples
#' df <- data.frame(month = 1:12, pct = c(5, 11, 11, 16, 23, 11, 5, 3, 2, 2, 5, 4))
#' nfhs5_plot_month_radar(df)
nfhs5_plot_month_radar <- function(df, value = pct, group = NULL, month_labels = TRUE, ring_labels = TRUE,
                                   palette = "qualitative", colour = nfhs5_colours[["Urban"]]) {
  v <- rlang::as_name(rlang::enquo(value))
  vmax <- max(df[[v]], na.rm = TRUE)
  rings <- pretty(c(0, vmax), n = 4)
  rings <- rings[rings > 0]
  rmax <- max(rings)
  ang <- function(m) 2 * pi * (m - 1) / 12
  polar <- function(m, r) data.frame(x = r * sin(ang(m)), y = r * cos(ang(m)))

  pts <- cbind(df, polar(df$month, df[[v]]))
  pts <- pts[order(pts$month), , drop = FALSE]
  ring <- function(r, id) cbind(polar(c(1:12, 1), r), ring = id)
  grid <- do.call(rbind, Map(ring, rings, seq_along(rings)))
  spokes <- cbind(polar(1:12, rmax), x0 = 0, y0 = 0)
  months <- cbind(polar(1:12, rmax * 1.13), label = if (identical(month_labels, "initial")) substr(month.abb, 1, 1) else month.abb)
  ring_lab <- cbind(polar(1.5, rings), label = paste0(rings, "%"))

  p <- ggplot2::ggplot(pts, ggplot2::aes(.data$x, .data$y)) +
    ggplot2::geom_path(data = grid, ggplot2::aes(group = .data$ring), colour = "grey88", linewidth = 0.3) +
    ggplot2::geom_segment(
      data = spokes, ggplot2::aes(x = .data$x0, y = .data$y0, xend = .data$x, yend = .data$y),
      colour = "grey88", linewidth = 0.3
    ) +
    ggplot2::geom_path(data = ring(100 / 12, 0), colour = "grey45", linewidth = 0.4, linetype = "22")
  p <- if (rlang::quo_is_null(rlang::enquo(group))) {
    p + ggplot2::geom_polygon(fill = colour, alpha = 0.12, colour = colour, linewidth = 0.7) +
      ggplot2::geom_point(colour = colour, size = 1.2)
  } else {
    p + ggplot2::geom_polygon(ggplot2::aes(group = {{ group }}, colour = {{ group }}, fill = {{ group }}), alpha = 0.08, linewidth = 0.7) +
      ggplot2::geom_point(ggplot2::aes(colour = {{ group }}), size = 1.2) +
      scale_colour_nfhs5(palette) + scale_fill_nfhs5(palette, guide = "none")
  }
  if (!isFALSE(month_labels)) {
    p <- p + ggplot2::geom_text(data = months, ggplot2::aes(label = .data$label), size = 2.8, colour = "grey30")
  }
  if (ring_labels) {
    p <- p + ggplot2::geom_text(data = ring_lab, ggplot2::aes(label = .data$label), size = 2.3, colour = "grey55")
  }
  p +
    ggplot2::coord_equal(clip = "off") +
    ggplot2::labs(x = NULL, y = NULL, colour = NULL) +
    theme_nfhs5(base_size = 10) +
    ggplot2::theme(
      axis.text = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank(),
      panel.grid = ggplot2::element_blank(), legend.position = "top"
    )
}


#' Heatmap of monthly shares, one row for each group
#'
#' Draws months as columns and groups (such as states) as rows, with square
#' cells. The color of each cell shows `value`. Hierarchical clustering of
#' the monthly profiles (Euclidean distance, Ward's method) sets the row
#' order. Thus, groups with almost the same calendar are near each other. The plot
#' does not show the dendrogram.
#'
#' @param df Data frame with `month` (1-12), a row column and a value
#'   column, usually the output of [nfhs5_month_share()] with `by`.
#' @param row Column with the name of each row (bare name).
#' @param value Column for the color (bare name). Default `pct`.
#' @param cluster If `TRUE` (default), clustering sets the row order. `FALSE`
#'   keeps the factor or alphabetical order.
#' @param limits Color scale limits. To compare heatmaps, set the same limits
#'   on each of them.
#' @param palette A name in [nfhs5_palettes] or a character vector of
#'   colors, from low to high values. Default `"sequential_blue"`.
#' @param reverse If `TRUE`, reverse the palette, for example
#'   `palette = "diverging_spectral", reverse = TRUE` for blue (low) to red
#'   (high). Default `FALSE`.
#' @param name Color bar title.
#' @return A ggplot object. The row order is in its `row_order` attribute.
#' @export
#' @seealso [nfhs5_month_share()], [nfhs5_plot_month_radar()]
#'
#' @examples
#' df <- expand.grid(month = 1:12, state = c("A", "B", "C"))
#' df$pct <- c(rep(100 / 12, 12), (1:12) / sum(1:12) * 100, (12:1) / sum(1:12) * 100)
#' nfhs5_plot_month_heatmap(df, state)
#' nfhs5_plot_month_heatmap(df, state, palette = "diverging_spectral", reverse = TRUE)
nfhs5_plot_month_heatmap <- function(df, row, value = pct, cluster = TRUE, limits = NULL,
                                     palette = "sequential_blue", reverse = FALSE,
                                     name = "% of events") {
  if (reverse) palette <- rev(.nfhs5_pal(palette))
  r <- rlang::as_name(rlang::enquo(row))
  v <- rlang::as_name(rlang::enquo(value))
  keys <- as.character(df[[r]])
  m <- tapply(df[[v]], list(keys, df$month), sum)
  m[is.na(m)] <- 0
  order <- if (cluster && nrow(m) > 2) {
    rownames(m)[stats::hclust(stats::dist(m), method = "ward.D2")$order]
  } else if (is.factor(df[[r]])) {
    intersect(levels(df[[r]]), rownames(m))
  } else {
    sort(rownames(m))
  }
  plot_df <- data.frame(
    row = factor(keys, levels = rev(order)),
    month = factor(month.abb[df$month], levels = month.abb),
    value = df[[v]]
  )
  p <- ggplot2::ggplot(plot_df, ggplot2::aes(.data$month, .data$row, fill = .data$value)) +
    ggplot2::geom_tile(colour = "white", linewidth = 0.25) +
    scale_fill_nfhs5_c(
      palette,
      limits = limits, name = name,
      guide = ggplot2::guide_colourbar(
        barheight = ggplot2::unit(0.4, "cm"), barwidth = ggplot2::unit(5, "cm"),
        title.position = "top"
      )
    ) +
    ggplot2::scale_x_discrete(position = "top", expand = c(0, 0)) +
    ggplot2::scale_y_discrete(expand = c(0, 0)) +
    ggplot2::coord_fixed() +
    ggplot2::labs(x = NULL, y = NULL) +
    theme_nfhs5(base_size = 10) +
    ggplot2::theme(
      panel.grid = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank(), legend.position = "bottom",
      legend.title = ggplot2::element_text(size = 9)
    )
  attr(p, "row_order") <- order
  p
}
