#' Attach NFHS-5 geometry to a summarised data frame
#'
#' Joins state or district boundaries from the
#' [bharatviz](https://bharatviz.org) GeoJSON files to a data frame produced
#' by `nfhs5_by_state()` or `nfhs5_by_district()`. Returns an `sf` object
#' ready for `ggplot2::geom_sf()` or `tmap`.
#'
#' ## Join keys
#'
#' * state: joins on `v024` (DHS state code, `OTHREGCO` in the GeoJSON). Your
#'   data frame must contain a `v024` column.
#' * district: joins on `sdist` (DHS district code, `REGCODE` in the GeoJSON).
#'   Your data frame must contain an `sdist` column.
#'
#' ## Geometry source
#'
#' By default the function fetches pre-simplified GeoJSON files from
#' `https://bharatviz.org/`:
#' * `India_NFHS5_states_simplified.geojson`
#' * `India_NFHS5_districts_simplified.geojson`
#'
#' Pass `bharatviz_dir` (or set `options(nfhs5.bharatviz_dir = ...)`) to load
#' from a local bharatviz clone instead. Useful for offline use or to pin a
#' specific version.
#'
#' @param df Data frame with a `v024` column (state) or `sdist` column
#'   (district). Typically the result of a `collect()` + `nfhs5_by_state()` or
#'   `nfhs5_by_district()` pipeline.
#' @param level `"state"` or `"district"`.
#' @param bharatviz_dir Optional path to the root of a local bharatviz clone.
#'   Falls back to `getOption("nfhs5.bharatviz_dir")`, then to fetching from
#'   `https://bharatviz.org/`.
#'
#' @return An `sf` data frame: one row per geographic unit, geometry column
#'   attached, columns from `df` added. Units without a match in `df` have `NA`
#'   for the data columns (so every map feature is drawn).
#' @export
#'
#' @examples
#' \dontrun{
#' con <- nfhs5_connect("~/data/nfhs5")
#'
#' # State map of stunting prevalence (GeoJSON fetched from bharatviz.org)
#' pct_stunted <- nfhs5_domain(con, "nutrition", decode = FALSE) |>
#'   nfhs5_by_state() |>
#'   dplyr::summarise(pct_stunted = mean(hw5 < -200L, na.rm = TRUE) * 100) |>
#'   dplyr::collect()
#'
#' map_sf <- nfhs5_attach_geometry(pct_stunted, level = "state")
#'
#' ggplot2::ggplot(map_sf, ggplot2::aes(fill = pct_stunted)) +
#'   ggplot2::geom_sf(colour = "white", linewidth = 0.3) +
#'   ggplot2::scale_fill_distiller(palette = "YlOrRd", direction = 1) +
#'   theme_nfhs5()
#'
#' # District map
#' edu_dist <- nfhs5_domain(con, "education", decode = FALSE) |>
#'   nfhs5_by_district() |>
#'   dplyr::summarise(mean_schooling = mean(v133, na.rm = TRUE)) |>
#'   dplyr::collect()
#'
#' map_sf <- nfhs5_attach_geometry(edu_dist, level = "district")
#' }
nfhs5_attach_geometry <- function(df, level = c("state", "district"),
                                  bharatviz_dir = NULL) {
  if (!requireNamespace("sf", quietly = TRUE)) {
    cli::cli_abort(c(
      "x" = "Package {.pkg sf} is required for geometry attachment.",
      "i" = "Install it with {.code install.packages(\"sf\")}."
    ))
  }

  level <- match.arg(level)

  # Resolve geometry paths: local clone > option > bharatviz.org
  if (is.null(bharatviz_dir)) {
    bharatviz_dir <- getOption("nfhs5.bharatviz_dir")
  }

  if (!is.null(bharatviz_dir)) {
    bharatviz_dir <- normalizePath(bharatviz_dir, mustWork = TRUE)
    public_dir <- file.path(bharatviz_dir, "public")
    dist_geo_path <- file.path(public_dir, "India_NFHS5_districts_simplified.geojson")
    state_geo_path <- file.path(public_dir, "India_NFHS5_states_simplified.geojson")
    for (p in c(dist_geo_path, state_geo_path)) {
      if (!file.exists(p)) {
        cli::cli_abort(c(
          "x" = "GeoJSON not found: {.path {p}}",
          "i" = "Ensure {.arg bharatviz_dir} points to a bharatviz clone with a {.file public/} directory."
        ))
      }
    }
  } else {
    base <- "https://bharatviz.org"
    dist_geo_path <- file.path(base, "India_NFHS5_districts_simplified.geojson")
    state_geo_path <- file.path(base, "India_NFHS5_states_simplified.geojson")
  }

  if (level == "state") {
    if (!"v024" %in% names(df)) {
      cli::cli_abort(c(
        "x" = "Column {.code v024} not found in {.arg df}.",
        "i" = "State-level geometry requires a numeric {.code v024} column.",
        "i" = "Use {.code nfhs5_by_state()} before {.fn dplyr::summarise}."
      ))
    }

    # Build v024 → state_name lookup from the district GeoJSON (OTHREGCO field).
    # Drop geometry first; only two attribute columns needed from 711 features.
    dist_attrs <- sf::st_drop_geometry(sf::st_read(dist_geo_path, quiet = TRUE))
    code_map <- unique(data.frame(
      v024       = dist_attrs$OTHREGCO,
      state_join = tolower(dist_attrs$OTHREGNA)
    ))

    state_geo <- sf::st_read(state_geo_path, quiet = TRUE)
    state_geo$state_join <- tolower(state_geo$state_name)

    state_geo <- dplyr::left_join(state_geo, code_map, by = "state_join")
    state_geo <- dplyr::select(state_geo, -state_join)

    result <- dplyr::left_join(state_geo, df, by = "v024")
  } else {
    if (!"sdist" %in% names(df)) {
      cli::cli_abort(c(
        "x" = "Column {.code sdist} not found in {.arg df}.",
        "i" = "District-level geometry requires an {.code sdist} column.",
        "i" = "Use {.code nfhs5_by_district()} before {.fn dplyr::summarise}."
      ))
    }

    dist_geo <- sf::st_read(dist_geo_path, quiet = TRUE)
    dist_geo$sdist <- as.integer(dist_geo$REGCODE)
    dist_geo <- dist_geo[, c("state_name", "district_name", "sdist", "geometry")]

    result <- dplyr::left_join(dist_geo, df, by = "sdist")
  }

  join_key <- if (level == "state") "v024" else "sdist"
  n_matched <- sum(result[[join_key]] %in% df[[join_key]])
  cli::cli_alert_success(
    "Geometry attached: {nrow(result)} {level} feature(s), {n_matched} matched to data."
  )

  result
}
