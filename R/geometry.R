# one download per GeoJSON per session
.nfhs5_geo_cache <- new.env(parent = emptyenv())


# NFHS-5 shdist codes for the second of each same-named district pair
.NFHS5_SDIST_FIX <- c(
  "Uttar Pradesh|Hamirpur" = 168L, "Chhattisgarh|Bilaspur" = 827L,
  "Uttar Pradesh|Pratapgarh" = 173L, "Chhattisgarh|Balrampur" = 824L,
  "Maharashtra|Aurangabad" = 515L, "Maharashtra|Raigarh" = 520L,
  "Karnataka|Bijapur" = 557L
)

.warn_if_dup <- function(x, message) {
  if (anyDuplicated(x)) cli::cli_warn(message)
}

.nfhs5_geo_paths <- function(bharatviz_dir = NULL, data_dir = NULL) {
  if (!is.null(data_dir)) {
    dd <- normalizePath(data_dir, mustWork = TRUE)
    return(list(
      state = file.path(dd, "nfhs5_states.geojson"),
      district = file.path(dd, "nfhs5_districts.geojson")
    ))
  }
  bharatviz_dir <- bharatviz_dir %||% getOption("nfhs5.bharatviz_dir")
  files <- c(state = "India_NFHS5_states_simplified.geojson", district = "India_NFHS5_districts_simplified.geojson")
  local <- !is.null(bharatviz_dir)
  dir <- if (local) file.path(normalizePath(bharatviz_dir, mustWork = TRUE), "public") else "https://geo.bharatviz.org/geojsons/districts"
  paths <- stats::setNames(as.list(file.path(dir, files)), names(files))
  missing <- if (local) Filter(Negate(file.exists), paths)
  if (length(missing)) {
    cli::cli_abort(c(
      "x" = "GeoJSON not found: {.path {missing[[1]]}}",
      "i" = "Make sure that {.arg bharatviz_dir} is the path of a bharatviz clone with a {.file public/} directory."
    ), call = rlang::caller_env())
  }
  paths
}


# state boundaries with v024 as the key, from the canonical state names
.nfhs5_state_geo <- function(path) {
  cached <- .nfhs5_geo_cache[[path]]
  if (!is.null(cached)) {
    return(cached)
  }
  geo <- sf::st_read(path, quiet = TRUE)
  geo$v024 <- .NFHS5_STATES$code[match(nfhs5_state_label(geo$state_name), .NFHS5_STATES$name)]
  .nfhs5_geo_cache[[path]] <- geo
  geo
}

# district boundaries with sdist as the key
.nfhs5_district_geo <- function(path) {
  cached <- .nfhs5_geo_cache[[path]]
  if (!is.null(cached)) {
    return(cached)
  }
  geo <- sf::st_read(path, quiet = TRUE)
  geo$sdist <- as.integer(geo$REGCODE)
  # the GeoJSON gives one REGCODE to districts with the same name in two states
  fix <- .NFHS5_SDIST_FIX[paste(geo$state_name, geo$district_name, sep = "|")]
  geo$sdist[!is.na(fix)] <- fix[!is.na(fix)]
  geo <- geo[, c("state_name", "district_name", "sdist", "geometry")]
  .nfhs5_geo_cache[[path]] <- geo
  geo
}


#' Attach NFHS-5 geometry to a summarized data frame
#'
#' Joins state or district boundaries from the
#' [bharatviz](https://bharatviz.org) GeoJSON files to a data frame from
#' `nfhs5_by_state()` or `nfhs5_by_district()`. Gives an `sf` object for
#' `ggplot2::geom_sf()` or `tmap`.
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
#' By default, the function downloads pre-simplified GeoJSON files from
#' `https://geo.bharatviz.org/geojsons/districts/`:
#' * `India_NFHS5_states_simplified.geojson`
#' * `India_NFHS5_districts_simplified.geojson`
#'
#' To use a local bharatviz clone, give `bharatviz_dir` (or set
#' `options(nfhs5.bharatviz_dir = ...)`). Use this to work offline or to use
#' one specific version.
#'
#' In an MCP client, connect to the MCP server of bharatviz
#' (`https://bharatviz.saketlab.org/api/mcp`, refer to its `.well-known/mcp.json`)
#' for boundaries and maps. Use it together with the nfhs5 MCP server
#' (`vignette("using-mcp")`). The aggregate responses of nfhs5 contain no geometry.
#'
#' @param df Data frame with a `v024` column (state) or `sdist` column
#'   (district). Usually the result of a `collect()` + `nfhs5_by_state()` or
#'   `nfhs5_by_district()` pipeline.
#' @param level `"state"` or `"district"`.
#' @param bharatviz_dir Optional path to the root of a local bharatviz clone.
#'   If `NULL`, the function uses `getOption("nfhs5.bharatviz_dir")`, then
#'   downloads from `https://geo.bharatviz.org/`.
#' @param data_dir Optional local directory containing `nfhs5_states.geojson`
#'   or `nfhs5_districts.geojson` (legacy override).
#'
#' @return An `sf` data frame with one row for each geographic unit, a
#'   geometry column, and the columns from `df`. Units that are not in `df`
#'   have `NA` in the data columns. Thus, the map shows all features.
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs5.data_dir")) && requireNamespace("sf", quietly = TRUE)
#' con <- nfhs5_connect()
#' # State map of stunting prevalence (GeoJSON from geo.bharatviz.org)
#' pct_stunted <- nfhs5_domain(con, "nutrition", decode = FALSE) |>
#'   nfhs5_by_state() |>
#'   dplyr::summarise(pct_stunted = mean(as.integer(hw70 < -200L), na.rm = TRUE) * 100) |>
#'   dplyr::collect()
#'
#' map_sf <- nfhs5_attach_geometry(pct_stunted, level = "state")
#' ggplot2::ggplot(map_sf, ggplot2::aes(fill = pct_stunted)) +
#'   ggplot2::geom_sf(colour = "white", linewidth = 0.3) +
#'   scale_fill_nfhs5_c("sequential_warm") +
#'   theme_nfhs5_map()
#' nfhs5_disconnect(con)
nfhs5_attach_geometry <- function(df, level = c("state", "district"),
                                  bharatviz_dir = NULL, data_dir = NULL) {
  rlang::check_installed("sf", "to attach geometry.")

  level <- match.arg(level)

  paths <- .nfhs5_geo_paths(bharatviz_dir = bharatviz_dir, data_dir = data_dir)

  if (level == "state") {
    if (!"v024" %in% names(df)) {
      cli::cli_abort(c(
        "x" = "Column {.code v024} is not in {.arg df}.",
        "i" = "For state-level geometry, {.arg df} must have a numeric {.code v024} column.",
        "i" = "Use {.code nfhs5_by_state()} before {.fn dplyr::summarise}."
      ))
    }

    state_geo <- .nfhs5_state_geo(paths$state)
    .warn_if_dup(df$v024, "{.arg df} has more than one row for a {.code v024}. Expected: one row for each state.")
    result <- dplyr::left_join(state_geo, df, by = "v024")
  } else {
    if (!"sdist" %in% names(df)) {
      cli::cli_abort(c(
        "x" = "Column {.code sdist} is not in {.arg df}.",
        "i" = "For district-level geometry, {.arg df} must have an {.code sdist} column.",
        "i" = "Use {.code nfhs5_by_district()} before {.fn dplyr::summarise}."
      ))
    }

    dist_geo <- .nfhs5_district_geo(paths$district)

    .warn_if_dup(dist_geo$sdist, "More than one district feature has the same {.code sdist}. The join can make duplicate rows.")
    .warn_if_dup(df$sdist, "{.arg df} has more than one row for an {.code sdist}. Expected: one row for each district.")
    result <- dplyr::left_join(dist_geo, df, by = "sdist")
  }

  join_key <- if (level == "state") "v024" else "sdist"
  n_matched <- length(intersect(unique(df[[join_key]]), unique(result[[join_key]])))
  cli::cli_alert_success(
    "Attached geometry: {nrow(result)} {level} feature(s). {n_matched} distinct {.code {join_key}} value(s) have data."
  )

  result
}
