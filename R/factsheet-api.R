#' NFHS-5 fact sheet indicators available in nfhs5_factsheet()
#'
#' Lists the indicators that [nfhs5_factsheet()] calculates, with the numbers
#' of the official NFHS-5 state and district fact sheets. The list also shows
#' how near each indicator is to the published values. The fertility and
#' mortality rates (indicators 22 and 24-27) come from [nfhs5_fertility()]
#' and [nfhs5_child_mortality()].
#'
#' @param topic Optional topic name (case-insensitive) to filter by, for example
#'   `"Anaemia"` or `"Maternal care"`. Default `NULL` returns all topics.
#' @param search Optional keyword (case-insensitive) to search in indicator
#'   `name`, `topic`, and `label`. Default `NULL` returns all indicators.
#' @param fuzzy If `TRUE`, `search` also accepts typos and spelling variants
#'   (`"anemia"` finds `"anaemia"`). Adds a `similarity` column, sorted from
#'   high to low.
#' @param fuzzy_threshold Minimum similarity score to return when `fuzzy = TRUE`
#'   (between 0 and 1). Default `0.75`.
#' @return A tibble with `indicator` (fact sheet number), `name` (the short
#'   name that [nfhs5_factsheet()] and [nfhs5_explain()] accept), `topic`,
#'   `label`, `recode` (the NFHS-5 file for the indicator) and `status`: how
#'   near the package values are to the published state values. `"reproduces"`
#'   means that a minimum of 90% of the published values are the same (or
#'   95% are in 0.2 points). `"close"` means that a minimum of 80% are in one
#'   point. `"approximate"` means that the definition does not yet agree
#'   with the published values. `note` gives the known cause of a
#'   difference, or `NA`.
#' @export
#' @seealso [nfhs5_factsheet()]
#'
#' @examples
#' nfhs5_factsheet_indicators()
#' nfhs5_factsheet_indicators(topic = "Anaemia")
#' nfhs5_factsheet_indicators(search = "stunting")
#' nfhs5_factsheet_indicators(search = "anemia", fuzzy = TRUE)
nfhs5_factsheet_indicators <- function(topic = NULL, search = NULL,
                                       fuzzy = FALSE, fuzzy_threshold = 0.75) {
  .check_fuzzy(fuzzy)
  .check_fuzzy_threshold(fuzzy_threshold)
  defs <- .nfhs5_fs_defs()
  meta <- .nfhs5_fs_meta()
  meta <- meta[meta$indicator %in% as.numeric(names(defs)), ]
  out <- tibble::tibble(
    indicator = as.integer(meta$indicator), name = meta$name, topic = meta$topic, label = meta$label,
    recode = vapply(defs[as.character(meta$indicator)], `[[`, character(1), "recode"),
    status = meta$status, note = meta$note
  )
  if (!is.null(topic)) {
    .check_scalar_string(topic, "topic")
    keep <- tolower(out$topic) == tolower(topic)
    if (!any(keep)) {
      cli::cli_abort(c(
        "x" = "Unknown topic {.val {topic}}.",
        "i" = "Available topics: {.val {unique(out$topic)}}"
      ))
    }
    out <- out[keep, , drop = FALSE]
  }
  if (!is.null(search)) {
    .check_scalar_string(search, "search")
    if (isTRUE(fuzzy)) {
      sim <- .nfhs5_fs_fuzzy_score(search, out$name, out$label, out$topic)
      keep <- which(sim >= fuzzy_threshold)
      out <- out[keep, , drop = FALSE]
      out$similarity <- sim[keep]
      out <- out[order(-out$similarity, out$indicator), , drop = FALSE]
    } else {
      hay <- paste(out$name, out$topic, out$label)
      out <- out[grepl(tolower(search), tolower(hay), fixed = TRUE), , drop = FALSE]
    }
  }
  out
}


#' Calculate NFHS-5 fact sheet indicators
#'
#' Calculates the indicators of the official NFHS-5 state and district fact
#' sheets from the microdata. The values are survey-weighted percentages for
#' each area, in total and by urban/rural residence. The sex ratio and the
#' mean out-of-pocket delivery cost in rupees are also available. Each
#' definition obeys the fact sheet footnotes, and we compared it with the
#' published values. The `status` column of [nfhs5_factsheet_indicators()]
#' shows how near each indicator is, and `vignette("reproducing-factsheets")`
#' gives the details. Fertility and mortality rates (fact sheet indicators 22
#' and 24-27) are period rates: use [nfhs5_fertility()] and [nfhs5_child_mortality()].
#'
#' The phase-1 state and district fact sheets (December 2020) used a less
#' strict literacy definition than the phase-2 and national fact sheets
#' (November 2021). At the state and district level, `nfhs5_factsheet()`
#' applies the rule of each phase. For India, it applies the phase-2 rule.
#' The published indicator 119 is participation in a minimum of one of the
#' three decisions.
#'
#' @param con Connection from [nfhs5_connect()].
#' @param level `"state"` (India and each state) or `"district"`.
#' @param indicators Indicator names (such as `"stunting"`) or fact sheet
#'   numbers to calculate, or `NULL` for all of [nfhs5_factsheet_indicators()].
#'   [nfhs5_explain()] shows how the package calculates each of them.
#' @param topic Optional topic name (case-insensitive) from
#'   [nfhs5_factsheet_indicators()], for example `"Anaemia"`. Ignored if
#'   `indicators` is given.
#' @return A tibble with `indicator`, `name`, `topic`, `label`, `v024` (state
#'   code, `NA` for India), `sdist` (district code, district level only),
#'   `residence` (`"total"`, `"urban"`, `"rural"`), `value`, and `n`
#'   (unweighted number of cases). Values are percentages. Indicators 3 and 4
#'   are females for each 1,000 males, and indicator 47 is a mean cost in rupees.
#' @export
#' @seealso [nfhs5_factsheet_indicators()]
#'
#' @examplesIf !is.null(getOption("nfhs5.data_dir"))
#' con <- nfhs5_connect()
#' fs <- nfhs5_factsheet(con, indicators = c("stunting", "anaemia_women"))
#' nfhs5_decode(fs, con, v024, table = "individual")
#' nfhs5_disconnect(con)
nfhs5_factsheet <- function(con, level = c("state", "district"), indicators = NULL, topic = NULL) {
  level <- match.arg(level)
  defs <- .nfhs5_fs_select_topic(indicators, topic)
  .nfhs5_check_con(con)
  tables <- vapply(defs, function(d) .NFHS5_FS_RECODES[[d$recode]][["table"]], character(1))
  res <- dplyr::bind_rows(lapply(split(defs, tables), .nfhs5_fs_compute, con = con, level = level))
  res$name <- .nfhs5_fs_lookup(res$indicator, "name")
  res$topic <- .nfhs5_fs_lookup(res$indicator, "topic")
  res$label <- .nfhs5_fs_lookup(res$indicator, "label")
  dplyr::relocate(res, "indicator", "name", "topic", "label")
}


.nfhs5_fs_select_topic <- function(indicators = NULL, topic = NULL) {
  if (is.null(indicators) && !is.null(topic)) {
    indicators <- nfhs5_factsheet_indicators(topic = topic)$indicator
  }
  .nfhs5_fs_select(indicators)
}

# must agree with .nfhs5_fs_source()
.nfhs5_fs_tables <- function(defs) {
  tables <- vapply(defs, function(d) .NFHS5_FS_RECODES[[d$recode]][["table"]], character(1))
  made <- list(men_measured = c("men", "household_member"), deaths = "household")
  unique(unlist(lapply(tables, function(t) made[[t]] %||% t), use.names = FALSE))
}


# one scan per table; each indicator is a column, NA outside its population
# sums of the (area, residence) cells give India, states and districts
.nfhs5_fs_compute <- function(defs, con, level) {
  area <- if (level == "state") "v024" else "sdist"
  keys <- c(if (level == "district") "v024", area, "res")
  # translation to SQL costs more than the query; the SQL depends only on defs, level and source
  table <- .NFHS5_FS_RECODES[[defs[[1]]$recode]][["table"]]
  src <- dbplyr::sql_render(.nfhs5_fs_source(con, table), con)
  key <- paste(level, paste(sort(names(defs)), collapse = ","), src)
  sql <- .nfhs5_fs_sql_cache[[key]] %||% (.nfhs5_fs_sql_cache[[key]] <- .nfhs5_fs_sql(defs, con, level, keys, src))
  cells <- DBI::dbGetQuery(con, sql)

  estimate <- function(prefix, by) {
    cols <- grep(paste0("^", prefix, "(num|den|n)_"), names(cells), value = TRUE)
    agg <- dplyr::summarise(cells, dplyr::across(dplyr::all_of(cols), sum), .by = dplyr::all_of(by))
    dplyr::bind_rows(lapply(defs, function(d) {
      id <- as.character(d$id)
      out <- agg[by]
      out$indicator <- as.integer(d$id)
      out$value <- .NFHS5_FS_SCALE[[d$type]] * agg[[paste0(prefix, "num_", id)]] / agg[[paste0(prefix, "den_", id)]]
      out$n <- as.integer(agg[[paste0(prefix, "n_", id)]])
      out[out$n > 0, , drop = FALSE]
    }))
  }
  total <- function(d) dplyr::mutate(d, residence = "total")
  by_res <- function(d) {
    d$residence <- ifelse(d$res == 1, "urban", "rural")
    d$res <- NULL
    d
  }

  out <- list(total(estimate("a", setdiff(keys, "res"))), by_res(estimate("a", keys)))
  if (level == "state") {
    out <- c(list(total(estimate("n", character())), by_res(estimate("n", "res"))), out)
  }
  out <- dplyr::bind_rows(out)
  cols <- c("indicator", "v024", if (level == "district") "sdist", "residence", "value", "n")
  out[, cols]
}


.nfhs5_fs_sql_cache <- new.env(parent = emptyenv())

.nfhs5_fs_sql <- function(defs, con, level, keys, src) {
  recodes <- unique(vapply(defs, `[[`, character(1), "recode"))
  # all recodes of a table have the same geography and phase columns
  r <- .NFHS5_FS_RECODES[[recodes[[1]]]]
  phase <- rlang::sym(r[["phase"]])
  in_pop <- function(d, e) rlang::expr(ifelse(!!d$pop, as.integer(!!e), NA))
  national <- lapply(defs, function(d) in_pop(d, d$value))
  names(national) <- sprintf("n%s", names(defs))
  # the phase-1 fact sheets used their own definition for a few indicators
  phase1 <- Filter(function(d) !is.null(d$phase1), defs)
  area <- lapply(phase1, function(d) in_pop(d, rlang::expr(ifelse(!!phase == 1, !!d$phase1, !!d$value))))
  names(area) <- sprintf("a%s", names(phase1))
  weights <- list()
  for (rc in recodes) {
    for (k in c("w", "ws")) {
      weights[[paste0(k, "_", rc)]] <- rlang::expr(!!rlang::sym(.NFHS5_FS_RECODES[[rc]][[k]]) / !!.NFHS5_WT_SCALE)
    }
  }

  # India uses the national weight, states and districts the state weight
  stats <- list()
  for (id in names(defs)) {
    d <- defs[[id]]
    sets <- list(a = list(col = if (id %in% names(phase1)) "a" else "n", w = "ws"))
    if (level == "state") sets$n <- list(col = "n", w = "w")
    for (k in names(sets)) {
      v <- rlang::sym(paste0(sets[[k]]$col, id))
      w <- rlang::sym(paste0(sets[[k]]$w, "_", d$recode))
      nd <- .nfhs5_fs_num_den(v, w, d$type)
      stats[[paste0(k, "num_", id)]] <- nd$num
      stats[[paste0(k, "den_", id)]] <- nd$den
      stats[[paste0(k, "n_", id)]] <- rlang::expr(sum(ifelse(is.na(!!v) | is.na(!!w), 0L, 1L), na.rm = TRUE))
    }
  }
  geo <- c(v024 = r[["st"]], sdist = if (level == "district") r[["dist"]], res = r[["res"]])
  cols <- c(rlang::syms(geo), weights, national, area)
  sel <- function(exprs) {
    paste(dbplyr::translate_sql_(unname(exprs), con, window = FALSE), "AS",
      DBI::dbQuoteIdentifier(con, names(exprs)),
      collapse = ",\n"
    )
  }
  sprintf(
    "SELECT %1$s, %2$s FROM (SELECT %3$s FROM (%4$s) src) q GROUP BY %1$s",
    paste(keys, collapse = ", "), sel(stats), sel(cols), src
  )
}


# measured men joined to their interview; deaths unnested from sh91_1 ... sh91_5
.nfhs5_fs_source <- function(con, table) {
  if (table == "men_measured") {
    w <- unname(.NFHS5_FS_RECODES$menb[c("w", "ws")])
    men <- nfhs5_table(con, "men") |>
      dplyr::transmute(hv001 = .data$mv001, hv002 = .data$mv002, hvidx = .data$mv003, !!!rlang::syms(w), .data$mv012)
    return(dplyr::inner_join(nfhs5_table(con, "household_member"), men, by = c("hv001", "hv002", "hvidx")))
  }
  if (table != "deaths") {
    return(nfhs5_table(con, table))
  }
  slots <- sub("sh91_", "", grep("^sh91_[0-9]+$", .nfhs5_fields(con, "household"), value = TRUE))
  lst <- function(prefix) paste0("[", paste0(prefix, slots, collapse = ", "), "]")
  cols <- c(.NFHS5_FS_RECODES$death[c("w", "ws", "st", "res", "dist", "phase")], "hv008")
  sql <- sprintf(
    "SELECT %s, unnest(%s) AS reg, unnest(%s) AS y, unnest(%s) AS m FROM household",
    paste(cols, collapse = ", "), lst("sh91_"), lst("sh93y_"), lst("sh93m_")
  )
  dplyr::tbl(con, dplyr::sql(sql)) |>
    dplyr::filter(!is.na(.data$reg), .data$y < 9000) |>
    # an unknown month of death becomes the middle of the year (month 6)
    dplyr::mutate(dcmc = (.data$y - 1900) * 12 + ifelse(.data$m >= 1 & .data$m <= 12, .data$m, 6))
}
