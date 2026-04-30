# Internal: given a data frame with a "table" column, add a "join_hint" column
# showing which pre-joined views cover each table (or the table name if none).
.add_join_hint_col <- function(res) {
  res$join_hint <- vapply(res$table, function(tbl_name) {
    hints <- Filter(function(v) {
      spec <- NFHS5_JOINS[[v]]
      tbl_name %in% c(spec$left, spec$right)
    }, NFHS5_VIEW_NAMES)
    if (length(hints) == 0) tbl_name else paste(hints, collapse = ", ")
  }, character(1))
  res
}


# Fuzzy search using DuckDB's built-in jaro_winkler_similarity().
# Scores both the variable_label and the variable name, takes the higher of the two.
.find_fuzzy <- function(con, keyword, table = NULL, threshold = 0.75) {
  table_filter <- if (!is.null(table)) "WHERE table_name = ?" else ""
  # params: keyword twice for GREATEST(), then optional table name
  params <- if (!is.null(table)) list(keyword, keyword, table) else list(keyword, keyword)

  q <- sprintf(
    "SELECT * FROM (
       SELECT table_name AS \"table\", variable, variable_label,
              GREATEST(
                jaro_winkler_similarity(lower(variable_label), lower(?)),
                jaro_winkler_similarity(lower(variable),       lower(?))
              ) AS similarity
       FROM labels.meta_variable_labels
       %s
     ) WHERE similarity >= %.2f
     ORDER BY similarity DESC, \"table\", variable",
    table_filter, threshold
  )

  res <- tryCatch(
    tibble::as_tibble(DBI::dbGetQuery(con, q, params = params)),
    error = function(e) {
      cli::cli_warn("labels.duckdb not available  - run nfhs5_build() first.")
      tibble::tibble(
        table = character(), variable = character(),
        variable_label = character(), similarity = numeric()
      )
    }
  )

  res <- .add_join_hint_col(res)
  res[, c("variable", "table", "variable_label", "similarity", "join_hint")]
}


# Internal lookup: for a set of variable names, which pre-joined view covers them all?
#
# Many DHS variables (like v457) appear in multiple tables. The algorithm:
#   1. For each requested variable, collect all tables it appears in.
#   2. Find a candidate view (or single table) such that for every variable,
#      at least one of its possible tables is in the view's covered tables.
# Returns the first matching view name, or NULL if none found.
.resolve_view <- function(con, variables) {
  if (length(variables) == 0) {
    return(NULL)
  }
  vars_lower <- unique(tolower(variables))
  placeholders <- paste(rep("?", length(vars_lower)), collapse = ", ")
  q <- sprintf(
    "SELECT variable, table_name
     FROM labels.meta_variable_labels
     WHERE variable IN (%s)", placeholders
  )
  rows <- tryCatch(
    DBI::dbGetQuery(con, q, params = as.list(vars_lower)),
    error = function(e) NULL
  )
  if (is.null(rows) || nrow(rows) == 0) {
    return(NULL)
  }

  # For each requested variable: which tables contain it?
  var_tables <- split(rows$table_name, rows$variable)

  # Single-table shortcut: if all vars share exactly one common table, use it
  common <- Reduce(intersect, var_tables)
  if (length(common) >= 1) {
    return(common[1])
  }

  # Multi-table: check each pre-joined view
  for (view_name in NFHS5_VIEW_NAMES) {
    spec <- NFHS5_JOINS[[view_name]]
    covers <- c(spec$left, spec$right)
    # Every requested variable must have at least one of its tables in this view
    if (all(vapply(var_tables, function(tbls) any(tbls %in% covers), logical(1)))) {
      return(view_name)
    }
  }
  NULL
}


#' Search for variables by keyword
#'
#' Searches variable labels and names. Returns the variable's table, label, and
#' which pre-joined view covers it (`join_hint`). Prints a domain tip if the
#' keyword matches a known topic.
#'
#' Set `fuzzy = TRUE` to match near-spellings using Jaro-Winkler similarity
#' (powered by DuckDB). Useful for typos or partial words: `"anemea"` still
#' finds `"anemia level"`.
#'
#' @param con Connection from [nfhs5_connect()].
#' @param keyword Case-insensitive string to search.
#' @param table Table name to restrict the search.
#' @param fuzzy If `TRUE`, uses Jaro-Winkler similarity instead of substring
#'   matching. Results are sorted by similarity score (descending) and include
#'   a `similarity` column.
#' @param fuzzy_threshold Minimum Jaro-Winkler score to return (0-1). Default
#'   `0.75`. Raise to tighten, lower to widen.
#'
#' @return Tibble with columns `variable`, `table`, `variable_label`,
#'   `join_hint` (plus `similarity` when `fuzzy = TRUE`).
#' @export
#'
#' @examples
#' \dontrun{
#' nfhs5_find(con, "anemia")
#' nfhs5_find(con, "anemea", fuzzy = TRUE) # typo still works
#' nfhs5_find(con, "stuntng", fuzzy = TRUE)
#' }
nfhs5_find <- function(con, keyword, table = NULL,
                       fuzzy = FALSE, fuzzy_threshold = 0.75) {
  if (fuzzy) {
    return(.find_fuzzy(con, keyword, table, fuzzy_threshold))
  }

  res <- tryCatch(
    nfhs5_search_vars(con, keyword, table = table),
    error = function(e) {
      cli::cli_warn("labels.duckdb not available - run nfhs5_build() first.")
      tibble::tibble(table_name = character(), variable = character(), variable_label = character())
    }
  )
  res <- dplyr::rename(res, table = table_name)

  res <- .add_join_hint_col(res)
  res <- res[, c("variable", "table", "variable_label", "join_hint")]

  # Check if keyword matches a known domain  - print a tip if so
  matched_domains <- names(NFHS5_DOMAINS)[vapply(names(NFHS5_DOMAINS), function(d) {
    grepl(keyword, d, ignore.case = TRUE)
  }, logical(1))]
  if (length(matched_domains) == 0) {
    # Also check domain variable labels for loose match
    matched_domains <- names(NFHS5_DOMAINS)[vapply(names(NFHS5_DOMAINS), function(d) {
      grepl(keyword, paste(NFHS5_DOMAINS[[d]]$vars, collapse = " "), ignore.case = TRUE)
    }, logical(1))]
  }
  if (length(matched_domains) > 0) {
    cli::cli_alert_info(
      "Tip: try {.code nfhs5_domain(con, {.val {matched_domains[1]}})} for a ready-to-analyse tbl."
    )
  }

  res
}


#' Cross-table lazy tbl from variable names
#'
#' Looks up which tables the requested variables live in, picks the correct
#' pre-joined view, and returns a lazy `tbl` selecting those columns. No join
#' code required.
#'
#' @param con Connection from [nfhs5_connect()].
#' @param variables Character vector of variable names (case-insensitive).
#' @param extra_vars Variables always included in the SELECT regardless of
#'   lookup (default: `caseid`, `v024`, `v025`).
#'
#' @return Lazy `tbl_dbi` selecting the requested columns.
#' @export
#'
#' @examples
#' \dontrun{
#' # Child stunting + mother anemia, auto-joined via mother_child
#' nfhs5_cross(con, c("hw5", "v457")) |>
#'   dplyr::filter(!is.na(hw5), !is.na(v457)) |>
#'   dplyr::collect()
#'
#' # Add state + residence to the same query
#' nfhs5_cross(con, c("hw5", "v457", "v024", "v025")) |>
#'   dplyr::collect()
#' }
nfhs5_cross <- function(con, variables, extra_vars = c("caseid", "v024", "v025")) {
  all_vars <- unique(c(extra_vars, tolower(variables)))
  view_name <- .resolve_view(con, variables)

  if (is.null(view_name)) {
    cli::cli_abort(c(
      "x" = "Could not find a single view or table covering all variables: {.val {variables}}",
      "i" = "Use {.fn nfhs5_find} to check which tables those variables live in."
    ))
  }

  lazy <- dplyr::tbl(con, view_name)

  # Only select columns that actually exist in the view
  available_cols <- colnames(lazy)
  select_cols <- all_vars[all_vars %in% available_cols]
  missing <- all_vars[!all_vars %in% available_cols]
  if (length(missing) > 0) {
    cli::cli_warn("Variables not found in view {.val {view_name}}: {.val {missing}}")
  }

  dplyr::select(lazy, dplyr::all_of(select_cols))
}
