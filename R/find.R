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


# Fuzzy search with the DuckDB function jaro_winkler_similarity().
.find_fuzzy <- function(con, keyword, table = NULL, threshold = 0.75,
                        include_empty = FALSE) {
  if (!.is_scalar_number(threshold) || !is.finite(threshold) || threshold < 0 || threshold > 1) {
    cli::cli_abort("{.arg fuzzy_threshold} must be a single finite number between 0 and 1.")
  }
  table <- .check_table_arg(table)

  table_filter <- if (!is.null(table)) "WHERE table_name = ?" else ""
  params <- if (!is.null(table)) {
    list(keyword, keyword, table, threshold)
  } else {
    list(keyword, keyword, threshold)
  }

  q <- sprintf(
    "SELECT * FROM (
       SELECT table_name AS \"table\", variable, variable_label,
              GREATEST(
                jaro_winkler_similarity(lower(variable_label), lower(?)),
                jaro_winkler_similarity(lower(variable),       lower(?))
              ) AS similarity
       FROM meta_variable_labels
       %s%s
     ) WHERE similarity >= ?
     ORDER BY similarity DESC, \"table\", variable",
    table_filter,
    if (include_empty) "" else paste0(if (nzchar(table_filter)) " AND " else "WHERE ", NA_SLOT_SQL)
  )

  res <- tibble::as_tibble(.labels_query(con, q, params))
  res <- .add_join_hint_col(res)
  res[, c("variable", "table", "variable_label", "similarity", "join_hint")]
}


#' @return A list with `view` (the selected table or view name, or `NULL`),
#'   `unresolved` (requested variables that are not in a table), `ambiguous`
#'   (the tables or views that contain all the requested variables, if there
#'   is more than one and `preferred_table` did not select one), and
#'   `invalid_table` (`preferred_table`, if it does not contain all the
#'   requested variables).
#' @noRd
.resolve_result <- function(status, view = NULL, unresolved = character(0),
                            ambiguous = character(0), invalid_table = NULL) {
  list(
    status = status,
    view = view,
    unresolved = unresolved,
    ambiguous = ambiguous,
    invalid_table = invalid_table
  )
}


.resolve_view <- function(con, variables, preferred_table = NULL) {
  .nfhs5_check_con(con, require_labels = TRUE)
  if (length(variables) == 0) {
    return(.resolve_result(status = "empty"))
  }

  vars_lower <- unique(tolower(variables))
  rows <- .labels_rows(con, "meta_variable_labels", vars_lower, select = "variable, table_name")

  unresolved <- setdiff(vars_lower, unique(rows$variable))
  if (length(unresolved) > 0) {
    return(.resolve_result(status = "unresolved", unresolved = unresolved))
  }

  registered_views <- nfhs5_views(con)
  var_tables <- split(rows$table_name, rows$variable)
  covers_via_table <- function(name) all(vapply(var_tables, function(tbls) name %in% tbls, logical(1)))
  # Use the columns that the view shows, not the declared columns. EXCLUDE can remove a column
  covers_via_view <- function(name) {
    if (!name %in% registered_views) {
      return(FALSE)
    }
    all(vars_lower %in% tolower(.nfhs5_fields(con, name)))
  }

  if (!is.null(preferred_table)) {
    preferred_table <- .check_table_arg(preferred_table)
    if (covers_via_table(preferred_table) || covers_via_view(preferred_table)) {
      return(.resolve_result(status = "resolved", view = preferred_table))
    }
    return(.resolve_result(status = "invalid_table", invalid_table = preferred_table))
  }

  common <- Reduce(intersect, var_tables)
  if (length(common) == 1) {
    return(.resolve_result(status = "resolved", view = common[1]))
  }
  if (length(common) > 1) {
    return(.resolve_result(status = "ambiguous", ambiguous = common))
  }

  matches <- Filter(covers_via_view, NFHS5_VIEW_NAMES)

  if (length(matches) == 1) {
    return(.resolve_result(status = "resolved", view = matches[1]))
  }
  if (length(matches) > 1) {
    return(.resolve_result(status = "ambiguous", ambiguous = matches))
  }

  .resolve_result(status = "no_covering_view")
}


#' Search for variables by keyword
#'
#' Finds the keyword in variable labels and names. Returns the table and the
#' label of each variable, and the pre-joined view that contains it
#' (`join_hint`). If the keyword agrees with a known domain, it also shows a tip.
#'
#' Set `fuzzy = TRUE` to find spellings that are almost the same, with the
#' Jaro-Winkler similarity in DuckDB. Use it for typos or partial words:
#' `"anemea"` also finds `"anemia level"`.
#'
#' @param con Connection from [nfhs5_connect()].
#' @param keyword String to find (not case-sensitive).
#' @param table Table name to limit the search.
#' @param fuzzy If `TRUE`, uses the Jaro-Winkler similarity, not a substring
#'   match. The results have a `similarity` column, sorted from high to low.
#' @param fuzzy_threshold Minimum Jaro-Winkler score to return (0-1). Default
#'   `0.75`. A higher value gives fewer results. A lower value gives more.
#' @param include_empty Include the DHS recode slots that India did not field
#'   (labels that start with `na - `, which are 100% missing). Default `FALSE`.
#'
#' @return Tibble with columns `variable`, `table`, `variable_label`,
#'   `join_hint` (and `similarity` if `fuzzy = TRUE`).
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs5.data_dir"))
#' con <- nfhs5_connect()
#' nfhs5_find(con, "anemia")
#' nfhs5_find(con, "anemea", fuzzy = TRUE) # also works with a typo
#' nfhs5_disconnect(con)
nfhs5_find <- function(con, keyword, table = NULL,
                       fuzzy = FALSE, fuzzy_threshold = 0.75,
                       include_empty = FALSE) {
  .check_scalar_string(keyword, "keyword")
  if (length(fuzzy) != 1L || is.na(fuzzy) || !is.logical(fuzzy)) {
    cli::cli_abort("{.arg fuzzy} must be TRUE or FALSE.")
  }

  .nfhs5_check_con(con)
  if (!.labels_available(con)) {
    cli::cli_warn(.LABELS_MISSING)
    empty <- tibble::tibble(
      variable = character(), table = character(),
      variable_label = character(), join_hint = character()
    )
    if (fuzzy) empty$similarity <- numeric()
    return(empty)
  }

  if (fuzzy) {
    return(.find_fuzzy(con, keyword, table, fuzzy_threshold, include_empty))
  }

  res <- nfhs5_search_vars(con, keyword, table = table, include_empty = TRUE)
  res <- dplyr::rename(res, table = table_name)
  if (!include_empty) {
    hidden <- .na_slot(res$variable_label)
    .warn_hidden(sum(hidden), "nfhs5_find")
    res <- res[!hidden, , drop = FALSE]
  }

  res <- .add_join_hint_col(res)
  res <- res[, c("variable", "table", "variable_label", "join_hint")]

  # If the keyword agrees with a known domain, show a tip
  # In base R, fixed = TRUE ignores ignore.case. Thus, change the two sides to lowercase
  hit <- function(txt) grepl(tolower(keyword), tolower(txt), fixed = TRUE)
  matched_domains <- names(NFHS5_DOMAINS)[hit(names(NFHS5_DOMAINS))]
  if (length(matched_domains) == 0) {
    # Also look for the keyword in the variable names of each domain
    vars <- vapply(NFHS5_DOMAINS, function(d) paste(d$vars, collapse = " "), character(1))
    matched_domains <- names(NFHS5_DOMAINS)[hit(vars)]
  }
  if (length(matched_domains) > 0) {
    cli::cli_alert_info(
      "Tip: use {.code nfhs5_domain(con, {.val {matched_domains[1]}})} to get a tbl that is ready for analysis."
    )
  }

  res
}


#' Cross-table lazy tbl from variable names
#'
#' Finds the tables that contain the requested variables, selects the correct
#' pre-joined view, and returns a lazy `tbl` with those columns. No join code
#' is necessary.
#'
#' @param con Connection from [nfhs5_connect()].
#' @param variables Character vector of variable names (not case-sensitive).
#'   The function stops if it cannot find a table for a variable.
#' @param extra_vars More variables to include in the SELECT, if they are
#'   available (default: `caseid`, `v024`, `v025`). If the view does not have
#'   one of them, the function skips it and gives a warning.
#' @param table Table or pre-joined view to use, if more than one table or
#'   view contains the requested variables.
#'
#' @return Lazy `tbl_dbi` with the requested columns.
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs5.data_dir"))
#' con <- nfhs5_connect()
#' # Child stunting and mother anemia, joined through mother_child
#' nfhs5_cross(con, c("hw70", "v457"), table = "mother_child") |>
#'   dplyr::filter(!is.na(hw70), !is.na(v457)) |>
#'   head(5) |>
#'   dplyr::collect()
#'
#' # v024 is in more than one table. Select one table
#' nfhs5_cross(con, "v024", table = "individual")
#' nfhs5_disconnect(con)
nfhs5_cross <- function(con, variables, extra_vars = c("caseid", "v024", "v025"),
                        table = NULL) {
  resolved <- .resolve_view(con, variables, preferred_table = table)

  switch(resolved$status,
    empty = cli::cli_abort("Supply at least one variable name in {.arg variables}."),
    unresolved = cli::cli_abort(c(
      "x" = "Variable{?s} not found in labels.duckdb: {.val {resolved$unresolved}}",
      "i" = "Use {.fn nfhs5_find} to examine the spelling."
    )),
    invalid_table = cli::cli_abort(c(
      "x" = "{.arg table} {.val {resolved$invalid_table}} is not available or does not contain all the requested variables: {.val {variables}}",
      "i" = "Data tables: {.val {nfhs5_tables(con)}}. Pre-joined views: {.val {nfhs5_views(con)}}."
    )),
    ambiguous = cli::cli_abort(c(
      "x" = "More than one table or view contains the variables {.val {variables}}: {.val {resolved$ambiguous}}",
      "i" = "Give {.arg table} to select one."
    )),
    no_covering_view = cli::cli_abort(c(
      "x" = "Cannot find one view or table that contains all the variables: {.val {variables}}",
      "i" = "Use {.fn nfhs5_find} to find the tables that contain those variables."
    )),
    resolved = NULL
  )

  view_name <- resolved$view
  lazy <- .nfhs5_tbl(con, view_name)
  available_cols <- colnames(lazy)

  requested_lower <- tolower(variables)
  missing_requested <- setdiff(requested_lower, available_cols)
  if (length(missing_requested) > 0) {
    cli::cli_abort(c(
      "x" = "The selected view {.val {view_name}} does not show: {.val {missing_requested}}",
      "i" = "Pre-joined views remove the duplicate ID columns of the right table. Use {.arg table} to select a table."
    ))
  }

  all_vars <- unique(c(requested_lower, tolower(extra_vars)))
  select_cols <- all_vars[all_vars %in% available_cols]
  missing_extra <- setdiff(tolower(extra_vars), available_cols)
  if (length(missing_extra) > 0) {
    cli::cli_warn("{.arg extra_vars} not found in view {.val {view_name}}. Skipped: {.val {missing_extra}}")
  }

  dplyr::select(lazy, dplyr::all_of(select_cols))
}
