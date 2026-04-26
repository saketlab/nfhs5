#' Look up the label for a variable
#'
#' @param con Connection from [nfhs5_connect()].
#' @param variable Variable name (case-insensitive), e.g. `"v024"`.
#' @param table Optional table name to disambiguate variables that appear in
#'   multiple tables. If `NULL` returns all matches.
#'
#' @return A tibble with columns `table_name`, `variable`, `variable_label`.
#' @export
#'
#' @examples
#' \dontrun{
#' nfhs5_var_label(con, "v024")
#' nfhs5_var_label(con, "v024", table = "individual")
#' }
nfhs5_var_label <- function(con, variable, table = NULL) {
  q <- sprintf(
    "SELECT table_name, variable, variable_label
     FROM labels.meta_variable_labels
     WHERE variable = '%s'",
    tolower(variable)
  )
  if (!is.null(table)) {
    q <- paste0(q, sprintf(" AND table_name = '%s'", table))
  }
  DBI::dbGetQuery(con, q)
}


#' Look up value labels for a variable
#'
#' @param con Connection from [nfhs5_connect()].
#' @param variable Variable name (case-insensitive).
#' @param table Optional table name filter.
#'
#' @return A tibble with columns `value` and `label`, or a named character
#'   vector if `as_vector = TRUE`.
#' @param as_vector If `TRUE`, returns a named character vector
#'   (`c("1" = "Urban", "2" = "Rural")`). Useful for quick lookups.
#' @export
#'
#' @examples
#' \dontrun{
#' nfhs5_val_labels(con, "v025")               # tibble
#' nfhs5_val_labels(con, "v025", as_vector = TRUE)  # named vector
#' }
nfhs5_val_labels <- function(con, variable, table = NULL, as_vector = FALSE) {
  q <- sprintf(
    "SELECT value, label
     FROM labels.meta_value_labels
     WHERE variable = '%s'",
    tolower(variable)
  )
  if (!is.null(table)) {
    q <- paste0(q, sprintf(" AND table_name = '%s'", table))
  }
  q <- paste0(q, " ORDER BY value")

  res <- DBI::dbGetQuery(con, q)

  if (as_vector) {
    v <- stats::setNames(res$label, as.character(res$value))
    return(v)
  }
  tibble::as_tibble(res)
}


#' Decode a numeric variable to its value labels
#'
#' Adds a character column next to a coded numeric column in a collected
#' data frame.
#'
#' @param df A collected (in-memory) data frame.
#' @param con Connection from [nfhs5_connect()].
#' @param variable Unquoted column name to decode.
#' @param table Table name used to look up the correct value labels.
#' @param suffix Suffix appended to the new column name. Default `"_label"`.
#'
#' @return `df` with an additional `<variable>_label` column.
#' @export
#'
#' @examples
#' \dontrun{
#' ind_small <- nfhs5_table(con, "individual") |>
#'   dplyr::select(caseid, v025) |>
#'   dplyr::collect()
#'
#' nfhs5_decode(ind_small, con, v025, table = "individual")
#' }
nfhs5_decode <- function(df, con, variable, table, suffix = "_label") {
  var_str  <- rlang::as_name(rlang::enquo(variable))
  lbl_vec  <- nfhs5_val_labels(con, var_str, table = table, as_vector = TRUE)
  new_col  <- paste0(var_str, suffix)
  df[[new_col]] <- lbl_vec[as.character(df[[var_str]])]
  df
}


#' Search variable labels by keyword
#'
#' @param con Connection from [nfhs5_connect()].
#' @param pattern Case-insensitive string to search in variable labels.
#' @param table Optional table name filter.
#'
#' @return A tibble of matching variables.
#' @export
#'
#' @examples
#' \dontrun{
#' nfhs5_search_vars(con, "egg")
#' nfhs5_search_vars(con, "education", table = "individual")
#' }
nfhs5_search_vars <- function(con, pattern, table = NULL) {
  q <- sprintf(
    "SELECT table_name, variable, variable_label
     FROM labels.meta_variable_labels
     WHERE lower(variable_label) LIKE lower('%%%s%%')
        OR lower(variable) LIKE lower('%%%s%%')
     ORDER BY table_name, variable",
    pattern, pattern
  )
  if (!is.null(table)) {
    q <- sprintf(
      "SELECT table_name, variable, variable_label
       FROM labels.meta_variable_labels
       WHERE table_name = '%s'
         AND (lower(variable_label) LIKE lower('%%%s%%')
              OR lower(variable) LIKE lower('%%%s%%'))
       ORDER BY variable",
      table, pattern, pattern
    )
  }
  tibble::as_tibble(DBI::dbGetQuery(con, q))
}
