# Internal: build the WHERE clause and params list for variable queries.
# Returns list(where = "...", params = list(...)).
.var_filter <- function(variable, table) {
  where <- "variable = ?"
  params <- list(tolower(variable))
  if (!is.null(table)) {
    where <- paste0(where, " AND table_name = ?")
    params <- c(params, list(table))
  }
  list(where = where, params = params)
}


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
  f <- .var_filter(variable, table)
  q <- paste(
    "SELECT table_name, variable, variable_label",
    "FROM labels.meta_variable_labels WHERE", f$where
  )
  tibble::as_tibble(DBI::dbGetQuery(con, q, params = f$params))
}


#' Look up value labels for a variable
#'
#' @param con Connection from [nfhs5_connect()].
#' @param variable Variable name (case-insensitive).
#' @param table Optional table name filter.
#' @param as_vector If `TRUE`, returns a named character vector
#'   (`c("1" = "Urban", "2" = "Rural")`). Useful for quick lookups.
#'
#' @return A tibble with columns `value` and `label`, or a named character
#'   vector if `as_vector = TRUE`.
#' @export
#'
#' @examples
#' \dontrun{
#' nfhs5_val_labels(con, "v025") # tibble
#' nfhs5_val_labels(con, "v025", as_vector = TRUE) # named vector
#' }
nfhs5_val_labels <- function(con, variable, table = NULL, as_vector = FALSE) {
  f <- .var_filter(variable, table)
  q <- paste(
    "SELECT DISTINCT value, label FROM labels.meta_value_labels WHERE",
    f$where, "ORDER BY value"
  )
  res <- DBI::dbGetQuery(con, q, params = f$params)
  if (as_vector) {
    return(stats::setNames(res$label, as.character(res$value)))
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
  var_str <- rlang::as_name(rlang::enquo(variable))
  lbl_vec <- nfhs5_val_labels(con, var_str, table = table, as_vector = TRUE)
  new_col <- paste0(var_str, suffix)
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
  like_pat <- paste0("%", pattern, "%")
  where <- "(variable_label ILIKE ? OR variable ILIKE ?)"
  params <- list(like_pat, like_pat)
  order <- "table_name, variable"

  if (!is.null(table)) {
    where <- paste0("table_name = ? AND ", where)
    params <- c(list(table), params)
    order <- "variable"
  }

  q <- sprintf(
    "SELECT table_name, variable, variable_label
     FROM labels.meta_variable_labels
     WHERE %s ORDER BY %s",
    where, order
  )
  tibble::as_tibble(DBI::dbGetQuery(con, q, params = params))
}
