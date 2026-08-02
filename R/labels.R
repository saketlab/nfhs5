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
#' Adds a character column next to a coded numeric column. Works on both
#' in-memory data frames and lazy `tbl_dbi` objects. When the input is lazy
#' the decoding is performed as a DuckDB LEFT JOIN (no `collect()` needed).
#'
#' @param df A collected data frame **or** a lazy `tbl_dbi` from DuckDB.
#' @param con Connection from [nfhs5_connect()].
#' @param variable Unquoted column name to decode.
#' @param table Table name used to look up the correct value labels.
#' @param suffix Suffix appended to the new column name. Default `"_label"`.
#'
#' @return `df` with an additional `<variable>_label` column. If `df` was lazy,
#'   the result is still lazy.
#' @export
#'
#' @examples
#' \dontrun{
#' # In-memory (existing usage)
#' ind_small <- nfhs5_table(con, "individual") |>
#'   dplyr::select(caseid, v025) |>
#'   dplyr::collect()
#' nfhs5_decode(ind_small, con, v025, table = "individual")
#'
#' # Lazy (DuckDB-native, no collect needed)
#' nfhs5_table(con, "individual") |>
#'   dplyr::select(caseid, v025) |>
#'   nfhs5_decode(con, v025, table = "individual") |>
#'   head(5) |>
#'   dplyr::collect()
#' }
nfhs5_decode <- function(df, con, variable, table, suffix = "_label") {
  var_str <- rlang::as_name(rlang::enquo(variable))
  new_col <- paste0(var_str, suffix)

  if (inherits(df, "tbl_lazy")) {
    return(.decode_lazy(df, con, var_str, table, new_col))
  }

  lbl_vec <- nfhs5_val_labels(con, var_str, table = table, as_vector = TRUE)
  df[[new_col]] <- lbl_vec[as.character(df[[var_str]])]
  df
}


.decode_lazy <- function(lazy_tbl, con, var_str, table, new_col) {
  labels_tbl <- dplyr::tbl(con, dplyr::sql("SELECT * FROM labels.meta_value_labels")) |>
    dplyr::filter(.data$variable == var_str, .data$table_name == table) |>
    dplyr::select("value", "label") |>
    dplyr::distinct()

  # Unique join-key avoids column collisions across multiple decode calls.
  join_key <- paste0(".decode_key_", var_str)
  labels_tbl <- dplyr::mutate(labels_tbl, !!join_key := .data$value) |>
    dplyr::select(dplyr::all_of(join_key), !!new_col := "label")

  # meta_value_labels.value is DOUBLE; data columns may be INTEGER
  lazy_tbl <- dplyr::mutate(
    lazy_tbl,
    !!join_key := dplyr::sql(paste0("CAST(", var_str, " AS DOUBLE)"))
  )

  result <- dplyr::left_join(lazy_tbl, labels_tbl, by = join_key)
  dplyr::select(result, -dplyr::all_of(join_key))
}


#' Search variable labels by keyword
#'
#' @param con Connection from [nfhs5_connect()].
#' @param pattern Case-insensitive string to search in variable labels.
#' @param table Optional table name filter.
#' @param include_empty Include DHS recode slots India did not field
#'   (labels beginning `na - `, which are 100% missing). Default `FALSE`.
#'
#' @return A tibble of matching variables.
#' @export
#'
#' @examples
#' \dontrun{
#' nfhs5_search_vars(con, "egg")
#' nfhs5_search_vars(con, "education", table = "individual")
#' }
nfhs5_search_vars <- function(con, pattern, table = NULL, include_empty = FALSE) {
  like_pat <- paste0("%", pattern, "%")
  where <- "(variable_label ILIKE ? OR variable ILIKE ?)"
  params <- list(like_pat, like_pat)
  order <- "table_name, variable"

  if (!is.null(table)) {
    where <- paste0("table_name = ? AND ", where)
    params <- c(list(table), params)
    order <- "variable"
  }

  if (!include_empty) where <- paste0(where, " AND ", NA_SLOT_SQL)

  q <- sprintf(
    "SELECT table_name, variable, variable_label
     FROM labels.meta_variable_labels
     WHERE %s ORDER BY %s",
    where, order
  )
  tibble::as_tibble(DBI::dbGetQuery(con, q, params = params))
}


# DHS uses one recode schema for every country. Modules India did not field
# are present but empty, labelled "na - ".
NA_SLOT_SQL <- "variable_label NOT ILIKE 'na - %'"

.na_slot <- function(label) grepl("^na - ", label, ignore.case = TRUE)

.warn_hidden <- function(n, fn) {
  if (n > 0) {
    cli::cli_alert_info(
      "{n} variable{?s} hidden: DHS recode slot{?s} not fielded in India. \\
       Add {.code include_empty = TRUE} to {.fn {fn}} to include them."
    )
  }
}
