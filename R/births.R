#' Birth history with the sex of the earlier children
#'
#' Gives one row for each birth, with the sex of the child and the number of
#' boys and girls that the mother had before this birth. The calculation runs
#' in DuckDB.
#'
#' The function removes all the births of a mother who had twins (`b0`), or
#' who had a birth of unknown sex (`b4`). For these mothers, the birth order
#' does not give one sex sequence.
#'
#' @param con Connection from [nfhs5_connect()].
#' @return Lazy tbl with all the columns of the `births` table, and also:
#'   * `male`: 1 for a boy, 0 for a girl.
#'   * `prior_boys`, `prior_girls`: the numbers of earlier boys and girls.
#'   * `sequence`: the sexes of the children to this birth, in birth order.
#'     `"FFM"` is two girls, then a boy.
#'   * `last`: `TRUE` for the last birth of the mother.
#' @seealso [nfhs5_birth_sequences()] counts the complete sequences.
#'   [nfhs5_sex_ratio()] changes a proportion of boys to a sex ratio.
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs5.data_dir"))
#' con <- nfhs5_connect()
#' # Proportion of boys among third births after two girls
#' nfhs5_birth_history(con) |>
#'   dplyr::filter(bord == 3, prior_girls == 2) |>
#'   nfhs5_weighted_mean(male)
#' nfhs5_disconnect(con)
nfhs5_birth_history <- function(con) {
  nfhs5_table(con, "births") |>
    dplyr::group_by(.data$caseid) |>
    dplyr::filter(
      max(.data$b0, na.rm = TRUE) == 0,
      all(dplyr::coalesce(.data$b4, 0) %in% c(1, 2), na.rm = TRUE)
    ) |>
    dbplyr::window_order(.data$bord) |>
    dplyr::mutate(
      male = as.integer(.data$b4 == 1),
      prior_boys = cumsum(.data$male) - .data$male,
      prior_girls = .data$bord - 1L - .data$prior_boys,
      sequence = dplyr::sql(
        "string_agg(CASE WHEN b4 = 1 THEN 'M' ELSE 'F' END, '') OVER
         (PARTITION BY caseid ORDER BY bord ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW)"
      ),
      last = .data$bord == max(.data$bord, na.rm = TRUE)
    ) |>
    dplyr::ungroup()
}


#' Sex ratio from a proportion of boys
#'
#' @param p Proportion of boys, from 0 to 1.
#' @return Boys for each 100 girls. The natural value at birth is
#'   approximately 105.
#' @export
#'
#' @examples
#' nfhs5_sex_ratio(0.512)
nfhs5_sex_ratio <- function(p) 100 * p / (1 - p)
