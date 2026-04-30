# Curated domain variable registry.
# Each entry names: which view to query, which vars to SELECT, which vars to decode.
# Variable lists validated against actual parquet column names as of NFHS5 (2019-21).
#
# v005 (weight), v021 (PSU), v022 (stratum) are included in every domain so
# that nfhs5_svydesign() works on any domain result without extra selects.
NFHS5_DOMAINS <- list(
  nutrition = list(
    view = "mother_child",
    decode_table = "individual",
    vars = c(
      "caseid", "v024", "sdist", "v025", "v190", # state, district, residence, wealth
      "v005", "v021", "v022", # survey design
      "v457", # mother anemia level
      "v445", # mother BMI (x100)
      "hw5", "hw8", "hw11", # stunting, underweight, wasting (SD x100)
      "hw70", "hw71", "hw72"
    ),
    decode_vars = c("v024", "sdist", "v025", "v190", "v457")
  ),
  anemia = list(
    view = "individual",
    decode_table = "individual",
    vars = c(
      "caseid", "v024", "sdist", "v025", "v190",
      "v005", "v021", "v022", # survey design
      "v191", # continuous wealth factor score
      "v457", "v458" # anemia level + referral
    ),
    decode_vars = c("v024", "sdist", "v025", "v190", "v457")
  ),
  reproductive_health = list(
    view = "individual",
    decode_table = "individual",
    vars = c(
      "caseid", "v024", "sdist", "v025", "v190",
      "v005", "v021", "v022", # survey design
      "v012", # current age
      "v201", # children ever born
      "v312", # current contraceptive method
      "v302", # ever used contraception
      "v228", # had terminated pregnancy
      "v213", # currently pregnant
      "v626a" # unmet need for contraception (definition 3)
    ),
    decode_vars = c("v024", "sdist", "v025", "v190", "v312")
  ),
  education = list(
    view = "individual",
    decode_table = "individual",
    vars = c(
      "caseid", "v024", "sdist", "v025", "v190",
      "v005", "v021", "v022", # survey design
      "v106", "v107", # education level + highest year
      "v133" # education in single years
    ),
    decode_vars = c("v024", "sdist", "v025", "v190", "v106")
  ),
  wealth = list(
    view = "individual",
    decode_table = "individual",
    vars = c(
      "caseid", "v024", "sdist", "v025",
      "v005", "v021", "v022", # survey design
      "v190", "v191" # wealth index + factor score
    ),
    decode_vars = c("v024", "sdist", "v025", "v190")
  ),
  marriage = list(
    view = "individual",
    decode_table = "individual",
    vars = c(
      "caseid", "v024", "sdist", "v025", "v190",
      "v005", "v021", "v022", # survey design
      "v501", # marital status
      "v511", # age at first cohabitation (years)
      "v508", # date of first cohabitation (CMC)
      "v011", # woman's date of birth (CMC)
      "v012" # current age
    ),
    decode_vars = c("v024", "sdist", "v025", "v190", "v501")
  ),
  births = list(
    view = "births",
    decode_table = "births",
    vars = c(
      "caseid", "v024", "sdist", "v025", "v190", # geography + wealth
      "v005", "v021", "v022", # survey design
      "bord", # birth order (chronological, 1=first born)
      "b4", # sex of child (1=male, 2=female)
      "b3", # date of birth (CMC - use nfhs5_cmc_*())
      "b5", # child is alive (1=yes, 0=no)
      "b7" # age at death in months (if applicable)
    ),
    decode_vars = c("v024", "sdist", "v025", "v190", "b4", "b5")
  )
)


#' List available research domains
#'
#' @return Character vector of domain names.
#' @export
#'
#' @examples
#' \dontrun{
#' nfhs5_domains()
#' }
nfhs5_domains <- function() {
  names(NFHS5_DOMAINS)
}


#' Get a pre-selected variable set for a research domain
#'
#' Returns a tbl with the key variables for a topic area. `decode = TRUE`
#' (default) collects and adds `_label` columns for factor variables.
#' `decode = FALSE` returns a lazy `tbl_dbi` for grouped summaries where you
#' want DuckDB to do the aggregation before collecting.
#'
#' Every domain includes the three survey design variables (`v005`, `v021`,
#' `v022`) so you can pass the result directly to [nfhs5_svydesign()].
#'
#' @param con Connection from [nfhs5_connect()].
#' @param domain One of [nfhs5_domains()].
#' @param decode If `TRUE`, collects and decodes factor variables. If `FALSE`,
#'   returns a lazy `tbl_dbi` with raw numeric codes.
#'
#' @return `decode = FALSE`: lazy `tbl_dbi`. `decode = TRUE`: in-memory tibble
#'   with `_label` columns. For grouped summaries, use `decode = FALSE` and
#'   call [nfhs5_decode()] after `collect()`.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Weighted anemia prevalence
#' anemia <- nfhs5_domain(con, "anemia", decode = FALSE) |>
#'   dplyr::filter(v457 %in% 1:4) |>
#'   dplyr::collect() |>
#'   dplyr::mutate(anemic = as.integer(v457 < 4L))
#'
#' design <- nfhs5_svydesign(anemia)
#' survey::svymean(~anemic, design)
#'
#' # Stunting rate by mother's anemia status
#' nfhs5_domain(con, "nutrition", decode = FALSE) |>
#'   dplyr::filter(!is.na(hw5), !is.na(v457)) |>
#'   dplyr::group_by(v457) |>
#'   dplyr::summarise(pct_stunted = mean(as.integer(hw5 < -200L), na.rm = TRUE)) |>
#'   dplyr::collect() |>
#'   nfhs5_decode(con, v457, table = "individual")
#' }
nfhs5_domain <- function(con, domain, decode = TRUE) {
  if (!domain %in% names(NFHS5_DOMAINS)) {
    cli::cli_abort(c(
      "x" = "Unknown domain {.val {domain}}.",
      "i" = "Available: {.val {nfhs5_domains()}}"
    ))
  }

  spec <- NFHS5_DOMAINS[[domain]]
  lazy <- dplyr::tbl(con, spec$view)
  avail <- colnames(lazy)
  sel_vars <- spec$vars[spec$vars %in% avail]
  missing <- spec$vars[!spec$vars %in% avail]

  if (length(missing) > 0) {
    cli::cli_warn("Domain {.val {domain}}: variables not found and skipped: {.val {missing}}")
  }

  lazy <- dplyr::select(lazy, dplyr::all_of(sel_vars))

  if (!decode) {
    return(lazy)
  }

  df <- dplyr::collect(lazy)
  for (v in spec$decode_vars) {
    if (v %in% names(df)) {
      df <- nfhs5_decode(df, con, !!rlang::sym(v), table = spec$decode_table)
    }
  }
  df
}
