NFHS5_DOMAINS <- list(
  nutrition = list(
    view = "mother_child",
    decode_table = "individual",
    vars = c(
      "caseid", "v024", "sdist", "v025", "v190", # state, district, residence, wealth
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
      "v190", "v191" # wealth index + factor score
    ),
    decode_vars = c("v024", "sdist", "v025", "v190")
  ),
  marriage = list(
    view = "individual",
    decode_table = "individual",
    vars = c(
      "caseid", "v024", "sdist", "v025", "v190",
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
#' nfhs5_domains()
nfhs5_domains <- function() {
  names(NFHS5_DOMAINS)
}


.check_domain <- function(domain, hint = "Available: {.val {nfhs5_domains()}}") {
  .check_scalar_string(domain, "domain")
  if (!domain %in% names(NFHS5_DOMAINS)) {
    cli::cli_abort(c("x" = "Unknown domain {.val {domain}}.", "i" = hint), call = rlang::caller_env())
  }
}


#' Get a pre-selected variable set for a research domain
#'
#' Gives a lazy tbl with the primary variables for a topic. `decode = TRUE`
#' collects the data and adds `_label` columns for factor variables.
#' `decode = FALSE` gives a lazy `tbl_dbi`. Use it for group summaries that
#' DuckDB must calculate before you collect the data.
#'
#' Each domain includes the three survey design variables (`v005`, `v021`,
#' `v022`). Thus, you can give the result directly to [nfhs5_svydesign()].
#'
#' @param con Connection from [nfhs5_connect()].
#' @param domain One of [nfhs5_domains()].
#' @param decode If `TRUE`, the function collects the data and decodes factor
#'   variables. The default gives a lazy `tbl_dbi` with raw numeric codes.
#'
#' @return `decode = FALSE`: lazy `tbl_dbi`. `decode = TRUE`: in-memory tibble
#'   with `_label` columns. For group summaries, use `decode = FALSE` and
#'   use [nfhs5_decode()] after `collect()`.
#'
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs5.data_dir"))
#' con <- nfhs5_connect()
#' # Weighted anemia prevalence
#' anemia <- nfhs5_domain(con, "anemia", decode = FALSE) |>
#'   dplyr::filter(v457 %in% 1:4) |>
#'   dplyr::collect() |>
#'   dplyr::mutate(anemic = nfhs5_anemic(v457))
#'
#' # Stunting rate by anemia status of the mother
#' nfhs5_domain(con, "nutrition", decode = FALSE) |>
#'   dplyr::filter(!is.na(hw70), !is.na(v457)) |>
#'   dplyr::group_by(v457) |>
#'   dplyr::summarise(pct_stunted = mean(as.integer(hw70 < -200L), na.rm = TRUE)) |>
#'   dplyr::collect() |>
#'   nfhs5_decode(con, v457, table = "individual")
#' nfhs5_disconnect(con)
nfhs5_domain <- function(con, domain, decode = FALSE) {
  .check_domain(domain)

  spec <- NFHS5_DOMAINS[[domain]]
  avail <- .nfhs5_fields(con, spec$view)
  lazy <- .nfhs5_tbl(con, spec$view)
  vars <- c(spec$vars, .NFHS5_DESIGN_COLS)
  sel_vars <- vars[vars %in% avail]
  missing <- vars[!vars %in% avail]

  required <- unique(c(.NFHS5_DESIGN_COLS, spec$decode_vars))
  missing_required <- intersect(missing, required)
  if (length(missing_required) > 0) {
    cli::cli_abort(c(
      "x" = "Domain {.val {domain}}: required column{?s} not in view {.val {spec$view}}: {.val {missing_required}}",
      "i" = "Survey design columns and decode targets must be present. Build the data again or use a different view."
    ))
  }

  missing_optional <- setdiff(missing, required)
  if (length(missing_optional) > 0) {
    cli::cli_warn("Domain {.val {domain}}: these optional variables are not available and are not in the result: {.val {missing_optional}}")
  }

  lazy <- dplyr::select(lazy, dplyr::all_of(sel_vars))

  if (!decode) {
    return(lazy)
  }

  for (v in spec$decode_vars) {
    if (v %in% sel_vars) {
      lazy <- nfhs5_decode(lazy, con, !!rlang::sym(v), table = spec$decode_table)
    }
  }
  dplyr::collect(lazy)
}
