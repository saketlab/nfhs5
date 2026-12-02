# Per-round contract for the cross-round functions in bharatversh.
# bharatversh pools these rows, so every nfhsX_harmonize() returns the same columns.


.NFHS5_HARMONIZE <- list(
  household = list(
    view = "household", design = "household",
    vars = c("hv206", "hv201", "hv205", "hv226", "hv270", "hv271"),
    derive = function(df) {
      tibble::tibble(
        electricity = ifelse(df$hv206 %in% c(0, 1), as.integer(df$hv206 == 1), NA_integer_),
        drinking_water_code = as.integer(df$hv201),
        toilet_code = as.integer(df$hv205),
        cooking_fuel_code = as.integer(df$hv226),
        wealth_quintile = as.integer(df$hv270),
        wealth_score = as.numeric(df$hv271)
      )
    }
  ),
  nutrition = list(
    view = "mother_child", design = "individual",
    vars = c("v190", "v445", "hw1", "hw70", "hw71", "hw72"),
    derive = function(df) {
      tibble::tibble(
        age_months = as.integer(df$hw1),
        haz = nfhs5_zscore(df$hw70),
        waz = nfhs5_zscore(df$hw71),
        whz = nfhs5_zscore(df$hw72),
        stunted = nfhs5_zscore_below(df$hw70),
        underweight = nfhs5_zscore_below(df$hw71),
        wasted = nfhs5_zscore_below(df$hw72),
        zscore_ref = "WHO",
        mother_bmi = ifelse(df$v445 > 0 & df$v445 < 9990, as.numeric(df$v445) / 100, NA_real_),
        wealth_quintile = as.integer(df$v190)
      )
    }
  ),
  births = list(
    view = "births", design = "individual",
    vars = c("v008", "v190", "bord", "b3", "b4", "b5", "b7"),
    derive = function(df) {
      age_m <- df$v008 - df$b3
      tibble::tibble(
        birth_order = as.integer(df$bord),
        sex = c("Male", "Female")[match(df$b4, 1:2)],
        male = ifelse(df$b4 %in% 1:2, as.integer(df$b4 == 1), NA_integer_),
        birth_year = as.integer(nfhs5_cmc_year(df$b3)),
        birth_month = as.integer(nfhs5_cmc_month(df$b3)),
        alive = ifelse(df$b5 %in% c(0, 1), as.integer(df$b5 == 1), NA_integer_),
        age_at_death_months = as.numeric(df$b7),
        died_infant = nfhs5_died_before(df$b5, df$b7, age_m, 12L),
        died_under5 = nfhs5_died_before(df$b5, df$b7, age_m, 60L),
        wealth_quintile = as.integer(df$v190)
      )
    }
  ),
  anemia = list(
    view = "individual", design = "individual", vars = c("v012", "v190", "v457"),
    derive = function(df) {
      tibble::tibble(
        age = as.integer(df$v012), anemia_level = as.integer(df$v457),
        anemic = nfhs5_anemic(df$v457), wealth_quintile = as.integer(df$v190)
      )
    }
  ),
  education = list(
    view = "individual", design = "individual", vars = c("v012", "v190", "v106", "v133"),
    derive = function(df) {
      tibble::tibble(
        age = as.integer(df$v012), education_level = as.integer(df$v106),
        schooling_years = as.integer(df$v133),
        secondary_plus = ifelse(df$v106 %in% 0:3, as.integer(df$v106 >= 2), NA_integer_),
        wealth_quintile = as.integer(df$v190)
      )
    }
  ),
  wealth = list(
    view = "individual", design = "individual", vars = c("v012", "v190", "v191"),
    derive = function(df) {
      tibble::tibble(
        age = as.integer(df$v012), wealth_quintile = as.integer(df$v190),
        wealth_score = as.numeric(df$v191)
      )
    }
  ),
  reproductive_health = list(
    view = "individual", design = "individual",
    vars = c("v012", "v190", "v201", "v213", "v313", "v626a"),
    derive = function(df) {
      tibble::tibble(
        age = as.integer(df$v012), children_ever_born = as.integer(df$v201),
        currently_pregnant = ifelse(df$v213 %in% c(0, 1), as.integer(df$v213 == 1), NA_integer_),
        modern_contraception = ifelse(df$v313 %in% 0:3, as.integer(df$v313 == 3), NA_integer_),
        any_contraception = ifelse(df$v313 %in% 0:3, as.integer(df$v313 > 0), NA_integer_),
        unmet_need = ifelse(!is.na(df$v626a), as.integer(df$v626a %in% c(1, 2)), NA_integer_),
        wealth_quintile = as.integer(df$v190)
      )
    }
  ),
  marriage = list(
    view = "individual", design = "individual", vars = c("v012", "v190", "v501", "v511"),
    derive = function(df) {
      tibble::tibble(
        age = as.integer(df$v012), marital_status = as.integer(df$v501),
        age_first_cohabitation = as.integer(df$v511),
        married_before_18 = ifelse(!is.na(df$v511), as.integer(df$v511 < 18), NA_integer_),
        wealth_quintile = as.integer(df$v190)
      )
    }
  )
)


#' Harmonized rows of one domain for cross-round pooling
#'
#' Returns one domain with the column names and 0/1 coding that
#' `nfhs1_harmonize()` to `nfhs5_harmonize()` share. The cross-round
#' functions in the `bharatversh` package (`bharatversh_nfhs_pool()`,
#' `bharatversh_nfhs_compare()`) call it for each round.
#'
#' @param con Connection from [nfhs5_connect()].
#' @param domain One of `"nutrition"`, `"anemia"`, `"education"`, `"wealth"`,
#'   `"reproductive_health"`, `"marriage"`, `"births"`, `"household"`.
#' @return A tibble with `round`, `round_num`, `survey_year`, `state` (NFHS-5
#'   label), `region`, `residence`, `weight` (already divided by `1e6`), `psu`,
#'   `strata` and the domain columns.
#' @examplesIf !is.null(getOption("nfhs5.data_dir"))
#' con <- nfhs5_connect()
#' df <- nfhs5_harmonize(con, "anemia")
#' nfhs5_disconnect(con)
#' @export
nfhs5_harmonize <- function(con, domain = names(.NFHS5_HARMONIZE)) {
  domain <- match.arg(domain)
  spec <- .NFHS5_HARMONIZE[[domain]]
  d <- .NFHS5_DESIGN[[spec$design]][c("state", "res", "weight", "psu", "strata")]
  want <- intersect(c(d, spec$vars), .nfhs5_fields(con, spec$view))
  df <- dplyr::collect(dplyr::select(.nfhs5_tbl(con, spec$view), dplyr::all_of(want)))
  for (v in setdiff(c(d, spec$vars), names(df))) df[[v]] <- rep(NA_real_, nrow(df))

  st <- df[[d[["state"]]]]
  # label the few distinct codes, not every row
  u <- unique(st)
  i <- match(st, u)
  base <- tibble::tibble(
    round = "NFHS-5",
    round_num = 5L,
    survey_year = "2019-21",
    state = nfhs5_state_label(u)[i],
    region = as.character(nfhs5_region(u))[i],
    residence = c("Urban", "Rural")[match(df[[d[["res"]]]], 1:2)],
    weight = as.numeric(df[[d[["weight"]]]]) / .NFHS5_WT_SCALE,
    psu = as.integer(df[[d[["psu"]]]]),
    strata = as.integer(df[[d[["strata"]]]])
  )
  dplyr::bind_cols(base, spec$derive(df))
}
