NFHS5_DOMAINS <- list(
  nutrition = list(
    view = "mother_child",
    decode_table = "individual",
    design = "individual",
    category = "Health & nutrition",
    description = "Child stunting, wasting and underweight (WHO/NCHS z-scores) with maternal BMI and anemia.",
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
    design = "individual",
    category = "Health & nutrition",
    description = "Women's hemoglobin-based anemia level, referral status and wealth.",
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
    design = "individual",
    category = "Demography & fertility",
    description = "Contraceptive use, unmet need for family planning, parity and pregnancy status.",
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
    design = "individual",
    category = "Socioeconomic & education",
    description = "Women's educational attainment level, highest year and single years of schooling.",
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
    design = "individual",
    category = "Socioeconomic & education",
    description = "Household wealth quintile and continuous wealth factor score for women.",
    vars = c(
      "caseid", "v024", "sdist", "v025",
      "v190", "v191" # wealth index + factor score
    ),
    decode_vars = c("v024", "sdist", "v025", "v190")
  ),
  marriage = list(
    view = "individual",
    decode_table = "individual",
    design = "individual",
    category = "Demography & fertility",
    description = "Marital status, age at first cohabitation and union timing.",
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
    design = "individual",
    category = "Demography & fertility",
    description = "Full birth history records: birth order, sex, date of birth, survival and age at death.",
    vars = c(
      "caseid", "v024", "sdist", "v025", "v190", # geography + wealth
      "bord", # birth order (chronological, 1=first born)
      "b4", # sex of child (1=male, 2=female)
      "b3", # date of birth (CMC - use nfhs5_cmc_*())
      "b5", # child is alive (1=yes, 0=no)
      "b7" # age at death in months (if applicable)
    ),
    decode_vars = c("v024", "sdist", "v025", "v190", "b4", "b5")
  ),
  household = list(
    view = "household",
    decode_table = "household",
    design = "household",
    category = "Household & living conditions",
    description = "Electricity, drinking water, sanitation, cooking fuel and household wealth index.",
    vars = c(
      "hhid", "hv024", "shdist", "hv025", "hv270", "hv271",
      "hv201", # source of drinking water
      "hv205", # type of toilet facility
      "hv206", # has electricity
      "hv225", # share toilet with other households
      "hv226" # type of cooking fuel
    ),
    decode_vars = c("hv024", "shdist", "hv025", "hv270", "hv201", "hv205", "hv206", "hv226")
  ),
  maternal_health = list(
    view = "children",
    decode_table = "children",
    design = "individual",
    category = "Maternal & child health",
    description = "Antenatal care visits, institutional delivery, C-section, birth weight and postnatal care.",
    vars = c(
      "caseid", "v024", "sdist", "v025", "v190",
      "m2a", "m2b", # prenatal care from doctor / nurse
      "m14", # number of antenatal visits
      "m15", # place of delivery
      "m17", # delivery by caesarean section
      "m18", "m19", # size and weight at birth
      "m45", # iron tablets/syrup during pregnancy
      "m70" # baby postnatal check within 2 months
    ),
    decode_vars = c("v024", "sdist", "v025", "v190", "m15", "m17")
  ),
  child_health = list(
    view = "children",
    decode_table = "children",
    design = "individual",
    category = "Maternal & child health",
    description = "Childhood vaccinations (BCG, DPT, polio, measles), diarrhoea, fever and ARI symptoms.",
    vars = c(
      "caseid", "v024", "sdist", "v025", "v190",
      "b4", "b5",
      "h2", "h3", "h5", "h7", "h9", # BCG, DPT1-3, measles
      "h11", # recent diarrhoea
      "h22", # recent fever
      "h31" # recent cough
    ),
    decode_vars = c("v024", "sdist", "v025", "v190", "b4", "b5", "h11", "h22")
  ),
  empowerment = list(
    view = "individual",
    decode_table = "individual",
    design = "individual",
    category = "Gender & empowerment",
    description = "Women's employment, household decision-making, attitudes toward violence and asset ownership.",
    vars = c(
      "caseid", "v024", "sdist", "v025", "v190",
      "v714", "v731", # currently working / worked in last 12 months
      "v743a", "v743b", "v743d", # decision making: healthcare, purchases, family visits
      "v744a", "v744b", "v744c", "v744d", "v744e", # attitudes toward wife beating
      "v745a", "v745b" # owns a house / land
    ),
    decode_vars = c("v024", "sdist", "v025", "v190", "v714", "v743a", "v745a")
  ),
  domestic_violence = list(
    view = "individual",
    decode_table = "individual",
    design = "individual",
    weight = "d005",
    category = "Gender & empowerment",
    description = "Domestic violence module (use weight = 'd005' in nfhs5_svydesign()).",
    vars = c(
      "caseid", "v024", "sdist", "v025", "v190",
      "v044", # selected and interviewed for domestic violence module
      "d104", # emotional violence
      "d106", # less severe physical violence
      "d107", # severe physical violence
      "d108" # sexual violence
    ),
    decode_vars = c("v024", "sdist", "v025", "v190", "v044", "d104", "d106", "d107", "d108")
  ),
  ncd = list(
    view = "individual",
    decode_table = "individual",
    design = "individual",
    category = "Non-communicable diseases",
    description = "Women's BMI, tobacco use and health insurance coverage.",
    vars = c(
      "caseid", "v024", "sdist", "v025", "v190",
      "v012", "v445",
      "v463aa", "v463ab", "v463z", # tobacco smoking / does not use tobacco
      "v481" # covered by health insurance
    ),
    decode_vars = c("v024", "sdist", "v025", "v190", "v463z", "v481")
  ),
  men = list(
    view = "men",
    decode_table = "men",
    design = "men",
    category = "Men's health & demography",
    description = "Men's education, marriage, employment, tobacco use and health insurance.",
    vars = c(
      "mcaseid", "mv024", "smdist", "mv025", "mv190",
      "mv012", "mv106", "mv133", "mv501", "mv511",
      "mv714", "mv463z", "mv481"
    ),
    decode_vars = c("mv024", "smdist", "mv025", "mv190", "mv106", "mv501", "mv714")
  )
)


# design columns of the domain recode, with the domain weight when it has one
.nfhs5_domain_design <- function(spec) {
  d <- .NFHS5_DESIGN[[spec$design]]
  if (!is.null(spec$weight)) d[["weight"]] <- spec$weight
  d
}

.nfhs5_domain_design_cols <- function(spec) {
  unique(c(unname(.NFHS5_DESIGN[[spec$design]][c("weight", "psu", "strata")]), spec$weight))
}


#' List available research domains
#'
#' @return Character vector of domain names. [nfhs5_domain_info()] describes
#'   them.
#' @seealso [nfhs5_domain_info()], [nfhs5_domain()]
#' @export
#'
#' @examples
#' nfhs5_domains()
nfhs5_domains <- function() {
  names(NFHS5_DOMAINS)
}


#' Describe all research domains and their survey recodes
#'
#' Returns a structured catalog of all ready-made domains in `nfhs5`, grouped
#' by topic category, with the backing table/view, survey recode design,
#' recommended weight column, and number of variables.
#'
#' @return Tibble with columns `domain`, `category`, `description`, `view`,
#'   `recode`, `weight`, `n_vars`.
#' @seealso [nfhs5_domains()], [nfhs5_domain()]
#' @export
#'
#' @examples
#' nfhs5_domain_info()
nfhs5_domain_info <- function() {
  nms <- names(NFHS5_DOMAINS)
  tibble::tibble(
    domain = nms,
    category = unname(vapply(NFHS5_DOMAINS, `[[`, character(1), "category")),
    description = unname(vapply(NFHS5_DOMAINS, `[[`, character(1), "description")),
    view = unname(vapply(NFHS5_DOMAINS, `[[`, character(1), "view")),
    recode = unname(vapply(NFHS5_DOMAINS, `[[`, character(1), "design")),
    weight = unname(vapply(NFHS5_DOMAINS, function(x) .nfhs5_domain_design(x)[["weight"]], character(1))),
    n_vars = unname(vapply(NFHS5_DOMAINS, function(x) length(x$vars), integer(1)))
  )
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
#' Each domain automatically includes the survey design variables for its
#' recode (`v005`/`v021`/`v022` for women/children/births,
#' `hv005`/`hv021`/`hv022` for `household`, `mv005`/`mv021`/`mv022` for `men`,
#' plus `d005` for `domestic_violence`). Thus, you can give the collected
#' result directly to [nfhs5_svydesign()].
#'
#' @param con Connection from [nfhs5_connect()].
#' @param domain One of [nfhs5_domains()]. Run [nfhs5_domain_info()] to browse
#'   domains by category.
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
  .nfhs5_check_con(con, require_labels = isTRUE(decode))

  spec <- NFHS5_DOMAINS[[domain]]
  avail <- .nfhs5_fields(con, spec$view)
  lazy <- .nfhs5_tbl(con, spec$view)
  dcols <- .nfhs5_domain_design_cols(spec)
  vars <- unique(c(spec$vars, dcols))
  sel_vars <- vars[vars %in% avail]
  missing <- vars[!vars %in% avail]

  core_design <- unname(.NFHS5_DESIGN[[spec$design]][c("weight", "psu", "strata")])
  required <- unique(c(core_design, spec$decode_vars))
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
