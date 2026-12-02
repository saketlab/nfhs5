# one row for each indicator: name, topic, fact sheet label, reproduction status, note
.nfhs5_fs_meta <- function() .nfhs5_extdata_csv("factsheet_indicators.csv", na.strings = "")

.nfhs5_fs_lookup <- function(ids, field) {
  meta <- .nfhs5_fs_meta()
  meta[[field]][match(ids, meta$indicator)]
}

.nfhs5_fs_resolve <- function(indicators) {
  if (is.null(indicators)) {
    return(NULL)
  }
  if (is.numeric(indicators)) {
    return(as.numeric(indicators))
  }
  meta <- .nfhs5_fs_meta()
  ids <- as.numeric(meta$indicator[match(indicators, meta$name)])
  bad <- indicators[is.na(ids)]
  if (length(bad)) {
    close <- meta$name[apply(utils::adist(bad, meta$name), 1, which.min)]
    cli::cli_abort(c(
      "x" = "Unknown indicator{?s}: {.val {bad}}.",
      "i" = "Did you mean {.val {close}}? Refer to {.fn nfhs5_factsheet_indicators}."
    ))
  }
  ids
}

# definitions of the requested indicators (all when NULL)
.nfhs5_fs_select <- function(indicators = NULL) {
  defs <- .nfhs5_fs_defs()
  ids <- .nfhs5_fs_resolve(indicators)
  if (is.null(ids)) {
    return(defs)
  }
  unknown <- setdiff(ids, as.numeric(names(defs)))
  if (length(unknown)) {
    hints <- character()
    if (any(unknown %in% c(22, 24))) {
      hints <- c(hints, "i" = "Indicators 22 (TFR) and 24 (adolescent fertility) are period rates. Use {.fn nfhs5_fertility}.")
    }
    if (any(unknown %in% c(25, 26, 27))) {
      hints <- c(hints, "i" = "Indicators 25-27 (NNMR, IMR, U5MR) are period mortality rates. Use {.fn nfhs5_child_mortality}.")
    }
    cli::cli_abort(c(
      "x" = "Indicator{?s} that {.fn nfhs5_factsheet} does not calculate: {.val {unknown}}.",
      hints,
      "i" = "Refer to {.fn nfhs5_factsheet_indicators}."
    ), call = rlang::caller_env())
  }
  structure(defs[as.character(ids)], derived = attr(defs, "derived"))
}

# simple descriptions of frequent conventions. identical() finds the match.
.NFHS5_FS_TERMS <- list(
  list(quote(hv103 == 1), "slept in the household last night (de facto population)"),
  list(quote(hv102 == 1), "usual resident of the household (de jure population)"),
  list(quote(b5 == 1), "child is alive"),
  list(quote(bidx == 1), "last birth"),
  list(quote(b9 == 0), "child lives with the mother"),
  list(quote(m4 == 95), "still breastfed"),
  list(quote(m4 != 95), "not breastfed"),
  list(quote(v502 == 1), "currently married"),
  list(quote(v502 > 0), "ever married"),
  list(quote(v213 == 1), "pregnant"),
  list(quote(v213 != 1), "not pregnant"),
  list(quote(v044 == 1), "selected for, and completed, the domestic violence module"),
  list(quote(hv105 >= 15 & hv105 != 98), "age 15 or older, age known"),
  list(quote(m15 >= 20 & m15 <= 33), "birth in a health facility"),
  list(quote(m15 >= 20 & m15 <= 27), "birth in a public health facility"),
  list(quote(m15 >= 30 & m15 <= 33), "birth in a private health facility"),
  list(quote(m15 >= 10 & m15 <= 13), "birth at home"),
  list(quote(m15 >= 11 & m15 <= 13), "birth at home"),
  list(quote(hc70 < 9996), "has a valid height-for-age measurement"),
  list(quote(hc71 < 9996), "has a valid weight-for-age measurement"),
  list(quote(hc72 < 9996), "has a valid weight-for-height measurement"),
  list(quote(!cost_dont_know), "an answer for each cost item (no \"don't know\")"),
  list(quote(solid_feeds + milk_feeds >= 4), "a minimum of 4 milk or solid feeds in total"),
  list(quote(hc70 < -200), "height-for-age z-score less than -2 (hc70 is the z-score x 100)"),
  list(quote(hc71 < -200), "weight-for-age z-score less than -2 (hc71 is the z-score x 100)"),
  list(quote(hc72 < -200), "weight-for-height z-score less than -2 (hc72 is the z-score x 100)"),
  list(quote(hc72 < -300), "weight-for-height z-score less than -3 (hc72 is the z-score x 100)"),
  list(quote(hc72 > 200), "weight-for-height z-score more than +2 (hc72 is the z-score x 100)")
)

.nfhs5_fs_term <- function(e) {
  for (t in .NFHS5_FS_TERMS) {
    if (identical(e, t[[1]])) {
      return(t[[2]])
    }
  }
  NA_character_
}
