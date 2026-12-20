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

# plain wording for common definitions, matched with identical()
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

.nfhs5_fs_tokenize <- function(s) {
  toks <- unique(strsplit(gsub("[^a-z0-9]+", " ", tolower(s)), " +")[[1]])
  toks[nzchar(toks)]
}

# similarity of each pair a[i], b[i]
.nfhs5_fs_token_sim <- function(a, b) {
  con <- DBI::dbConnect(.duckdb_drv())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  duckdb::duckdb_register(con, "pairs", data.frame(i = seq_along(a), a = a, b = b))
  DBI::dbGetQuery(con, "
    SELECT CASE
      WHEN a = b THEN 1
      WHEN na >= 4 AND starts_with(b, a) THEN 0.95
      WHEN nb >= 4 AND nb / na >= 0.7 AND starts_with(a, b) THEN 0.92
      WHEN least(na, nb) / greatest(na, nb) < 0.45 THEN 0
      ELSE 0.5 * jaro_winkler_similarity(a, b) + 0.5 * (1 - damerau_levenshtein(a, b) / greatest(na, nb))
    END::DOUBLE AS sim
    FROM (SELECT *, length(a)::DOUBLE AS na, length(b)::DOUBLE AS nb FROM pairs)
    ORDER BY i")$sim
}

.nfhs5_fs_fuzzy_score <- function(query, names_vec, labels_vec, topics_vec) {
  n <- length(names_vec)
  q <- tolower(trimws(query))
  q_toks <- .nfhs5_fs_tokenize(q)
  if (!n || !length(q_toks)) {
    return(numeric(n))
  }
  joined_q <- if (length(q_toks) > 1L) paste(q_toks, collapse = "") else NULL

  nm_l <- tolower(ifelse(is.na(names_vec), "", names_vec))
  lb_l <- tolower(ifelse(is.na(labels_vec), "", labels_vec))
  tp_l <- tolower(ifelse(is.na(topics_vec), "", topics_vec))

  prim_list <- lapply(seq_len(n), function(i) unique(c(.nfhs5_fs_tokenize(nm_l[i]), .nfhs5_fs_tokenize(lb_l[i]))))
  tp_list <- lapply(seq_len(n), function(i) setdiff(.nfhs5_fs_tokenize(tp_l[i]), prim_list[[i]]))
  vocab <- unique(c(unlist(prim_list, use.names = FALSE), unlist(tp_list, use.names = FALSE)))

  all_q <- c(q_toks, joined_q)
  sims <- .nfhs5_fs_token_sim(rep(all_q, each = length(vocab)), rep(vocab, length(all_q)))
  sim <- matrix(sims, nrow = length(vocab), dimnames = list(vocab, NULL))

  out <- numeric(n)
  for (i in seq_len(n)) {
    if (grepl(q, nm_l[i], fixed = TRUE) || grepl(q, lb_l[i], fixed = TRUE)) {
      out[i] <- 1.0
      next
    }
    if (grepl(q, tp_l[i], fixed = TRUE)) {
      out[i] <- 0.96
      next
    }
    pt <- prim_list[[i]]
    tt <- tp_list[[i]]
    best_for <- function(k) {
      sm <- sim[, k]
      b1 <- if (length(pt)) max(sm[pt]) else 0.0
      b2 <- if (length(tt)) 0.94 * max(sm[tt]) else 0.0
      max(b1, b2)
    }
    scores <- vapply(seq_along(q_toks), best_for, numeric(1))
    out[i] <- if (length(q_toks) == 1L) {
      scores[1]
    } else {
      combo <- if (min(scores) < 0.70) min(scores) else mean(scores)
      max(combo, best_for(length(all_q)))
    }
  }
  out
}
