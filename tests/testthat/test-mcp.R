# 10 respondents: 8 in state 1, 2 in state 2 (a deliberately small cell for
# suppression tests). v458 = 2 * v191 exactly, for a clean r = 1 correlation.
.mcp_test_con <- function(.local_envir = parent.frame()) {
  rows <- data.frame(
    caseid = paste0("c", 1:10),
    v024   = c(rep(1, 8), rep(2, 2)),
    sdist  = 101L,
    v025   = 1L,
    v190   = 1L,
    v005   = 1000000L,
    v021   = 1:10,
    v022   = 1L,
    v191   = 1:10,
    v457   = c(1, 4, 1, 4, 1, 4, 1, 4, 2, 2), # state 1: 4/8 anaemic; state 2: 2/2 anaemic
    v458   = (1:10) * 2
  )
  # sprintf() is already vectorized over the columns; no row-wise apply() needed
  values_sql <- paste(
    sprintf(
      "('%s',%s,%s,%s,%s,%s,%s,%s,%s,%s,%s)",
      rows$caseid, rows$v024, rows$sdist, rows$v025, rows$v190, rows$v005,
      rows$v021, rows$v022, rows$v191, rows$v457, rows$v458
    ),
    collapse = ",\n"
  )
  select_sql <- sprintf(
    "SELECT * FROM (VALUES\n%s\n) AS t(caseid, v024, sdist, v025, v190, v005, v021, v022, v191, v457, v458)",
    values_sql
  )
  .nfhs5_bare_con(
    select_sql,
    var_labels = data.frame(
      table_name = "individual", variable = c("v024", "v457"),
      variable_label = c("State", "Anaemia level")
    ),
    val_labels = data.frame(
      table_name = "individual", variable = "v024",
      value = c(1, 2), label = c("Andhra Pradesh", "Assam")
    ),
    .local_envir = .local_envir
  )
}


# State 1: districts 11, 12 (n = 20 each), district 13 (n = 2, small).
# State 2: districts 21 (n = 20), district 22 (n = 2, small).
# Two small districts nationally, each in a different state: a global
# check misses this, a per-state one catches it.
.mcp_district_test_con <- function(.local_envir = parent.frame()) {
  spec <- list(`1` = c(`11` = 20L, `12` = 20L, `13` = 2L), `2` = c(`21` = 20L, `22` = 2L))
  rows <- do.call(rbind, unlist(lapply(names(spec), function(v024) {
    lapply(names(spec[[v024]]), function(sdist) {
      n <- spec[[v024]][[sdist]]
      data.frame(v024 = as.integer(v024), sdist = as.integer(sdist))[rep(1, n), ]
    })
  }), recursive = FALSE))
  row.names(rows) <- NULL
  rows$caseid <- sprintf("c%03d", seq_len(nrow(rows)))
  rows$v025 <- 1L
  rows$v005 <- 1000000L
  rows$v021 <- seq_len(nrow(rows))
  rows$v022 <- 1L
  rows$v190 <- 1L
  rows$v191 <- seq_len(nrow(rows))

  values_sql <- paste(
    sprintf(
      "('%s',%s,%s,%s,%s,%s,%s,%s,%s)",
      rows$caseid, rows$v024, rows$sdist, rows$v025, rows$v005, rows$v021, rows$v022, rows$v190, rows$v191
    ),
    collapse = ",\n"
  )
  select_sql <- sprintf(
    "SELECT * FROM (VALUES\n%s\n) AS t(caseid, v024, sdist, v025, v005, v021, v022, v190, v191)",
    values_sql
  )
  .nfhs5_bare_con(select_sql, .local_envir = .local_envir)
}


test_that("district grouping scopes secondary suppression to each state, not the whole result", {
  con <- .mcp_district_test_con()
  withr::local_options(nfhs5.mcp.min_cell_n = 5)

  by_district <- nfhs5_mcp_summary_stats(con, "wealth", "v191", group_var = "sdist")
  expect_setequal(names(by_district), c("v024", "sdist", "n", "mean_unweighted", "mean_weighted", "note"))

  state1 <- by_district[by_district$v024 == 1, ]
  state2 <- by_district[by_district$v024 == 2, ]

  # State 1: district 13 is the only primary-small one; hiding just it would
  # be recoverable from the state-1 total, so a second district is suppressed too.
  expect_equal(sum(is.na(state1$n)), 2L)
  expect_true(is.na(state1$n[state1$sdist == 13]))

  # State 2: both districts end up hidden; with only one sibling, that
  # sibling is the next-smallest survivor.
  expect_true(all(is.na(state2$n)))
})


test_that("district grouping never recovers a hidden district by subtracting the state total", {
  con <- .mcp_district_test_con()
  withr::local_options(nfhs5.mcp.min_cell_n = 5)

  by_district <- nfhs5_mcp_summary_stats(con, "wealth", "v191", group_var = "sdist")
  state1_total <- nfhs5_mcp_summary_stats(con, "wealth", "v191", state_code = 1)

  state1 <- by_district[by_district$v024 == 1, ]
  shown <- state1[!is.na(state1$n), ]

  # Two rows hidden here, not one, so state1_total$n - sum(shown$n) can no
  # longer isolate a single district's true n and mean.
  expect_lt(nrow(shown), nrow(state1) - 1L)
})


test_that("blocked vars are never selectable, as outcome or group_var", {
  for (d in nfhs5_domains()) {
    expect_true(all(!.NFHS5_MCP_BLOCKED_VARS %in% .nfhs5_mcp_domain_vars(d, "vars")))
    expect_true(all(!.NFHS5_MCP_BLOCKED_VARS %in% .nfhs5_mcp_domain_vars(d, "decode_vars")))
  }
})


test_that("nfhs5_mcp_list_domains excludes identifiers and design columns", {
  listed <- nfhs5_mcp_list_domains()
  expect_true(all(nfhs5_domains() %in% listed$domain))
  expect_false(any(grepl("caseid|v005|v021|v022", listed$variables)))
})


test_that("nfhs5_mcp_list_variables reports groupable vars and labels", {
  con <- .mcp_test_con()
  vars <- nfhs5_mcp_list_variables("anemia", con = con)
  expect_true(vars$groupable[vars$variable == "v457"])
  expect_false(vars$groupable[vars$variable == "v191"])
  expect_equal(vars$label[vars$variable == "v457"], "Anaemia level")
  expect_error(nfhs5_mcp_list_variables("not_a_domain"), "Unknown domain")
})


test_that("nfhs5_mcp_list_states lists the harmonised state names", {
  states <- nfhs5_mcp_list_states()
  expect_equal(nrow(states), 36)
  expect_equal(states$state_name[states$state_code %in% c(1, 7)], c("Jammu & Kashmir", "Delhi"))
})


test_that("nfhs5_mcp_summary_stats computes weighted/unweighted means in DuckDB", {
  con <- .mcp_test_con()
  withr::local_options(nfhs5.mcp.min_cell_n = 1) # this fixture has 10 rows total
  overall <- nfhs5_mcp_summary_stats(con, "anemia", "v191")
  expect_equal(overall$n, 10L)
  expect_equal(overall$mean_unweighted, 5.5)
  expect_equal(overall$mean_weighted, 5.5) # constant weight: weighted == unweighted

  by_state <- nfhs5_mcp_summary_stats(con, "anemia", "v191", group_var = "v024")
  expect_equal(by_state$mean_unweighted[by_state$v024 == 1], 4.5)
  expect_equal(by_state$mean_unweighted[by_state$v024 == 2], 9.5)
})


test_that("nfhs5_mcp_summary_stats suppresses cells below min_cell_n", {
  con <- .mcp_test_con()
  withr::local_options(nfhs5.mcp.min_cell_n = 3)

  by_state <- nfhs5_mcp_summary_stats(con, "anemia", "v191", group_var = "v024")
  state2 <- by_state[by_state$v024 == 2, ]
  state1 <- by_state[by_state$v024 == 1, ]

  expect_true(is.na(state2$mean_unweighted))
  expect_true(is.na(state2$n))
  expect_match(state2$note, "suppressed")
  # state1 (n = 8) is suppressed too: leaving it alone would let state2 be
  # recovered by subtraction from an ungrouped total.
  expect_true(is.na(state1$mean_unweighted))
  expect_true(is.na(state1$n))
  expect_match(state1$note, "subtraction")
})


test_that("secondary suppression closes the differencing attack: total - shown groups no longer recovers a hidden cell", {
  con <- .mcp_test_con()
  withr::local_options(nfhs5.mcp.min_cell_n = 3)

  overall <- nfhs5_mcp_summary_stats(con, "anemia", "v191")
  by_state <- nfhs5_mcp_summary_stats(con, "anemia", "v191", group_var = "v024")

  # by_state is fully suppressed, so subtracting it from overall no longer
  # recovers state2 (true n = 2, mean = 9.5).
  expect_false(is.na(overall$n)) # the national total itself is fine (n = 10 >= 3)
  expect_true(all(is.na(by_state$n)))
  expect_true(all(is.na(by_state$mean_unweighted)))
})


test_that("nfhs5_mcp_summary_stats rejects blocked and unknown variables", {
  con <- .mcp_test_con()
  expect_error(nfhs5_mcp_summary_stats(con, "anemia", "v005"), "not a permitted")
  expect_error(nfhs5_mcp_summary_stats(con, "anemia", "v191", group_var = "v191"), "not a permitted")
  expect_error(nfhs5_mcp_summary_stats(con, "not_a_domain", "v191"), "Unknown domain")
})


test_that("nfhs5_mcp_summary_stats state_code filters to one state", {
  con <- .mcp_test_con()
  withr::local_options(nfhs5.mcp.min_cell_n = 1)
  state1 <- nfhs5_mcp_summary_stats(con, "anemia", "v191", state_code = 1)
  expect_equal(state1$n, 8L)
  expect_equal(state1$mean_unweighted, 4.5)
  for (none in list(NULL, NA, "")) {
    expect_equal(nfhs5_mcp_summary_stats(con, "anemia", "v191", state_code = none)$n, 10L)
  }
})


test_that("nfhs5_mcp_proportion computes weighted share matching a condition", {
  con <- .mcp_test_con()
  withr::local_options(nfhs5.mcp.min_cell_n = 1)
  overall <- nfhs5_mcp_proportion(con, "anemia", "v457", op = "in", value = "1,2,3")
  expect_equal(overall$n, 10L)
  expect_equal(overall$pct_unweighted, 60) # 6 of 10 anaemic

  # state2 is 100% anaemic: a homogeneous group reveals every member's
  # status, so it's suppressed regardless of threshold, pulling state1 in too.
  by_state <- nfhs5_mcp_proportion(con, "anemia", "v457", op = "in", value = "1,2,3", group_var = "v024")
  expect_true(all(is.na(by_state$pct_unweighted)))
})


test_that("nfhs5_mcp_proportion rejects op='eq' on a non-categorical variable", {
  con <- .mcp_test_con()
  expect_error(
    nfhs5_mcp_proportion(con, "anemia", "v191", op = "eq", value = "7"),
    "coded/categorical"
  )
  # threshold ops remain fine on the same continuous variable
  withr::local_options(nfhs5.mcp.min_cell_n = 1)
  expect_no_error(nfhs5_mcp_proportion(con, "anemia", "v191", op = "lt", value = "5"))
})


test_that("nfhs5_mcp_proportion suppresses a rare match count even when the group n is large", {
  con <- .mcp_test_con()
  withr::local_options(nfhs5.mcp.min_cell_n = 3)

  # v457 == 2 matches 2 of 10 (both state2); n = 10 clears the threshold
  # but the match count (2) does not.
  rare <- nfhs5_mcp_proportion(con, "anemia", "v457", op = "eq", value = "2")
  expect_true(is.na(rare$pct_unweighted))
  expect_match(rare$note, "suppressed")

  # v457 %in% 1,2,3 matches 6 of 10; both sides (6 and 4) clear the threshold
  common <- nfhs5_mcp_proportion(con, "anemia", "v457", op = "in", value = "1,2,3")
  expect_false(is.na(common$pct_unweighted))
})


test_that("nfhs5_mcp_correlation computes r via DuckDB's CORR(), never collecting rows", {
  con <- .mcp_test_con()
  withr::local_options(nfhs5.mcp.min_cell_n = 1)
  res <- nfhs5_mcp_correlation(con, "anemia", "v191", "v458")
  expect_equal(res$n, 10L)
  expect_equal(round(res$r, 6), 1) # v458 = 2 * v191 exactly
})
