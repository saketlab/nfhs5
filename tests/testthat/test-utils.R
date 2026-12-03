test_that(".check_count rejects fractional and non-finite values", {
  expect_error(.check_count(1.9, "x"), "x")
  expect_error(.check_count(Inf, "x"), "x")
  expect_error(.check_count(-1, "x"), "x")
  expect_equal(.check_count(4, "x"), 4L)
  expect_equal(.check_count(4L, "x"), 4L)
})

test_that(".check_memory_limit rejects malformed size strings", {
  expect_error(.check_memory_limit("0GB"), "memory_limit")
  expect_error(.check_memory_limit(".GB"), "memory_limit")
  expect_error(.check_memory_limit("1..2GB"), "memory_limit")
  expect_equal(.check_memory_limit("512MB"), "512MB")
  expect_equal(.check_memory_limit("0.5GB"), "0.5GB")
})

test_that("nfhs5_anemic recodes DHS anaemia-level codes to a binary indicator", {
  expect_equal(nfhs5_anemic(c(1, 2, 3, 4, 9, NA)), c(1L, 1L, 1L, 0L, NA, NA))
})

test_that("nfhs5_zscore and nfhs5_zscore_below treat >= invalid_from as missing", {
  expect_equal(nfhs5_zscore(c(-150, 250, 9996, 9998, NA)), c(-1.5, 2.5, NA, NA, NA))
  expect_equal(nfhs5_zscore_below(c(-250, -150, 9996, NA)), c(1L, 0L, NA, NA))
  expect_equal(nfhs5_zscore_below(c(-350, -250), cutoff = -3), c(1L, 0L))
})

test_that("nfhs5_title_case capitalizes only the first letter", {
  expect_equal(nfhs5_title_case(c("urban", "rural")), c("Urban", "Rural"))
  expect_equal(nfhs5_title_case("not anemic"), "Not anemic")
  expect_equal(nfhs5_title_case(NA_character_), NA_character_)
})

test_that("CMC helpers treat non-positive or fractional codes as NA with a warning", {
  expect_warning(res <- nfhs5_cmc_year(c(1404, -1, 0, 1.5, NA)), "CMC")
  expect_equal(res, c(2016L, NA, NA, NA, NA))

  expect_warning(res2 <- nfhs5_cmc_month(c(1404, -5)), "CMC")
  expect_equal(res2[1], 12L)
  expect_true(is.na(res2[2]))

  expect_equal(nfhs5_cmc_year(1404), 2016L)
  expect_equal(nfhs5_cmc_month(1405), 1L)
})

test_that("nfhs5_cdc_date and the cdc_date macro give the same date", {
  expect_equal(nfhs5_cdc_date(43719), as.Date("2019-09-11"))
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  .register_cmc_macros(con)
  expect_equal(DBI::dbGetQuery(con, "SELECT cdc_date(43719) AS d")$d, as.Date("2019-09-11"))
})

test_that("nfhs5_birth_sequences validates max_parity but accepts Inf", {
  con <- .nfhs5_test_fixture()
  expect_error(nfhs5_birth_sequences(con, max_parity = 0), "max_parity")
  expect_error(nfhs5_birth_sequences(con, max_parity = 1.5), "max_parity")
  expect_error(nfhs5_birth_sequences(con, max_parity = -1), "max_parity")
  expect_no_error(nfhs5_birth_sequences(con, max_parity = Inf))
})

test_that("nfhs5_birth_sequences drops a mother entirely if any birth has an invalid sex code", {
  .skip_build_deps()
  root <- withr::local_tempdir()
  out <- withr::local_tempdir()
  births <- dplyr::bind_cols(
    tibble::tibble(caseid = c("a", "a", "a", "b", "b")),
    .nfhs5_dummy_id_cols(5),
    tibble::tibble(v005 = 1L, bord = c(1, 2, 3, 1, 2), b4 = c(1L, 1L, 9L, 2L, 2L))
  )
  .write_births_dta(root, births)
  suppressMessages(nfhs5_build(root, out, tables = "births"))
  con <- suppressMessages(nfhs5_connect(out))
  withr::defer(nfhs5_disconnect(con))

  res <- nfhs5_birth_sequences(con)
  # Mother "a" (b4 not valid) must not show as a truncated parity-2 "MM"
  expect_equal(nrow(res), 1)
  expect_equal(res$sequence, "FF")
})

test_that("nfhs5_birth_sequences ignores invalid b4 codes rather than coding them as female", {
  con <- .nfhs5_test_fixture()
  res <- nfhs5_birth_sequences(con)
  expect_true(all(nchar(res$sequence) <= 8))
  expect_true(all(grepl("^[MF]+$", res$sequence)))
})

test_that("nfhs5_birth_sequences by state pulls geography straight from births", {
  con <- .nfhs5_test_fixture()
  res <- nfhs5_birth_sequences(con, by = "state")
  expect_true("v024" %in% names(res))
  expect_true(all(res$v024 %in% c(1, 2)))
  shares <- dplyr::summarise(res, s = sum(pct), .by = c(v024, parity))
  expect_equal(shares$s, rep(100, nrow(shares)))
})

test_that("nfhs5_died_before separates deaths, survivors, and unresolved", {
  expect_identical(
    nfhs5_died_before(b5 = c(0, 0, 1, 1), b7 = c(5, 70, NA, NA), age_months = c(40, 80, 72, 30), months = 60),
    c(1L, 0L, 0L, NA)
  )
})

test_that("nfhs5_month_share gives per-group shares summing to 100", {
  df <- data.frame(b3 = c(1405, 1406, 1417, 1405, NA), g = c(1, 1, 1, 2, 2))
  nat <- nfhs5_month_share(df, b3)
  expect_equal(nat$n[nat$month == 1], 3)
  res <- nfhs5_month_share(df, b3, by = "g")
  expect_equal(res$pct[res$g == 2], 100)
  expect_equal(levels(res$month_label), month.abb)
})

test_that("nfhs5_concentration_index is negative when the outcome sits with the poor", {
  expect_equal(nfhs5_concentration_index(c(1, 0), c(1, 2), c(1, 1)), -0.5)
  expect_equal(nfhs5_concentration_index(c(0, 1, NA), c(1, 2, 3), c(1, 1, 1)), 0.5)
  curve <- nfhs5_concentration_curve(c(1, 0), c(1, 2), c(1, 1))
  expect_equal(curve$cum_outcome, c(1, 1))
})

test_that(".local_envvar restores nested values in reverse order", {
  f <- function() {
    .local_envvar("NFHS5_TEST_ENV", "a")
    .local_envvar("NFHS5_TEST_ENV", "b")
    Sys.getenv("NFHS5_TEST_ENV")
  }
  withr::local_envvar(NFHS5_TEST_ENV = "orig")
  expect_equal(f(), "b")
  expect_equal(Sys.getenv("NFHS5_TEST_ENV"), "orig")
})
