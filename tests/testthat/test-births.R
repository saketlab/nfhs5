test_that("nfhs5_weighted_mean gives the same values for a data frame and a lazy tbl", {
  df <- data.frame(
    v024 = c(1, 1, 1, 2, 2), x = c(1, 0, NA, 1, 1),
    v005 = c(3e6, 1e6, 5e6, 1e6, NA)
  )
  local <- nfhs5_weighted_mean(df, pct = x == 1, by = "v024", scale = 100)
  expect_equal(local$pct, c(75, 100))
  expect_equal(local$n, c(3L, 1L))

  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbWriteTable(con, "t", df)
  lazy <- nfhs5_weighted_mean(dplyr::tbl(con, "t"), pct = x == 1, by = "v024", scale = 100)
  expect_equal(dplyr::arrange(lazy, v024), local)
})

test_that("nfhs5_weighted_mean uses a different denominator for each expression", {
  df <- data.frame(a = c(1, 0, NA), b = c(1, 1, 0), hv005 = 1)
  res <- nfhs5_weighted_mean(df, a = a, b = b)
  expect_equal(c(res$a, res$b), c(0.5, 2 / 3))
  expect_error(nfhs5_weighted_mean(data.frame(a = 1), a = a), "no weight column")
})

test_that("nfhs5_birth_history gives the earlier boys and girls, and removes twins", {
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbWriteTable(con, "births", data.frame(
    caseid = c("a", "a", "a", "b", "b", "c"),
    bord = c(1, 2, 3, 1, 2, 1),
    b0 = c(0, 0, 0, 1, 2, 0),
    b4 = c(2, 2, 1, 1, 2, 1)
  ))
  res <- nfhs5_birth_history(con) |>
    dplyr::collect() |>
    dplyr::arrange(caseid, bord)
  expect_equal(res$caseid, c("a", "a", "a", "c"))
  expect_equal(res$sequence, c("F", "FF", "FFM", "M"))
  expect_equal(res$prior_girls, c(0, 1, 2, 0))
  expect_equal(res$prior_boys, c(0, 0, 0, 0))
  expect_equal(res$last, c(FALSE, FALSE, TRUE, TRUE))
  expect_equal(nfhs5_sex_ratio(0.5), 100)
})
