test_that("nfhs5_val_labels(table = NULL) warns instead of silently merging colliding tables", {
  con <- .nfhs5_test_fixture()
  # v024 has value labels in individual and in births
  expect_warning(res <- nfhs5_val_labels(con, "v024"), "more than one table")
  expect_true("table_name" %in% names(res))

  expect_error(nfhs5_val_labels(con, "v024", as_vector = TRUE), "more than one table")

  # With table, there is no warning
  vec <- nfhs5_val_labels(con, "v024", table = "individual", as_vector = TRUE)
  expect_type(vec, "character")
  expect_false("table_name" %in% names(nfhs5_val_labels(con, "v024", table = "individual")))
})

test_that("state codes carry the harmonised names in every label lookup", {
  con <- .nfhs5_test_fixture()
  vec <- nfhs5_val_labels(con, "v024", table = "individual", as_vector = TRUE)
  expect_equal(unname(vec[c("7", "25")]), nfhs5_state_label(c(7, 25)))
  df <- data.frame(v024 = c(7, 25))
  eager <- nfhs5_decode(df, con, v024, table = "individual")
  expect_equal(eager$v024_label, c("Delhi", "Dadra & Nagar Haveli & Daman & Diu"))
})

test_that("label lookups fail clearly without labels.duckdb", {
  con <- .nfhs5_bare_con("SELECT 1 AS v024")
  expect_error(nfhs5_var_label(con, "v024"), "labels.duckdb is not available")
  expect_error(nfhs5_val_labels(con, "v024"), "labels.duckdb is not available")
})

test_that("nfhs5_decode refuses to overwrite an existing column unless asked", {
  con <- .nfhs5_test_fixture()
  df <- data.frame(caseid = "case01", v025 = 1L, v025_label = "already here")
  expect_error(nfhs5_decode(df, con, v025, table = "individual"), "contains a column")

  out <- nfhs5_decode(df, con, v025, table = "individual", overwrite = TRUE)
  expect_equal(out$v025_label, "Urban")
})

test_that("nfhs5_decode aborts on a column not present in df", {
  con <- .nfhs5_test_fixture()
  df <- data.frame(caseid = "case01")
  expect_error(nfhs5_decode(df, con, v025, table = "individual"), "not found")
})

test_that("nfhs5_decode works lazily and matches the eager result", {
  con <- .nfhs5_test_fixture()
  lazy_res <- nfhs5_table(con, "individual") |>
    dplyr::select(caseid, v025) |>
    nfhs5_decode(con, v025, table = "individual") |>
    dplyr::collect() |>
    dplyr::arrange(caseid)

  eager_res <- nfhs5_table(con, "individual") |>
    dplyr::select(caseid, v025) |>
    dplyr::collect() |>
    nfhs5_decode(con, v025, table = "individual") |>
    dplyr::arrange(caseid)

  expect_equal(lazy_res$v025_label, unname(eager_res$v025_label))
  expect_setequal(lazy_res$v025_label, c("Urban", "Rural"))
})

test_that("nfhs5_decode handles a non-syntactic-looking but valid column name safely", {
  con <- .nfhs5_test_fixture()
  # v005 has no value labels. A lazy decode of v005 must not give an error on the CAST(...) SQL
  res <- nfhs5_table(con, "individual") |>
    dplyr::select(caseid, v005) |>
    nfhs5_decode(con, v005, table = "individual") |>
    dplyr::collect()
  expect_true(all(is.na(res$v005_label)))
})

test_that("nfhs5_decode's table argument is case-insensitive lazily, matching the eager path", {
  con <- .nfhs5_test_fixture()
  res <- nfhs5_table(con, "individual") |>
    dplyr::select(caseid, v025) |>
    nfhs5_decode(con, v025, table = "Individual") |>
    dplyr::collect()
  expect_setequal(res$v025_label, c("Urban", "Rural"))
})

test_that("nfhs5_decode's temporary join key never collides with an existing column", {
  con <- .nfhs5_test_fixture()
  res <- nfhs5_table(con, "individual") |>
    dplyr::select(caseid, v025) |>
    dplyr::mutate(.decode_key_v025 = 999) |>
    nfhs5_decode(con, v025, table = "individual") |>
    dplyr::collect()
  expect_true(all(res$.decode_key_v025 == 999))
  expect_setequal(res$v025_label, c("Urban", "Rural"))
})
