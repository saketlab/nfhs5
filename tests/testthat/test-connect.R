test_that("nfhs5_connect errors with helpful message when data_dir is NULL", {
  withr::with_options(list(nfhs5.data_dir = NULL), {
    expect_error(nfhs5_connect(), "data_dir.*NULL")
  })
})

test_that("nfhs5_connect errors when no parquet files exist", {
  tmp <- withr::local_tempdir()
  expect_error(nfhs5_connect(tmp), "No .parquet files")
})

test_that("nfhs5_connect propagates a clear error when a parquet file is corrupt", {
  dir <- withr::local_tempdir()
  writeLines("not actually parquet", file.path(dir, "individual.parquet"))
  expect_error(nfhs5_connect(dir))
})

test_that("nfhs5_table matches table names case-insensitively", {
  con <- .nfhs5_test_fixture()
  expect_identical(attr(con, "nfhs_pkg"), "nfhs5")
  expect_true(is.character(attr(con, "nfhs_data_dir")) && nzchar(attr(con, "nfhs_data_dir")))
  expect_identical(
    dplyr::collect(nfhs5_table(con, "Individual")),
    dplyr::collect(nfhs5_table(con, "individual"))
  )
  expect_error(nfhs5_table(con, 5), "table")
})
