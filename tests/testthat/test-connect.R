test_that("nfhs5_connect errors with helpful message when data_dir is NULL", {
  withr::with_options(list(nfhs5.data_dir = NULL), {
    expect_error(nfhs5_connect(), "data_dir.*NULL")
  })
})

test_that("nfhs5_connect errors when no parquet files exist", {
  tmp <- withr::local_tempdir()
  expect_error(nfhs5_connect(tmp), "No .parquet files")
})
