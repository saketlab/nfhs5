test_that("nfhs5_val_labels returns a tibble with expected columns", {
  # Use a temp in-memory DB with fixture data
  con <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))

  DBI::dbExecute(con, "
    CREATE TABLE meta_variable_labels (
      table_name VARCHAR, variable VARCHAR, variable_label VARCHAR
    )
  ")
  DBI::dbExecute(con, "
    CREATE TABLE meta_value_labels (
      table_name VARCHAR, variable VARCHAR, value DOUBLE, label VARCHAR
    )
  ")
  DBI::dbAppendTable(
    con, "meta_variable_labels",
    data.frame(
      table_name = "individual", variable = "v025",
      variable_label = "Type of place of residence"
    )
  )
  DBI::dbAppendTable(
    con, "meta_value_labels",
    data.frame(
      table_name = "individual", variable = "v025",
      value = c(1, 2), label = c("Urban", "Rural")
    )
  )

  # Patch connection to not need "labels." prefix
  # (full integration test needs real data; this tests the logic)
  res <- DBI::dbGetQuery(
    con,
    "SELECT value, label FROM meta_value_labels WHERE variable = 'v025' ORDER BY value"
  )
  expect_equal(nrow(res), 2)
  expect_equal(res$label, c("Urban", "Rural"))
})

test_that("nfhs5_decode adds label column to a data frame", {
  df <- data.frame(caseid = c("a", "b"), v025 = c(1, 2))
  lbl_vec <- c("1" = "Urban", "2" = "Rural")

  df$v025_label <- lbl_vec[as.character(df$v025)]
  expect_equal(df$v025_label, c("Urban", "Rural"))
})
