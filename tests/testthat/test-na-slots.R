test_that(".na_slot marks DHS slots India did not field", {
  # Examined in the raw DTA: m49a has 0 non-null values in 1,274,250 rows.
  expect_true(.na_slot("na - during pregnancy took: sp/fansidar for malaria"))
  expect_true(.na_slot("NA - other antimalarial taken for fever"))
  expect_false(.na_slot("type of mosquito bed net(s) slept under last night"))
  expect_false(.na_slot("national anaemia level"))
})

test_that("the SQL filter and the R predicate agree", {
  labels <- c("na - took drug for malaria", "current age", "NA - x", "na-nothyphen")
  con <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbWriteTable(con, "t", data.frame(variable_label = labels))
  kept <- DBI::dbGetQuery(con, paste("SELECT variable_label FROM t WHERE", NA_SLOT_SQL))
  expect_setequal(kept$variable_label, labels[!.na_slot(labels)])
})
