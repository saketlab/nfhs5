test_that("nfhs5_harmonize returns the shared cross-round columns", {
  con <- .nfhs5_test_fixture()
  h <- nfhs5_harmonize(con, "anemia")
  expect_s3_class(h, "tbl_df")
  expect_true(all(c("round", "round_num", "survey_year", "state", "region", "residence", "weight", "psu", "strata", "anemic") %in% names(h)))
  expect_equal(unique(h$round_num), 5L)
  expect_type(h$psu, "integer")
})

test_that("nfhs5_svydesign takes pooled data with weights already scaled", {
  skip_if_not_installed("survey")
  con <- .nfhs5_test_fixture()
  h <- nfhs5_harmonize(con, "anemia")
  h$psu_pooled <- 5e7 + h$psu
  h$strata_pooled <- 5e7 + h$strata
  pooled <- structure(h, class = c("nfhs_pooled", class(h)))
  des <- suppressMessages(nfhs5_svydesign(pooled))
  expect_equal(sum(stats::weights(des)), sum(h$weight))
  des_w <- suppressMessages(nfhs5_svydesign(pooled, weight = "weight"))
  expect_equal(sum(stats::weights(des_w)), sum(h$weight))
  est <- nfhs5_svyby(des, ~anemic, ~round)
  wm <- nfhs5_weighted_mean(pooled, anemic, by = "round", scale = 100)
  expect_equal(wm$anemic, est$anemic, tolerance = 1e-6)
})

test_that("nfhs5_status inspects a built directory accurately", {
  con <- .nfhs5_test_fixture()
  ddir <- attr(con, "nfhs_data_dir")
  st <- nfhs5_status(ddir, quiet = TRUE)
  expect_s3_class(st, "tbl_df")
  expect_true(all(c("table", "rows", "cols", "size_mb", "has_labels") %in% names(st)))
  expect_true("individual" %in% st$table)
  expect_true(st$rows[st$table == "individual"] > 0)
  expect_true(st$has_labels[st$table == "individual"])
})

test_that("nfhs5_questionnaire_urls returns verified public URLs", {
  urls <- nfhs5_questionnaire_urls()
  expect_s3_class(urls, "tbl_df")
  expect_true(all(c("form", "category", "filename", "description", "url", "source") %in% names(urls)))
  expect_true("questionnaire" %in% urls$category)
  expect_true(all(startsWith(urls$url, "https://")))
})
