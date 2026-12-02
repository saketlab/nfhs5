.codebook_test_con <- function() {
  .nfhs5_bare_con(
    "SELECT '1' AS caseid, 1.5 AS bmi, 1 AS x",
    var_labels = data.frame(
      table_name = c("individual", "individual"),
      variable = c("bmi", "x"),
      variable_label = c("Body mass index", "<script>alert(1)</script>")
    ),
    val_labels = data.frame(
      table_name = "individual", variable = "bmi",
      value = c(1, 1.5, 2), label = c("one", "one point five", "two")
    ),
    .local_envir = parent.frame()
  )
}

test_that("nfhs5_codebook does not corrupt non-integer value labels", {
  con <- .codebook_test_con()
  cb <- nfhs5_codebook(con, table = "individual", browse = FALSE)
  row <- cb[cb$variable == "bmi", ]
  expect_equal(row$value_labels, "1=one; 1.5=one point five; 2=two")
})

test_that(".nfhs5_var_topic reads the section digits from the base variable, not the repeat suffix", {
  expect_equal(nfhs5:::.nfhs5_var_topic("b6_01", "individual"), "Reproductive history")
  expect_equal(nfhs5:::.nfhs5_var_topic("b6_10", "individual"), "Reproductive history")
  expect_equal(nfhs5:::.nfhs5_var_topic("v106", "individual"), "Respondent background")
})

test_that(".nfhs5_var_topic only applies the numeric section scheme to v-prefixed variables", {
  # m/h-series item numbers do not use v-series numbers. Thus the number alone gives the wrong section
  expect_equal(nfhs5:::.nfhs5_var_topic("m14", "individual"), "Maternal and child health")
  expect_equal(nfhs5:::.nfhs5_var_topic("m14_1", "individual"), "Maternal and child health")
  expect_equal(nfhs5:::.nfhs5_var_topic("h1_1", "individual"), "Maternal and child health")
  expect_equal(nfhs5:::.nfhs5_var_topic("caseid", "individual"), "Other")
  # Verify complete DHS recode prefix and section classification
  expect_equal(nfhs5:::.nfhs5_var_topic("v714", "individual"), "Husband's background and women's work")
  expect_equal(nfhs5:::.nfhs5_var_topic("v751", "individual"), "HIV/AIDS and STIs")
  expect_equal(nfhs5:::.nfhs5_var_topic("v801", "individual"), "Survey administration")
  expect_equal(nfhs5:::.nfhs5_var_topic("d106", "individual"), "Domestic violence")
  expect_equal(nfhs5:::.nfhs5_var_topic("hv005", "household"), "Survey administration")
  expect_equal(nfhs5:::.nfhs5_var_topic("hv105", "household_member"), "Household roster")
  expect_equal(nfhs5:::.nfhs5_var_topic("hv206", "household"), "Household characteristics")
  expect_equal(nfhs5:::.nfhs5_var_topic("hc70", "household_member"), "Child anthropometry")
  expect_equal(nfhs5:::.nfhs5_var_topic("hc57", "household_member"), "Anaemia and biomarkers")
  expect_equal(nfhs5:::.nfhs5_var_topic("shb16", "household_member"), "Biomarkers and non-communicable diseases")
  expect_equal(nfhs5:::.nfhs5_var_topic("mv106", "men"), "Respondent background")
})


test_that("nfhs5_render_codebook HTML-escapes data-derived values", {
  con <- .codebook_test_con()
  out <- withr::local_tempfile(fileext = ".html")
  nfhs5_render_codebook(con, file = out, table = "individual", open = FALSE)
  html <- paste(readLines(out), collapse = "\n")
  expect_false(grepl("<script>alert(1)</script>", html, fixed = TRUE))
  expect_true(grepl("&lt;script&gt;alert(1)&lt;/script&gt;", html, fixed = TRUE))
})
