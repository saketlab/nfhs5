test_that("nfhs5_questions returns the bundled question bank", {
  q <- nfhs5_questions()
  expect_s3_class(q, "tbl_df")
  expect_gt(nrow(q), 50)
  expect_true(all(c("questionnaire", "question_no", "question_text",
                    "response_options", "n_options") %in% names(q)))
  expect_true(all(nzchar(q$question_text)))
})

test_that("nfhs5_question_forms lists the available forms", {
  forms <- nfhs5_question_forms()
  expect_type(forms, "character")
  expect_true("woman" %in% forms)
})

test_that("nfhs5_questions filters by form and keyword", {
  w <- nfhs5_questions(form = "woman")
  expect_true(all(w$questionnaire == "woman"))

  hits <- nfhs5_questions("water")
  expect_gte(nrow(hits), 1)
  expect_true(any(grepl("water", paste(hits$question_text, hits$response_options),
                        ignore.case = TRUE)))

  expect_error(nfhs5_questions(form = "does_not_exist"))
})
