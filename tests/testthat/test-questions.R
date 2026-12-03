test_that("nfhs1_questions returns the bundled question bank with all NFHS-1 forms", {
  q <- nfhs1_questions()
  expect_s3_class(q, "tbl_df")
  expect_gt(nrow(q), 150)
  expect_true(all(c("questionnaire", "page", "question_no", "question_text", "response_options", "n_options", "skip_to") %in% names(q)))
  expect_true(all(nzchar(q$question_text)))
  expect_setequal(nfhs1_question_forms(), c("household", "village", "woman"))
})

test_that("nfhs1_questions filters by form, keyword, and regex", {
  w <- nfhs1_questions(form = "woman")
  expect_true(all(w$questionnaire == "woman"))
  hits <- nfhs1_questions("water")
  expect_gte(nrow(hits), 1)
  expect_error(nfhs1_questions(form = "does_not_exist"), "Unknown questionnaire form")
})
