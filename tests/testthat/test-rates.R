test_that("nfhs1_fertility computes TFR and age-specific rates across grouping levels", {
  con <- .nfhs1_test_fixture()
  nat <- nfhs1_fertility(con)
  expect_true(all(c("age_group", "rate") %in% names(nat)))
  expect_true("TFR" %in% nat$age_group)
  expect_gt(nat$rate[nat$age_group == "TFR"], 0)

  by_st <- nfhs1_fertility(con, by = "state")
  expect_true("v024" %in% names(by_st))
  expect_equal(length(unique(by_st$v024)), 2L)

  by_res <- nfhs1_fertility(con, by = "residence")
  expect_true("v025" %in% names(by_res))
})

test_that("nfhs1_child_mortality computes consistent synthetic-cohort mortality rates", {
  con <- .nfhs1_test_fixture()
  mort <- nfhs1_child_mortality(con)
  expect_setequal(mort$measure, c("NNMR", "PNNMR", "IMR", "CMR", "U5MR"))
  vals <- stats::setNames(mort$rate, mort$measure)
  expect_equal(vals[["NNMR"]] + vals[["PNNMR"]], vals[["IMR"]], tolerance = 1e-8)
  expect_gte(vals[["U5MR"]], vals[["IMR"]])

  by_st <- nfhs1_child_mortality(con, by = "state")
  expect_true("v024" %in% names(by_st))
})
