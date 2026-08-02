test_that("nfhs1_by_district keeps the state code on household-style tables", {
  hh <- data.frame(hv024 = c(1, 1, 2, 2), shdist = c(1, 2, 1, 2), x = 1:4)
  g <- dplyr::group_vars(nfhs1_by_district(hh))
  expect_setequal(g, c("hv024", "shdist"))

  expect_equal(
    nrow(dplyr::summarise(nfhs1_by_district(hh), n = dplyr::n(), .groups = "drop")),
    4L
  )
})

test_that("nfhs1_by_district keeps v024 on woman's-recode-style tables", {
  ind <- data.frame(v024 = c(1, 1, 2), x = 1:3)
  expect_equal(dplyr::group_vars(nfhs1_by_district(ind)), "v024")
})

test_that("nfhs1_by_district warns when shdist has no state code beside it", {
  orphan <- data.frame(shdist = c(1, 2), x = 1:2)
  expect_warning(nfhs1_by_district(orphan), "restarts at 1")
})

test_that("nfhs1_by_state adds v024 and preserves existing groups", {
  df <- dplyr::group_by(data.frame(v024 = 1, v025 = 1, x = 1), .data$v025)
  expect_setequal(dplyr::group_vars(nfhs1_by_state(df)), c("v025", "v024"))
})
