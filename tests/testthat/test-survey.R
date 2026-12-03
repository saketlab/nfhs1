skip_if_not_installed("survey")

test_that("nfhs1_svydesign detects individual, household, and pooled design columns", {
  df_ind <- data.frame(v005 = rep(1e6, 4), v021 = c(1, 1, 2, 2), v022 = rep(1, 4), y = c(1, 0, 1, 0))
  d1 <- suppressMessages(nfhs1_svydesign(df_ind))
  expect_s3_class(d1, "survey.design")
  expect_equal(unname(coef(survey::svymean(~y, d1))), 0.5)

  df_hh <- data.frame(hv005 = rep(1e6, 4), hv021 = c(1, 1, 2, 2), hv022 = rep(1, 4), y = c(1, 0, 1, 0))
  d2 <- suppressMessages(nfhs1_svydesign(df_hh))
  expect_s3_class(d2, "survey.design")

  df_pool <- data.frame(weight = c(1, 1, 1, 1), psu_pooled = c("R1_1", "R1_1", "R5_1", "R5_1"),
                        strata_pooled = c("R1_1", "R1_1", "R5_1", "R5_1"), y = c(1, 0, 1, 0))
  expect_error(nfhs1_svydesign(df_pool), "design columns")
  df_pool <- structure(df_pool, class = c("nfhs_pooled", class(df_pool)))
  d3 <- suppressMessages(nfhs1_svydesign(df_pool))
  expect_equal(unname(weights(d3)), c(1, 1, 1, 1))
})

test_that("nfhs1_svydesign gives beginner-friendly errors for lazy tbls, NA design cols, and missing cols", {
  expect_error(nfhs1_svydesign(data.frame(x = 1:3)), "design columns")
  df_na <- data.frame(v005 = c(1e6, NA, 1e6, 1e6), v021 = c(1, 1, 2, 2), v022 = 1, y = 1:4)
  expect_error(suppressMessages(nfhs1_svydesign(df_na)), "NA")
  con <- .nfhs1_test_fixture()
  expect_error(nfhs1_svydesign(nfhs1_table(con, "individual")), "collect")
})

test_that("nfhs1_svyby and nfhs1_weighted_mean produce matching weighted estimates", {
  df <- data.frame(v005 = rep(1e6, 8), v021 = rep(1:4, 2), v022 = 1, g = rep(1:2, each = 4), y = c(1, 0, 1, 1, 0, 0, 1, 0), z = 1)
  des <- suppressMessages(nfhs1_svydesign(df))
  one <- nfhs1_svyby(des, ~y, ~g)
  expect_named(one, c("g", "y", "se_y", "y_low", "y_high"))
  expect_equal(one$y, c(75, 25))
  expect_error(nfhs1_svyby(des, ~ factor(y), ~g), "bare column")
  wm <- nfhs1_weighted_mean(df, y = y, by = "g", scale = 100)
  expect_equal(wm$y, c(75, 25))
})

test_that("nfhs1_state_label and nfhs1_region cover all 25 NFHS-1 states", {
  expect_equal(nrow(.NFHS1_STATES), 25L)
  expect_false(anyDuplicated(.NFHS1_STATES$name) > 0)
  expect_false(anyNA(nfhs1_region(.NFHS1_STATES$code)))
  expect_equal(nfhs1_state_label(c("Orissa", "New Delhi", "[OR] Orissa", "INDIA")), c("Odisha", "Delhi", "Odisha", "India"))
  expect_warning(nfhs1_state_label("atlantis"), "atlantis")
})
