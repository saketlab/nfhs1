test_that("nfhs1_harmonize returns the shared cross-round columns for every domain", {
  con <- .nfhs1_test_fixture()
  shared <- c("round", "round_num", "survey_year", "state", "region", "residence", "weight", "psu", "strata")
  for (dom in c("nutrition", "education", "reproductive_health", "marriage", "births", "household", "wealth")) {
    h <- nfhs1_harmonize(con, dom)
    expect_s3_class(h, "tbl_df")
    expect_gt(nrow(h), 0L)
    expect_identical(names(h)[seq_along(shared)], shared)
    expect_equal(unique(h$round), "NFHS-1")
    expect_identical(unique(h$round_num), 1L)
    expect_type(h$psu, "integer")
    expect_type(h$strata, "integer")
    expect_true(all(h$state %in% c(.NFHS1_STATES$name, NA)))
  }
  expect_warning(ha <- nfhs1_harmonize(con, "anemia"), "NFHS-1")
  expect_equal(nrow(ha), 0L)
  expect_type(ha$psu, "integer")
})

test_that("nfhs1_svydesign takes pooled data with weights already scaled", {
  skip_if_not_installed("survey")
  con <- .nfhs1_test_fixture()
  h <- nfhs1_harmonize(con, "education")
  h <- h[!is.na(h$weight) & !is.na(h$psu) & !is.na(h$strata), ]
  h$psu_pooled <- 1e7 + h$psu
  h$strata_pooled <- 1e7 + h$strata
  pooled <- structure(h, class = c("nfhs_pooled", class(h)))
  withr::local_options(survey.lonely.psu = "adjust")
  des <- suppressMessages(nfhs1_svydesign(pooled))
  expect_equal(sum(stats::weights(des)), sum(h$weight))
  des_w <- suppressMessages(nfhs1_svydesign(pooled, weight = "weight"))
  expect_equal(sum(stats::weights(des_w)), sum(h$weight))
  est <- nfhs1_svyby(des, ~secondary_plus, ~round)
  wm <- nfhs1_weighted_mean(pooled, secondary_plus, by = "round", scale = 100)
  expect_equal(wm$secondary_plus, est$secondary_plus, tolerance = 1e-6)
})

test_that("women rows take v190 and v191 from hh_wealth by state, cluster and household", {
  db <- DBI::dbConnect(duckdb::duckdb())
  withr::defer(DBI::dbDisconnect(db, shutdown = TRUE))
  DBI::dbWriteTable(db, "individual", data.frame(v024 = c(2, 3), v001 = 1, v002 = 1, v012 = 30))
  DBI::dbWriteTable(db, "hh_wealth", data.frame(hv024 = c(3, 2), hv001 = 1, hv002 = 1, wlthind5 = c(5, 1), wlthindf = c(0.9, -1)))
  local_mocked_bindings(
    .nfhs1_tbl = function(con, view) dplyr::tbl(db, view),
    .nfhs1_fields = function(con, view) DBI::dbListFields(db, view),
    nfhs1_views = function(con) "hh_wealth"
  )
  h <- nfhs1_harmonize(NULL, "wealth")
  st <- nfhs1_state_label(c(2, 3))
  expect_equal(h$wealth_quintile[match(st, h$state)], c(1L, 5L))
  expect_equal(h$wealth_score[match(st, h$state)], c(-1, 0.9))
})
