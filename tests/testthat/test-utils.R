test_that("CMC helpers produce correct values", {
  # CMC 1404 = December 2016: (2016 - 1900) * 12 + 12 = 1404
  expect_equal(nfhs1_cmc_year(1404), 2016L)
  expect_equal(nfhs1_cmc_month(1404), 12L)
  expect_equal(nfhs1_cmc_date(1404), as.Date("2016-12-01"))

  # CMC 1405 = January 2017: (2017 - 1900) * 12 + 1 = 1405
  expect_equal(nfhs1_cmc_year(1405), 2017L)
  expect_equal(nfhs1_cmc_month(1405), 1L)

  # CMC 1 = January 1900
  expect_equal(nfhs1_cmc_year(1), 1900L)
  expect_equal(nfhs1_cmc_month(1), 1L)
})

test_that("CMC helpers handle NA", {
  expect_true(is.na(nfhs1_cmc_year(NA)))
  expect_true(is.na(nfhs1_cmc_month(NA)))
})

test_that("CMC helpers are vectorized", {
  cmcs <- c(1404, 1405, 1380)
  expect_equal(nfhs1_cmc_year(cmcs), c(2016L, 2017L, 2014L))
  expect_equal(nfhs1_cmc_month(cmcs), c(12L, 1L, 12L))
})
