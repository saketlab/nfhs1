test_that("nfhs1_domain_info and nfhs1_domains describe all domains with metadata", {
  info <- nfhs1_domain_info()
  expect_s3_class(info, "tbl_df")
  expect_equal(info$domain, nfhs1_domains())
  expect_identical(info, nfhs1_domains(details = TRUE))
  expect_true(all(c("domain", "category", "description", "view", "recode", "weight", "n_vars") %in% names(info)))
  expect_equal(info$recode[info$domain == "household"], "household")
  expect_true(all(c("nutrition", "education", "wealth", "household", "maternal_health", "child_health") %in% info$domain))
  expect_false("anemia" %in% info$domain)
})

test_that("nfhs1_domain aborts when a required survey design column is missing", {
  con <- .nfhs1_bare_con("SELECT '1' AS caseid, 2 AS v024, 1 AS v025, 1000000 AS v005, 1 AS v021, 1 AS v106")
  expect_error(nfhs1_domain(con, "education"), "required")
})

test_that("nfhs1_domain returns lazy tbl by default, decodes when requested, and validates args", {
  con <- .nfhs1_test_fixture()
  lazy <- nfhs1_domain(con, "education", decode = FALSE)
  expect_s3_class(lazy, "tbl_lazy")
  expect_true(all(c("v005", "v021", "v022", "v106", "v133") %in% colnames(lazy)))

  dec <- nfhs1_domain(con, "education", decode = TRUE)
  expect_s3_class(dec, "tbl_df")
  expect_true(all(c("v024_label", "v025_label", "v106_label") %in% names(dec)))

  expect_error(nfhs1_domain(con, c("education", "marriage")), "domain")
  expect_error(nfhs1_domain(con, "not_a_domain"), "Unknown domain")
})
