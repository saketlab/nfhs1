test_that("nfhs1_codebook preserves decimal value labels and HTML-escapes rendered output", {
  con <- .nfhs1_bare_con(
    "SELECT '1' AS caseid, 1.5 AS bmi, 1 AS x",
    var_labels = data.frame(
      table_name = c("individual", "individual"),
      variable = c("bmi", "x"),
      variable_label = c("Body mass index", "<script>alert(1)</script>")
    ),
    val_labels = data.frame(
      table_name = "individual", variable = "bmi",
      value = c(1, 1.5, 2), label = c("one", "one point five", "two")
    )
  )
  cb <- nfhs1_codebook(con, table = "individual", browse = FALSE)
  expect_equal(cb$value_labels[cb$variable == "bmi"], "1=one; 1.5=one point five; 2=two")

  out <- withr::local_tempfile(fileext = ".html")
  suppressMessages(nfhs1_render_codebook(con, file = out, table = "individual", open = FALSE))
  html <- paste(readLines(out), collapse = "\n")
  expect_false(grepl("<script>alert(1)</script>", html, fixed = TRUE))
  expect_true(grepl("&lt;script&gt;alert(1)&lt;/script&gt;", html, fixed = TRUE))
})

test_that(".nfhs1_var_topic categorizes DHS recode prefixes and sections accurately", {
  expect_equal(.nfhs1_var_topic("b6_01", "individual"), "Reproductive history")
  expect_equal(.nfhs1_var_topic("v106", "individual"), "Respondent background")
  expect_equal(.nfhs1_var_topic("v312", "individual"), "Contraception")
  expect_equal(.nfhs1_var_topic("v511", "individual"), "Marriage and sexual activity")
  expect_equal(.nfhs1_var_topic("v626", "individual"), "Fertility preferences")
  expect_equal(.nfhs1_var_topic("v714", "individual"), "Husband's background and women's work")
  expect_equal(.nfhs1_var_topic("v751", "individual"), "HIV/AIDS and STIs")
  expect_equal(.nfhs1_var_topic("v801", "individual"), "Survey administration")
  expect_equal(.nfhs1_var_topic("d106", "individual"), "Domestic violence")
  expect_equal(.nfhs1_var_topic("m14_1", "children"), "Maternal and child health")
  expect_equal(.nfhs1_var_topic("h1_1", "children"), "Maternal and child health")
  expect_equal(.nfhs1_var_topic("hv005", "household"), "Survey administration")
  expect_equal(.nfhs1_var_topic("hv105", "household_member"), "Household roster")
  expect_equal(.nfhs1_var_topic("hv206", "household"), "Household characteristics")
  expect_equal(.nfhs1_var_topic("hc70", "household_member"), "Child anthropometry")
  expect_equal(.nfhs1_var_topic("hc57", "household_member"), "Anaemia and biomarkers")
  expect_equal(.nfhs1_var_topic("wlthind5", "wealth"), "Wealth index")
  expect_equal(.nfhs1_var_topic("caseid", "individual"), "Other")
})

test_that("nfhs1_var_manifest attaches topic and populated columns", {
  con <- .nfhs1_test_fixture()
  mf <- nfhs1_var_manifest(con, table = "individual")
  expect_s3_class(mf, "tbl_df")
  expect_true(all(c("table_name", "variable", "variable_label", "topic", "populated") %in% names(mf)))
  expect_equal(mf$topic[mf$variable == "v106"], "Respondent background")
})
