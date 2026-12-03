.mcp_test_con <- function(.local_envir = parent.frame()) {
  rows <- data.frame(
    caseid = paste0("c", 1:10),
    v024   = c(rep(2L, 8), rep(3L, 2)),
    
    v025   = 1L,
    
    v005   = 1000000L,
    v021  = 1:10,
    v022   = 1L,
    v106   = c(0, 2, 0, 2, 0, 2, 0, 2, 3, 3),
    v107   = (1:10) * 2,
    v133   = 1:10
  )
  cols <- names(rows)
  vals <- apply(rows, 1, function(r) {
    sprintf("('%s', %s)", r[[1]], paste(r[-1], collapse = ", "))
  })
  sql <- sprintf("SELECT * FROM (VALUES\n%s\n) AS t(%s)", paste(vals, collapse = ",\n"), paste(cols, collapse = ", "))
  .nfhs1_bare_con(
    sql,
    var_labels = data.frame(table_name = "individual", variable = c("v024", "v106", "v133"),
                            variable_label = c("State", "Education level", "Education in single years")),
    val_labels = data.frame(table_name = "individual", variable = "v024",
                            value = c(2, 3), label = c("Andhra Pradesh", "Assam")),
    .local_envir = .local_envir
  )
}

test_that("blocked identifiers and design columns are never selectable in MCP", {
  listed <- nfhs1_mcp_list_domains()
  expect_false(any(grepl("caseid|hhid|mcaseid|v005|v021|v022|s021|hv005|mv005|d005", listed$variables)))
  for (d in listed$domain) {
    expect_true(all(!.NFHS1_MCP_BLOCKED_VARS %in% .nfhs1_mcp_domain_vars(d, "vars")))
    expect_true(all(!.NFHS1_MCP_BLOCKED_VARS %in% .nfhs1_mcp_domain_vars(d, "decode_vars")))
  }
})

test_that("nfhs1_mcp_list_variables and nfhs1_mcp_list_states report metadata cleanly", {
  con <- .mcp_test_con()
  vars <- nfhs1_mcp_list_variables("education", con = con)
  expect_true(vars$groupable[vars$variable == "v106"])
  expect_false(vars$groupable[vars$variable == "v133"])
  expect_equal(vars$label[vars$variable == "v106"], "Education level")
  expect_error(nfhs1_mcp_list_variables("not_a_domain"), "Unknown domain")

  states <- nfhs1_mcp_list_states()
  expect_equal(nrow(states), 25L)
  expect_true("Andhra Pradesh" %in% states$state_name)
})

test_that("nfhs1_mcp_summary_stats computes means in DuckDB and enforces primary + secondary suppression", {
  con <- .mcp_test_con()
  withr::local_options(nfhs1.mcp.min_cell_n = 1L)
  overall <- nfhs1_mcp_summary_stats(con, "education", "v133")
  expect_equal(overall$n, 10L)
  expect_equal(overall$mean_unweighted, 5.5)
  expect_equal(overall$mean_weighted, 5.5)

  st1_only <- nfhs1_mcp_summary_stats(con, "education", "v133", state_code = 2)
  expect_equal(st1_only$n, 8L)
  expect_equal(st1_only$mean_unweighted, 4.5)

  # secondary suppression stops overall minus shown
  withr::local_options(nfhs1.mcp.min_cell_n = 3L)
  by_st <- nfhs1_mcp_summary_stats(con, "education", "v133", group_var = "v024")
  expect_true(all(is.na(by_st$n)))
  expect_true(all(is.na(by_st$mean_weighted)))
  expect_true(all(grepl("suppressed", by_st$note)))

  expect_error(nfhs1_mcp_summary_stats(con, "education", "v005"), "not a permitted")
  expect_error(nfhs1_mcp_summary_stats(con, "education", "v133", group_var = "v133"), "not a permitted")
})

test_that("nfhs1_mcp_proportion enforces rare-match suppression and rejects eq on continuous vars", {
  con <- .mcp_test_con()
  withr::local_options(nfhs1.mcp.min_cell_n = 1L)
  p <- nfhs1_mcp_proportion(con, "education", "v106", op = "in", value = "2,3")
  expect_equal(p$n, 10L)
  expect_equal(p$pct_unweighted, 60)

  expect_error(nfhs1_mcp_proportion(con, "education", "v133", op = "eq", value = "5"), "coded/categorical")
  expect_no_error(nfhs1_mcp_proportion(con, "education", "v133", op = "lt", value = "5"))

  # Rare match suppression: v106 == 3 matches only 2 of 10
  withr::local_options(nfhs1.mcp.min_cell_n = 3L)
  rare <- nfhs1_mcp_proportion(con, "education", "v106", op = "eq", value = "3")
  expect_true(is.na(rare$pct_weighted))
  expect_match(rare$note, "suppressed")
})

test_that("nfhs1_mcp_correlation computes r via DuckDB CORR()", {
  con <- .mcp_test_con()
  withr::local_options(nfhs1.mcp.min_cell_n = 1L)
  res <- nfhs1_mcp_correlation(con, "education", "v133", "v107")
  expect_equal(res$n, 10L)
  expect_equal(round(res$r, 6), 1)
})
