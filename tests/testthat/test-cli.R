test_that("nfhs1_install_cli() writes a launcher that runs the CLI and blocks -e injection", {
  expect_true(nzchar(nfhs1_cli_path()))
  expect_true(file.exists(nfhs1_cli_path()))

  dir <- withr::local_tempdir()
  expect_message(path <- nfhs1_install_cli(dir), "Installed")
  expect_true(file.exists(path))
  expect_error(nfhs1_install_cli(dir), "overwrite")
  expect_no_error(suppressMessages(nfhs1_install_cli(dir, overwrite = TRUE)))
  skip_on_cran()
  skip_on_os("windows")
  out <- system2(path, "help", stdout = TRUE, stderr = TRUE)
  expect_true(any(grepl("download", out)))

  # Rscript must not evaluate -e
  inj <- suppressWarnings(
    system2(path, shQuote(c("-e", "cat('INJECTED')")), stdout = TRUE, stderr = TRUE)
  )
  expect_false(any(grepl("INJECTED", inj, fixed = TRUE)))
  expect_true(any(grepl("Unknown command", inj, fixed = TRUE)))
})

test_that("CLI discovery commands work offline without built data", {
  withr::local_envvar(NFHS1_DATA_DIR = "")
  withr::local_options(nfhs1.data_dir = NULL)

  out_h <- capture.output(code_h <- nfhs1:::.nfhs1_cli_main(c("--help", "--no-color")))
  expect_equal(code_h, 0L)
  expect_match(paste(out_h, collapse = "\n"), "Usage: nfhs1", fixed = TRUE)
  expect_equal(paste(out_h, collapse = "\n"), cli::ansi_strip(paste(out_h, collapse = "\n")))

  expect_output(expect_equal(nfhs1:::.nfhs1_cli_main(c("--version")), 0L), "nfhs1")
  expect_output(expect_equal(nfhs1:::.nfhs1_cli_main(c("completion", "bash")), 0L), "_nfhs1_completions")
  expect_output(expect_equal(nfhs1:::.nfhs1_cli_main(c("completion", "zsh")), 0L), "#compdef nfhs1")

  out_ind <- capture.output(code_i <- nfhs1:::.nfhs1_cli_main(c("indicators", "stunting", "--no-color")))
  expect_equal(code_i, 0L)
  expect_match(paste(out_ind, collapse = "\n"), "stunting", fixed = TRUE)

  out_fuz <- capture.output(code_f <- nfhs1:::.nfhs1_cli_main(c("indicators", "stuntng", "--fuzzy", "--no-color")))
  expect_equal(code_f, 0L)
  expect_match(paste(out_fuz, collapse = "\n"), "stunting", ignore.case = TRUE)

  out_ex <- capture.output(code_e <- nfhs1:::.nfhs1_cli_main(c("explain", "stunting", "--data-dir", tempfile())))
  expect_equal(code_e, 0L)
  expect_match(paste(out_ex, collapse = "\n"), "stunting", fixed = TRUE)

  out_q <- capture.output(code_q <- nfhs1:::.nfhs1_cli_main(c("questions", "drinking", "water", "--limit", "5", "--no-color")))
  expect_equal(code_q, 0L)
  expect_match(paste(out_q, collapse = "\n"), "household", fixed = TRUE)

  out_q_csv <- capture.output(code_qc <- nfhs1:::.nfhs1_cli_main(c("questions", "drinking", "water", "--limit", "5", "--format", "csv")))
  expect_equal(code_qc, 0L)
  expect_match(paste(out_q_csv, collapse = "\n"), "water", ignore.case = TRUE)

  out_d <- capture.output(code_d <- nfhs1:::.nfhs1_cli_main(c("domains", "nutrition", "--no-color")))
  expect_equal(code_d, 0L)
  expect_match(paste(out_d, collapse = "\n"), "hw5", fixed = TRUE)

  expect_error(nfhs1:::.nfhs1_cli_main(c("no-such-cmd")), "Unknown command")
  expect_error(nfhs1:::.nfhs1_cli_main(c("indicators", "--bogus-flag")), "Unknown option")
})

test_that("CLI analysis and multi-format export work end-to-end on synthetic built fixture", {
  con <- .nfhs1_test_fixture()
  ddir <- attr(con, "nfhs_data_dir")
  nfhs1_disconnect(con)
  out_dir <- withr::local_tempdir()

  out_st <- capture.output(expect_equal(nfhs1:::.nfhs1_cli_main(c("status", ddir, "--no-color")), 0L))
  expect_match(paste(out_st, collapse = "\n"), "individual", fixed = TRUE)

  out_state <- capture.output(expect_equal(nfhs1:::.nfhs1_cli_main(c("state", "--data-dir", ddir, "--no-color")), 0L))
  expect_match(paste(out_state, collapse = "\n"), "nfhs1_state:", fixed = TRUE)

  out_v <- capture.output(expect_equal(nfhs1:::.nfhs1_cli_main(c("vars", "contraceptive", "--data-dir", ddir, "--no-color")), 0L))
  expect_match(paste(out_v, collapse = "\n"), "v312", fixed = TRUE)

  out_vf <- capture.output(expect_equal(nfhs1:::.nfhs1_cli_main(c("vars", "contraceptve", "--fuzzy", "--data-dir", ddir, "--no-color")), 0L))
  expect_match(paste(out_vf, collapse = "\n"), "v312", fixed = TRUE)

  out_l <- capture.output(expect_equal(nfhs1:::.nfhs1_cli_main(c("labels", "v312", "--table", "individual", "--data-dir", ddir, "--no-color")), 0L))
  expect_match(paste(out_l, collapse = "\n"), "sterilization", ignore.case = TRUE)
  expect_match(paste(out_l, collapse = "\n"), "Contraceptive method", fixed = TRUE)

  est_dir <- withr::local_tempdir()
  c_mk <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  DBI::dbExecute(c_mk, sprintf(
    "COPY (
       SELECT * FROM (VALUES
         (2, 1, 1000000, 1000000, 1, 3),
         (2, 2, 1000000, 1000000, 1, 3),
         (2, 1, 1000000, 1000000, 1, 3),
         (2, 2, 1000000, 1000000, 1, 0),
         (3, 1, 1000000, 1000000, 1, 3),
         (3, 2, 1000000, 1000000, 1, 0)
       ) AS t(v024, v025, v005, sweight, v502, v313)
     ) TO '%s' (FORMAT PARQUET)",
    file.path(est_dir, "individual.parquet")
  ))
  DBI::dbDisconnect(c_mk, shutdown = TRUE)
  file.copy(file.path(ddir, "labels.duckdb"), file.path(est_dir, "labels.duckdb"))

  out_est <- capture.output(expect_equal(
    nfhs1:::.nfhs1_cli_main(c("estimate", "contraception_modern", "--sort", "desc", "--top", "5", "--data-dir", est_dir, "--no-color")),
    0L
  ))
  expect_match(paste(out_est, collapse = "\n"), "Andhra Pradesh", fixed = TRUE)
  expect_match(paste(out_est, collapse = "\n"), "75.0", fixed = TRUE)
  expect_match(paste(out_est, collapse = "\n"), "India", fixed = TRUE)
  expect_match(paste(out_est, collapse = "\n"), "Assam", fixed = TRUE)
  expect_match(paste(out_est, collapse = "\n"), "50.0", fixed = TRUE)

  expect_error(
    suppressWarnings(nfhs1:::.nfhs1_cli_main(c("summary", "reproductive_health", "v025", "--state", "99", "--data-dir", ddir, "--no-color"))),
    "No state matches"
  )
  out_sc <- capture.output(expect_equal(
    suppressWarnings(nfhs1:::.nfhs1_cli_main(c("summary", "reproductive_health", "v025", "--weighted", "--data-dir", ddir, "--no-color"))),
    0L
  ))
  expect_match(paste(out_sc, collapse = "\n"), "pct", fixed = TRUE)

  out_sn <- capture.output(expect_equal(
    suppressWarnings(nfhs1:::.nfhs1_cli_main(c("summary", "nutrition", "hw5", "--by", "v025", "--weighted", "--data-dir", ddir, "--no-color"))),
    0L
  ))
  expect_match(paste(out_sn, collapse = "\n"), "mean", fixed = TRUE)

  f_csv <- file.path(out_dir, "ind.csv")
  f_tsv <- file.path(out_dir, "ind.tsv")
  f_json <- file.path(out_dir, "ind.json")
  f_pq <- file.path(out_dir, "ind.parquet")
  f_db <- file.path(out_dir, "out.duckdb")

  suppressMessages({
    expect_equal(nfhs1:::.nfhs1_cli_main(c("indicators", "stunting", "--out", f_csv)), 0L)
    expect_equal(nfhs1:::.nfhs1_cli_main(c("indicators", "stunting", "--out", f_tsv)), 0L)
    expect_equal(nfhs1:::.nfhs1_cli_main(c("indicators", "stunting", "--out", f_json)), 0L)
    expect_equal(nfhs1:::.nfhs1_cli_main(c("indicators", "stunting", "--out", f_pq)), 0L)
    expect_equal(nfhs1:::.nfhs1_cli_main(c("indicators", "stunting", "--out", f_db, "--table", "inds")), 0L)
    expect_equal(nfhs1:::.nfhs1_cli_main(c("indicators", "stunting", "--out", f_db, "--table", "inds", "--append")), 0L)
  })
  expect_true(all(file.exists(c(f_csv, f_tsv, f_json, f_pq, f_db))))
  expect_true(nrow(utils::read.csv(f_csv)) >= 1L)

  c_out <- DBI::dbConnect(duckdb::duckdb(), dbdir = f_db, read_only = TRUE)
  withr::defer(DBI::dbDisconnect(c_out, shutdown = TRUE))
  expect_equal(nrow(DBI::dbReadTable(c_out, "inds")), 2L * nrow(utils::read.csv(f_csv)))
})

test_that("CLI tables keep cells that fit exactly when other cells are cut", {
  withr::local_envvar(COLUMNS = "64")
  fits <- strrep("a", 43)
  df <- data.frame(label = c(fits, strrep("b", 90)), topic = "0123456789", stringsAsFactors = FALSE)
  out <- cli::ansi_strip(nfhs1:::.nfhs1_ui_table(df))
  width <- max(nchar(gsub("[^a]", "", strsplit(out, "\n", fixed = TRUE)[[1L]][4L])))
  expect_equal(width, 43L)
})

test_that("CLI options are checked before the data directory", {
  withr::local_envvar(NFHS1_DATA_DIR = "")
  run <- nfhs1:::.nfhs1_cli_main
  expect_error(run(c("estimate", "stunting", "--sort", "up")), "desc or asc")
  expect_error(run(c("vars", "x", "--limit", "0")), "positive integer")
  expect_error(run(c("labels", "x", "--bogus={x}")), "Unknown option")
  expect_error(run(c("indicators", "--fuzzy=maybe")), "true or false")
  expect_error(run(c("indicators", "--topic")), "requires a value")
})

test_that("a wrong --data-dir never reads other data", {
  good <- withr::local_tempdir()
  file.create(file.path(good, "individual.parquet"))
  withr::local_envvar(NFHS1_DATA_DIR = good)
  resolve <- nfhs1:::.nfhs1_cli_resolve_data_dir
  expect_equal(resolve(), normalizePath(good))
  expect_error(resolve(tempfile("no_data_")), "no Parquet files")
  expect_null(resolve(tempfile("no_data_"), required = FALSE))
})

test_that("nfhs1_install_cli() does not write to the home directory without consent", {
  withr::local_options(nfhs.non_interactive = TRUE)
  expect_error(nfhs1_install_cli(), "No launcher directory")
})

test_that("summary leaves out the DHS special codes of a continuous variable", {
  con <- .nfhs1_bare_con(
    "SELECT * FROM (VALUES (4, 1), (8, 1), (97, 1), (99, 1)) AS t(v133, v024)",
    var_labels = data.frame(table_name = "individual", variable = "v133", variable_label = "education in single years"),
    val_labels = data.frame(table_name = "individual", variable = "v133", value = 97, label = "inconsistent")
  )
  expect_equal(.nfhs1_special_from(.nfhs1_label_codes(con, "v133"), 99), 97)
  expect_null(.nfhs1_special_from(.nfhs1_label_codes(con, "v024"), 1))
})

test_that("CLI options that cannot apply are errors, not silent national estimates", {
  df <- data.frame(state = c("Kerala", "Goa"), rate = 1:2)
  expect_error(.nfhs1_cli_filter_rows(df["rate"], "rate", "Kerala"), "needs estimates by state")
  expect_error(.nfhs1_cli_filter_rows(df, "rate", "zzz"), "No state matches")
  expect_error(.nfhs1_cli_filter_rows(df[0, ], "rate"), "No estimates")
  expect_error(.nfhs1_cli_filter_rows(df, "rate", "-"), "No state matches")
  expect_equal(.nfhs1_cli_filter_rows(df, "rate", "kerala")$rate, 1)
  two <- data.frame(state = c("Tamilnadu", "Dadra & Nagar Haveli"), rate = 1:2)
  expect_equal(.nfhs1_cli_filter_rows(two, "rate", "Tamil Nadu")$rate, 1)
  expect_equal(.nfhs1_cli_filter_rows(two, "rate", "Dadra and Nagar Haveli")$rate, 2)

  expect_error(.nfhs1_cli_main(c("fertility", "Kerala")), "Unexpected argument")
  expect_error(.nfhs1_cli_main(c("indicators", "--topic", "")), "requires a value")
  expect_error(.nfhs1_cli_main(c("indicators", "--out", "x.xlsx")), "Unknown output type")
  expect_error(.nfhs1_cli_main(c("indicators", "--format", "xlsx")), "Unsupported")
  out <- capture.output(invisible(.nfhs1_cli_main(c("indicators", "--limit", "3", "--format", "tsv"))))
  expect_length(out, 4L)

  # in vars, --table selects a survey table, never the output table
  db <- withr::local_tempfile(fileext = ".duckdb")
  ctx <- .nfhs1_cli_context("vars", list(table = "individual", out = db))
  suppressMessages(ctx$emit(df))
  con <- DBI::dbConnect(.duckdb_drv(), dbdir = db)
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE))
  expect_equal(DBI::dbListTables(con), "nfhs1_vars")
})

test_that("the CLI and MCP summaries leave out the same special codes", {
  withr::local_options(nfhs1.mcp.min_cell_n = 1L)
  con <- .nfhs1_bare_con(
    "SELECT *, 1 AS v025, 1000000 AS v005, 1 AS v021, 1 AS v022, 0 AS v106, 0 AS v107
     FROM (VALUES ('a', 4, 18), ('b', 8, 18), ('c', 97, 18), ('d', 99, 2)) AS t(caseid, v133, v024)",
    var_labels = data.frame(table_name = "individual", variable = "v133", variable_label = "education in single years"),
    val_labels = data.frame(table_name = "individual", variable = "v133", value = 97, label = "inconsistent")
  )
  mcp <- nfhs1_mcp_summary_stats(con, "education", "v133")
  cli <- suppressMessages(.nfhs1_cli_run_summary(con, "education", "v133", weighted = TRUE))
  expect_equal(mcp$mean_weighted, 6)
  expect_equal(cli$mean, 6)
  expect_equal(mcp$n, 2L)
  expect_equal(nfhs1_mcp_proportion(con, "education", "v133", "gte", "5")$pct_weighted, 50)
})

test_that("--state accepts the former state names", {
  expect_equal(.nfhs1_cli_state("Orissa"), "Odisha")
  expect_equal(.nfhs1_cli_state("new delhi"), "Delhi")
  expect_equal(.nfhs1_cli_state("Tamilnadu"), "Tamilnadu")
  expect_equal(.nfhs1_cli_state("18"), "18")
  expect_null(.nfhs1_cli_state(NULL))
})

test_that("special codes come from the labels, else from the largest value", {
  expect_equal(.nfhs1_special_from(c(1, 9998), 9999), 9998)
  expect_equal(.nfhs1_special_from(numeric(), 99), 96)
  expect_equal(.nfhs1_special_from(numeric(), 99999), 99996)
  expect_null(.nfhs1_special_from(numeric(), 95))
  expect_null(.nfhs1_special_from(numeric(), 9))
  expect_null(.nfhs1_special_from(numeric(), 1500))
})

test_that("--top gives the largest values, and state names match in all spellings", {
  df <- data.frame(state = c("Tamilnadu", "Dadra & Nagar Haveli", "Goa"), value = c(1, 3, 2))
  filter <- nfhs1:::.nfhs1_cli_filter_rows
  expect_equal(filter(df, "value", top = 2)$value, c(3, 2))
  expect_equal(filter(df, "value", sort = "asc", top = 1)$value, 1)
  expect_equal(filter(df, "value", state = "dadra and nagar haveli")$value, 3)
  expect_equal(filter(df, "value", state = "Tamil Nadu")$value, 1)
})
