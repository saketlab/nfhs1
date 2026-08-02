#!/usr/bin/env Rscript
# Memory smoke test: exercise every nfhs1 query path against real data and
# assert the whole R process stays under a peak-RSS budget (default 2GB).
#
#   Rscript inst/scripts/memory_smoke.R [data_dir] [budget_mb]

suppressPackageStartupMessages({
  library(nfhs1)
  library(dplyr)
})

args <- commandArgs(trailingOnly = TRUE)
data_dir <- if (length(args) >= 1) args[[1]] else path.expand("~/data/nfhs1")
budget_mb <- if (length(args) >= 2) as.numeric(args[[2]]) else 2048

peak_mb <- function() {
  if (!file.exists("/proc/self/status")) {
    return(NA_real_)
  }
  hwm <- grep("^VmHWM:", readLines("/proc/self/status"), value = TRUE)
  as.numeric(gsub("[^0-9]", "", hwm)) / 1024
}

step <- function(label, expr) {
  t0 <- proc.time()[["elapsed"]]
  force(expr)
  cat(sprintf(
    "  %-42s %6.1fs  peak %7.0f MB\n",
    label, proc.time()[["elapsed"]] - t0, peak_mb()
  ))
}

cat("nfhs1 memory smoke test\n")
cat("  data_dir:", data_dir, "\n")
cat("  budget:  ", budget_mb, "MB\n\n")

con <- nfhs1_connect(data_dir, memory_limit = "1GB")
on.exit(nfhs1_disconnect(con), add = TRUE)

step("nfhs1_tables + nfhs1_views", {
  stopifnot(length(nfhs1_tables(con)) == 7L)
  stopifnot(all(c("mother_child", "mother_birth", "hh_individual", "hh_member")
  %in% nfhs1_views(con)))
})

step("full scan of widest view (hh_individual)", {
  n <- nfhs1_table(con, "hh_individual") |>
    summarise(n = n()) |>
    pull(n)
  stopifnot(n > 0)
})

step("group-by-state over mother_child", {
  res <- nfhs1_table(con, "mother_child") |>
    filter(hw5 > -600L, hw5 < 600L) |>
    nfhs1_by_state() |>
    summarise(
      pct_stunted = mean(as.integer(hw5 < -200L), na.rm = TRUE),
      n = n(), .groups = "drop"
    ) |>
    collect()
  stopifnot(nrow(res) > 10)
})

step("group-by-district over hh_member", {
  res <- nfhs1_table(con, "hh_member") |>
    nfhs1_by_district() |>
    summarise(n = n(), .groups = "drop") |>
    collect()
  stopifnot("hv024" %in% names(res), "shdist" %in% names(res))
  stopifnot(nrow(res) > 300)
})

for (d in nfhs1_domains()) {
  step(paste0("nfhs1_domain('", d, "', decode = TRUE)"), {
    res <- nfhs1_domain(con, d)
    stopifnot(nrow(res) > 0)
    rm(res)
  })
}

step("nfhs1_birth_sequences(by = 'state')", {
  res <- nfhs1_birth_sequences(con, by = "state")
  stopifnot(nrow(res) > 0)
})

step("nfhs1_cross + collect", {
  res <- nfhs1_cross(con, c("hw5", "v106")) |>
    filter(!is.na(hw5), !is.na(v106)) |>
    collect()
  stopifnot(nrow(res) > 0)
})

step("nfhs1_find (substring + fuzzy)", {
  stopifnot(nrow(nfhs1_find(con, "education")) > 0)
  stopifnot(nrow(nfhs1_find(con, "educaton", fuzzy = TRUE)) > 0)
})

step("nfhs1_decode (lazy) + labels", {
  res <- nfhs1_table(con, "individual") |>
    select(caseid, v025) |>
    nfhs1_decode(con, v025, table = "individual") |>
    head(100) |>
    collect()
  stopifnot("v025_label" %in% names(res), !all(is.na(res$v025_label)))
  stopifnot(nrow(nfhs1_val_labels(con, "v106")) > 0)
})

step("nfhs1_var_manifest (all tables)", {
  m <- nfhs1_var_manifest(con)
  stopifnot(nrow(m) > 1000)
})

step("nfhs1_codebook(browse = FALSE)", {
  cb <- nfhs1_codebook(con, table = "individual", browse = FALSE)
  stopifnot(nrow(cb) > 100)
})

step("nfhs1_svydesign on nutrition domain", {
  if (requireNamespace("survey", quietly = TRUE)) {
    d <- nfhs1_domain(con, "nutrition", decode = FALSE) |>
      filter(hw5 > -600L, hw5 < 600L) |>
      collect() |>
      mutate(stunted = as.integer(hw5 < -200L))
    est <- survey::svymean(~stunted, nfhs1_svydesign(d))
    stopifnot(is.finite(coef(est)[["stunted"]]))
  } else {
    cat("    (survey not installed, skipped)\n")
  }
})

peak <- peak_mb()
cat(sprintf("\nPeak RSS: %.0f MB (budget %.0f MB)\n", peak, budget_mb))
if (!is.na(peak) && peak > budget_mb) {
  stop(sprintf("FAIL: peak RSS %.0f MB exceeds %.0f MB budget", peak, budget_mb))
}
cat("PASS\n")
