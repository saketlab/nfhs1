#!/usr/bin/env Rscript
# One-time conversion: NFHS1 DTA files -> Parquet + labels.duckdb
#
# Usage:
#   Rscript inst/scripts/build_nfhs1.R \
#     --dta_root ~/github/2025_NFHS_Comparative/data_NFHS1-5/NFHS1 \
#     --output_dir ~/data/nfhs1

library(nfhs1)

args <- commandArgs(trailingOnly = TRUE)

parse_args <- function(args) {
  out <- list(
    dta_root = NULL,
    output_dir = NULL,
    compression = "zstd",
    chunk_size = 50000L,
    chunk_bytes = 200e6,
    memory_limit = "512MB"
  )
  i <- 1
  while (i <= length(args)) {
    switch(args[i],
      "--dta_root" = {
        out$dta_root <- args[i + 1]
        i <- i + 2
      },
      "--output_dir" = {
        out$output_dir <- args[i + 1]
        i <- i + 2
      },
      "--compression" = {
        out$compression <- args[i + 1]
        i <- i + 2
      },
      "--chunk_size" = {
        out$chunk_size <- as.integer(args[i + 1])
        i <- i + 2
      },
      "--chunk_bytes" = {
        out$chunk_bytes <- as.numeric(args[i + 1])
        i <- i + 2
      },
      "--memory_limit" = {
        out$memory_limit <- args[i + 1]
        i <- i + 2
      },
      {
        i <- i + 1
      }
    )
  }
  out
}

cfg <- parse_args(args)

if (is.null(cfg$dta_root) || is.null(cfg$output_dir)) {
  cat(
    "Usage: Rscript build_nfhs1.R --dta_root <path> --output_dir <path>",
    "[--compression zstd|snappy] [--chunk_size 10000] [--memory_limit 1GB]\n"
  )
  quit(status = 1)
}

nfhs1_build(
  dta_root     = cfg$dta_root,
  output_dir   = cfg$output_dir,
  compression  = cfg$compression,
  chunk_size   = cfg$chunk_size,
  chunk_bytes  = cfg$chunk_bytes,
  memory_limit = cfg$memory_limit
)
