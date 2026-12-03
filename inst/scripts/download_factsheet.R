#!/usr/bin/env Rscript
# Download the official NFHS-1 (1992-93) India Fact Sheet / Key Findings PDF (SR162).
# Usage: Rscript inst/scripts/download_factsheet.R [dest_dir]

args <- commandArgs(trailingOnly = TRUE)
dest <- if (length(args) >= 1L && nzchar(args[[1L]])) args[[1L]] else "data-raw/factsheet"
overwrite <- "--overwrite" %in% args

url <- "https://www.dhsprogram.com/pubs/pdf/SR162/SR162.pdf"
filename <- "NFHS1_India_Key_Findings_SR162.pdf"

dir.create(dest, recursive = TRUE, showWarnings = FALSE)
target <- file.path(normalizePath(dest), filename)

if (file.exists(target) && !overwrite) {
  message("Already downloaded: ", target)
  quit(status = 0L)
}

options(timeout = max(600, getOption("timeout")))
message("Downloading NFHS-1 India Fact Sheet PDF from ", url, " ...")
tmp <- paste0(target, ".tmp")
status <- utils::download.file(url, tmp, mode = "wb", quiet = TRUE)
if (!identical(as.integer(status), 0L) || !file.exists(tmp) || file.size(tmp) == 0) {
  unlink(tmp)
  stop("Failed to download ", url)
}
file.rename(tmp, target)
message(sprintf("Saved %s (%.2f MB)", target, file.size(target) / 2^20))
