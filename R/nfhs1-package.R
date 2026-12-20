#' nfhs1: Query NFHS-1 microdata with DuckDB and Parquet
#'
#' @description
#' Gives a light, memory-safe interface to NFHS-1 (1992-93) unit-level
#' microdata. [nfhs1_harmonize()] gives rows that the `bharatverse` package
#' pools with the other NFHS rounds.
#'
#' **Usual workflow:**
#'
#' ```r
#' # 1. One time only: download and build the Parquet files and labels.duckdb
#' nfhs1_setup(dta_dir = "~/data/nfhs1_dta", output_dir = "~/data/nfhs1")
#'
#' # Or build from Stata DTA files you already downloaded:
#' nfhs1_build(dta_root = "~/data/NFHS1", output_dir = "~/data/nfhs1")
#'
#' # 2. In each session: connect
#' con <- nfhs1_connect("~/data/nfhs1")
#'
#' # 3. Search variables, inspect domains, and run survey-weighted estimates
#' nfhs1_find(con, "stunting")
#' nfhs1_domain_info()
#' nfhs1_questions("drinking water")
#'
#' # 4. Disconnect
#' nfhs1_disconnect(con)
#' ```
#'
#' @importFrom rlang .data := %||%
#' @importFrom ggplot2 %+replace%
#' @importFrom dbplyr sql
#' @keywords internal
"_PACKAGE"

# Column names for NSE contexts (dplyr::select, dplyr::rename, and more)
utils::globalVariables(c(
  "table_name", "variable", "variable_label", "topic",
  "populated", "v024_label", "pct", "n", "value"
))
