#' nfhs1: Query NFHS-1 microdata via DuckDB and Parquet
#'
#' @description
#' Provides a lightweight interface to NFHS-1 unit-level microdata.
#'
#' **Typical workflow:**
#'
#' ```r
#' # 1. One-time: convert DTA files to Parquet + labels.duckdb
#' nfhs1_build(
#'   dta_root   = "/path/to/NFHS1",   # contains Births/, Individual/, etc.
#'   output_dir = "~/data/nfhs1"
#' )
#'
#' # 2. Every session: connect
#' con <- nfhs1_connect("~/data/nfhs1")
#'
#' # 3. Query lazily with dplyr
#' library(dplyr)
#' nfhs1_table(con, "individual") |>
#'   filter(v025 == 1) |>           # urban
#'   select(caseid, v024, v106) |>
#'   collect()
#'
#' # 4. Look up variable meanings
#' nfhs1_search_vars(con, "education")
#' nfhs1_var_label(con, "v106")
#' nfhs1_val_labels(con, "v106", as_vector = TRUE)
#'
#' # 5. Decode coded columns after collect()
#' df |> nfhs1_decode(con, v106, table = "individual")
#'
#' # 6. Disconnect
#' nfhs1_disconnect(con)
#' ```
#'
#' @importFrom rlang .data := %||%
#' @importFrom ggplot2 %+replace%
#' @importFrom dbplyr sql
#' @keywords internal
"_PACKAGE"

utils::globalVariables(c(
  "state_join", "table_name", "variable", "variable_label", "topic", "populated",
  "caseid", "v024", "shdist", "v025", "bord", "sex", "b4",
  "parity", "sequence", "n", "similarity", "value", "label"
))
