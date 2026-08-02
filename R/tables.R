.nfhs1_partition_tbls <- function(con) {
  cached <- attr(con, "nfhs1_partition")
  if (!is.null(cached)) {
    return(cached)
  }
  all_tbls <- DBI::dbListTables(con)
  raw <- all_tbls[!grepl("^meta_|^labels\\.", all_tbls)]
  list(
    raw   = raw[!raw %in% NFHS1_VIEW_NAMES],
    views = intersect(all_tbls, NFHS1_VIEW_NAMES)
  )
}


#' Get a lazy tbl for a table or pre-joined view
#'
#' Accepts raw data tables (`"individual"`, `"children"`, ...) and pre-joined
#' views (`"mother_child"`, `"hh_member"`, ...). See [nfhs1_tables()] and
#' [nfhs1_views()].
#'
#' @param con Connection from [nfhs1_connect()].
#' @param table Table or view name.
#'
#' @return Lazy `tbl_dbi`.
#' @export
#'
#' @examples
#' \dontrun{
#' con <- nfhs1_connect("~/data/nfhs1")
#'
#' # Raw table
#' ind <- nfhs1_table(con, "individual")
#'
#' # Pre-joined view
#' mc <- nfhs1_table(con, "mother_child")
#' mc |>
#'   dplyr::select(caseid, v024, v106, hw5) |>
#'   dplyr::collect()
#' }
nfhs1_table <- function(con, table) {
  tbls <- .nfhs1_partition_tbls(con)
  if (!table %in% c(tbls$raw, tbls$views)) {
    cli::cli_abort(c(
      "x" = "Table/view {.val {table}} not found.",
      "i" = "Data tables: {.val {tbls$raw}}",
      "i" = "Pre-joined views: {.val {tbls$views}}"
    ))
  }
  dplyr::tbl(con, table)
}


#' List raw data tables
#'
#' One table per Parquet file. For pre-joined views see [nfhs1_views()].
#'
#' @param con Connection from [nfhs1_connect()].
#' @return Character vector of table names.
#' @export
nfhs1_tables <- function(con) .nfhs1_partition_tbls(con)$raw


#' List pre-joined views
#'
#' SQL views registered at connect time. Each joins two NFHS-1 tables on
#' `caseid`; no data is copied. Returns `character(0)` if a source table was
#' missing at connect.
#'
#' @param con Connection from [nfhs1_connect()].
#' @return Character vector of view names.
#' @export
#'
#' @examples
#' \dontrun{
#' con <- nfhs1_connect("~/data/nfhs1")
#' nfhs1_views(con)
#' # [1] "mother_child"  "mother_birth"  "hh_individual"
#' #     "hh_member"
#' }
nfhs1_views <- function(con) .nfhs1_partition_tbls(con)$views
