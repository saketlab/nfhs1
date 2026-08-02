# DuckDB's SET and COPY take no bind parameters, so paths are pasted in.
.sql_str <- function(x) gsub("'", "''", x, fixed = TRUE)


.check_count <- function(x, arg, allow_null = FALSE) {
  if (allow_null && is.null(x)) {
    return(NULL)
  }
  if (length(x) != 1L || is.na(x) || x < 1) {
    cli::cli_abort("{.arg {arg}} must be a positive integer{if (allow_null) ' or NULL' else ''}.")
  }
  as.integer(x)
}


# "512MB" -> 512e6.
.parse_bytes <- function(memory_limit) {
  unit <- sub("^[0-9.]+", "", memory_limit)
  as.numeric(sub("(KB|MB|GB|TB)$", "", memory_limit)) *
    c(KB = 1e3, MB = 1e6, GB = 1e9, TB = 1e12)[[unit]]
}


.check_memory_limit <- function(memory_limit) {
  if (length(memory_limit) != 1L || is.na(memory_limit)) {
    cli::cli_abort("{.arg memory_limit} must look like {.val 512MB} or {.val 1GB}.")
  }
  memory_limit <- toupper(memory_limit)
  if (!grepl("^[0-9.]+(KB|MB|GB|TB)$", memory_limit)) {
    cli::cli_abort("{.arg memory_limit} must look like {.val 512MB} or {.val 1GB}.")
  }
  memory_limit
}


# Without a writable temp_directory DuckDB aborts instead of spilling. Left
# alone it also starts one thread per core, each with its own buffers.
.duckdb_tune <- function(con, memory_limit, temp_directory, threads) {
  dir.create(temp_directory, recursive = TRUE, showWarnings = FALSE)
  DBI::dbExecute(con, sprintf("SET memory_limit = '%s'", memory_limit))
  DBI::dbExecute(con, sprintf(
    "SET temp_directory = '%s'", .sql_str(normalizePath(temp_directory))
  ))
  if (!is.null(threads)) {
    DBI::dbExecute(con, sprintf("SET threads = %d", threads))
  }
  invisible(con)
}


# rows x cols x 8 <= chunk_bytes, capped by chunk_size. Recode widths span
# 3 to 6482 columns, so a fixed row count costs wildly different memory.
.rows_per_chunk <- function(n_cols, chunk_size, chunk_bytes) {
  max(1000L, min(chunk_size, as.integer(chunk_bytes / (max(n_cols, 1L) * 8))))
}


#' Extract calendar year from a DHS century-month code
#'
#' DHS stores dates as "century-month codes" (CMC): months elapsed since
#' January 1900. Example CMC variables: `v508` (first cohabitation), `v509`
#' (marriage), `b3` (child's date of birth).
#'
#' @param cmc Integer or numeric vector of CMC values.
#' @return Integer vector of calendar years.
#' @export
#'
#' @examples
#' nfhs1_cmc_year(1404) # => 2016
#' nfhs1_cmc_year(NA) # => NA
nfhs1_cmc_year <- function(cmc) {
  1900L + as.integer((cmc - 1L) %/% 12L)
}


#' Extract calendar month from a DHS century-month code
#'
#' @param cmc Integer or numeric vector of CMC values.
#' @return Integer vector of months (1 = January, 12 = December).
#' @export
#'
#' @examples
#' nfhs1_cmc_month(1404) # => 12 (December)
#' nfhs1_cmc_month(1405) # => 1  (January)
nfhs1_cmc_month <- function(cmc) {
  ((as.integer(cmc) - 1L) %% 12L) + 1L
}


#' Convert a DHS century-month code to a Date
#'
#' @param cmc Integer or numeric vector of CMC values.
#' @return `Date` vector, set to the first of each month.
#' @export
#'
#' @examples
#' nfhs1_cmc_date(1404) # => "2016-12-01"
nfhs1_cmc_date <- function(cmc) {
  as.Date(paste(nfhs1_cmc_year(cmc), nfhs1_cmc_month(cmc), "01", sep = "-"))
}


#' Group a tbl by state
#'
#' Adds `v024` to the grouping of a lazy or in-memory tbl. Call
#' `nfhs1_decode(con, v024, table = "individual")` after `collect()` to add
#' state name labels.
#'
#' @param tbl A lazy `tbl_dbi` or collected data frame.
#' @return The same tbl with `v024` added to the grouping.
#' @export
#'
#' @examples
#' \dontrun{
#' con <- nfhs1_connect("~/data/nfhs1")
#' nfhs1_domain(con, "nutrition", decode = FALSE) |>
#'   nfhs1_by_state() |>
#'   dplyr::summarise(
#'     pct_stunted = mean(as.integer(hw5 < -200L), na.rm = TRUE),
#'     n = dplyr::n()
#'   ) |>
#'   dplyr::collect() |>
#'   nfhs1_decode(con, v024, table = "individual")
#' }
nfhs1_by_state <- function(tbl) {
  existing <- dplyr::group_vars(tbl)
  dplyr::group_by(tbl, dplyr::across(dplyr::any_of(c(existing, "v024"))))
}


#' Group a tbl by district (within state)
#'
#' Adds whichever of `v024`, `hv024` and `shdist` the tbl actually has to the
#' grouping.
#'
#' ## `shdist` is a within-state code
#'
#' Unlike NFHS-5's `sdist`, NFHS-1's `shdist` restarts at 1 in every state:
#' there are only 56 distinct `shdist` values but 393 distinct
#' `(hv024, shdist)` pairs. **`shdist` is therefore never a district key on its
#' own** - grouping by it alone silently merges, say, district 1 of Bihar with
#' district 1 of Kerala. This function always carries the state code alongside
#' it (`hv024` on the household tables, `v024` on the woman's tables).
#'
#' `shdist` exists only on `household` / `household_member` (and the
#' `hh_individual` / `hh_member` views). NFHS-1's woman's recode carries no
#' district at all, so on those tables this degrades to state grouping.
#'
#' After `collect()`, decode the state code:
#' ```r
#' |> nfhs1_decode(con, hv024, table = "household")
#' ```
#'
#' @param tbl A lazy `tbl_dbi` or collected data frame.
#' @return The same tbl with the available geography columns added to the
#'   grouping.
#' @export
#'
#' @examples
#' \dontrun{
#' con <- nfhs1_connect("~/data/nfhs1")
#'
#' # True district grouping: household tables carry hv024 + shdist
#' nfhs1_table(con, "hh_member") |>
#'   nfhs1_by_district() |>
#'   dplyr::summarise(n = dplyr::n(), .groups = "drop") |>
#'   dplyr::collect() |>
#'   nfhs1_decode(con, hv024, table = "household")
#'
#' # Woman's recode has no district; this degrades to state grouping
#' nfhs1_domain(con, "education", decode = FALSE) |>
#'   nfhs1_by_district() |>
#'   dplyr::summarise(mean_schooling = mean(v133, na.rm = TRUE)) |>
#'   dplyr::collect() |>
#'   nfhs1_decode(con, v024, table = "individual")
#' }
nfhs1_by_district <- function(tbl) {
  existing <- dplyr::group_vars(tbl)
  keys <- c(existing, "v024", "hv024", "shdist")
  present <- intersect(keys, colnames(tbl))
  if ("shdist" %in% present && !any(c("v024", "hv024") %in% present)) {
    cli::cli_warn(c(
      "!" = "Grouping by {.code shdist} without a state code.",
      "i" = "NFHS-1 {.code shdist} restarts at 1 in every state, so districts
             from different states will be merged."
    ))
  }
  dplyr::group_by(tbl, dplyr::across(dplyr::any_of(keys)))
}


#' Tabulate child gender sequences by parity
#'
#' Reads each mother's birth history, sorts by `bord` (birth order), and builds
#' a gender string per mother: `"M"` for male, `"F"` for female. `"MMF"` means
#' two boys followed by a girl. Counts sequences within parity groups,
#' optionally by state or district.
#'
#' @param con Connection from [nfhs1_connect()].
#' @param by `NULL` (national), `"state"`, or `"district"`. Use
#'   [nfhs1_decode()] after the call to add label columns.
#' @param max_parity Drop sequences longer than this. Default `8`.
#'   Set to `Inf` to keep all.
#'
#' @return Tibble with columns `parity`, `sequence`, `n` (plus `v024`/`shdist`
#'   when `by` is set). Sorted by parity, then descending count.
#' @export
#'
#' @examples
#' \dontrun{
#' con <- nfhs1_connect("~/data/nfhs1")
#'
#' # National gender sequences - all parities
#' nfhs1_birth_sequences(con)
#'
#' # Parity-2 only: MM vs MF vs FM vs FF
#' nfhs1_birth_sequences(con) |>
#'   dplyr::filter(parity == 2)
#'
#' # State breakdown for parity 1 and 2
#' nfhs1_birth_sequences(con, by = "state") |>
#'   dplyr::filter(parity <= 2) |>
#'   nfhs1_decode(con, v024, table = "individual")
#' }
nfhs1_birth_sequences <- function(con, by = NULL, max_parity = 8L) {
  if (!is.null(by)) by <- match.arg(by, c("state", "district"))

  births <- nfhs1_table(con, "births") |>
    dplyr::filter(!is.na(.data$b4)) |>
    dplyr::mutate(sex = dplyr::if_else(.data$b4 == 1L, "M", "F")) |>
    dplyr::select("caseid", "bord", "sex")

  geo_cols <- switch(by %||% "none",
    state    = "v024",
    district = c("v024", "shdist"),
    "none"   = character(0)
  )
  if (length(geo_cols) > 0) {
    ind <- nfhs1_table(con, "individual")
    geo_cols <- intersect(geo_cols, colnames(ind))
    if (identical(by, "district") && !"shdist" %in% geo_cols) {
      cli::cli_warn(c(
        "!" = "NFHS-1's woman's recode has no district column.",
        "i" = "{.code by = \"district\"} degrades to state grouping."
      ))
    }
    geo <- dplyr::select(ind, dplyr::all_of(c("caseid", geo_cols)))
    births <- dplyr::left_join(births, geo, by = "caseid")
  }

  mother_group <- c(geo_cols, "caseid")

  seqs <- births |>
    dplyr::group_by(dplyr::across(dplyr::all_of(mother_group))) |>
    dplyr::summarise(
      parity   = dplyr::n(),
      sequence = dplyr::sql("STRING_AGG(sex, '' ORDER BY bord)"),
      .groups  = "drop"
    )

  if (is.finite(max_parity)) {
    seqs <- dplyr::filter(seqs, .data$parity <= max_parity)
  }

  count_group <- c(geo_cols, "parity", "sequence")

  seqs |>
    dplyr::group_by(dplyr::across(dplyr::all_of(count_group))) |>
    dplyr::summarise(n = dplyr::n(), .groups = "drop") |>
    dplyr::arrange(.data$parity, dplyr::desc(.data$n)) |>
    dplyr::collect()
}
