# one download per GeoJSON per session
.nfhs1_geo_cache <- new.env(parent = emptyenv())

.nfhs1_read_geo <- function(path) {
  cached <- .nfhs1_geo_cache[[path]]
  if (!is.null(cached)) {
    return(cached)
  }
  geo <- sf::st_read(path, quiet = TRUE)
  .nfhs1_geo_cache[[path]] <- geo
  geo
}

.warn_if_dup <- function(x, message) {
  if (anyDuplicated(x)) cli::cli_warn(message)
}

.nfhs1_geo_paths <- function(bharatviz_dir = NULL, data_dir = NULL) {
  if (!is.null(data_dir)) {
    dd <- normalizePath(data_dir, mustWork = TRUE)
    return(list(state = file.path(dd, "nfhs1_states.geojson"), local_custom = TRUE))
  }
  bharatviz_dir <- bharatviz_dir %||% getOption("nfhs1.bharatviz_dir")
  file_st <- "India_NFHS4_states_simplified.geojson"
  if (!is.null(bharatviz_dir)) {
    p <- file.path(normalizePath(bharatviz_dir, mustWork = TRUE), "public", file_st)
    if (!file.exists(p)) cli::cli_abort("GeoJSON not found: {.path {p}}")
    return(list(state = p, local_custom = FALSE))
  }
  list(state = paste0("https://geo.bharatviz.org/geojsons/districts/", file_st), local_custom = FALSE)
}

.nfhs1_state_geo <- function(path) {
  cached <- .nfhs1_geo_cache[[path]]
  if (!is.null(cached)) {
    return(cached)
  }
  geo <- sf::st_read(path, quiet = TRUE)
  if (!"v024" %in% names(geo)) {
    nm_col <- intersect(c("state_name", "ST_NM", "NAME_1"), names(geo))[1]
    geo$v024 <- .nfhs1_geo_state_code(geo[[nm_col]])
  }
  .nfhs1_geo_cache[[path]] <- geo
  geo
}

# states made after NFHS-1, mapped to their NFHS-1 parent
.NFHS1_STATE_PARENTS <- c(
  "Telangana" = "Andhra Pradesh",
  "Jharkhand" = "Bihar",
  "Chhattisgarh" = "Madhya Pradesh",
  "Uttarakhand" = "Uttar Pradesh",
  "Ladakh" = "Jammu & Kashmir"
)

# GeoJSON state names to NFHS-1 v024 codes; unsurveyed states give NA
.nfhs1_geo_state_code <- function(x) {
  lbl <- suppressWarnings(nfhs1_state_label(as.character(x)))
  par <- unname(.NFHS1_STATE_PARENTS[lbl])
  lbl <- ifelse(is.na(par), lbl, par)
  .NFHS1_STATES$code[match(lbl, .NFHS1_STATES$name)]
}


#' Attach NFHS-1 geometry to a summarized data frame
#'
#' Joins state boundaries to a summarized data frame from [nfhs1_by_state()].
#' By default downloads simplified India state polygons from
#' [bharatviz](https://bharatviz.org) and maps modern split states back to
#' NFHS-1 (1992-93) parent-state codes (`v024`). You can also supply a local round-specific
#' GeoJSON via `data_dir`.
#'
#' @param df Data frame with a numeric `v024` column (state).
#' @param level `"state"` (recommended) or `"district"`.
#' @param bharatviz_dir Optional path to a local bharatviz clone.
#' @param data_dir Optional local directory containing `nfhs1_states.geojson`
#'   (and `nfhs1_districts.geojson` if applicable).
#' @return An `sf` data frame with geometry and joined columns from `df`.
#' @export
nfhs1_attach_geometry <- function(df, level = c("state", "district"),
                                  bharatviz_dir = NULL, data_dir = NULL) {
  rlang::check_installed("sf", "to attach geometry.")
  level <- match.arg(level)

  if (level == "state") {
    if (!"v024" %in% names(df)) {
      cli::cli_abort(c(
        "x" = "Column {.code v024} is not in {.arg df}.",
        "i" = "For state-level geometry, {.arg df} must have a numeric {.code v024} column."
      ))
    }
    paths <- .nfhs1_geo_paths(bharatviz_dir = bharatviz_dir, data_dir = data_dir)
    if (isTRUE(paths$local_custom) && !file.exists(paths$state)) {
      cli::cli_abort("GeoJSON not found: {.path {paths$state}}")
    }
    state_geo <- .nfhs1_state_geo(paths$state)
    .warn_if_dup(df$v024, "{.arg df} has more than one row for a {.code v024}.")
    result <- dplyr::left_join(state_geo, df, by = "v024")
    join_key <- "v024"
  } else {
    if (!all(c("hv024", "shdist") %in% names(df)) && !all(c("v024", "shdist") %in% names(df))) {
      cli::cli_abort(c(
        "x" = "District-level geometry in NFHS-1 requires both a state code ({.code hv024} or {.code v024}) and {.code shdist}.",
        "i" = "{.code shdist} restarts at 1 in every state."
      ))
    }
    if (is.null(data_dir)) {
      cli::cli_abort(c(
        "x" = "District boundaries for NFHS-1 are not hosted remotely.",
        "i" = "Supply a round-appropriate {.file nfhs1_districts.geojson} via {.arg data_dir}."
      ))
    }
    geo_path <- file.path(normalizePath(data_dir, mustWork = TRUE), "nfhs1_districts.geojson")
    if (!file.exists(geo_path)) cli::cli_abort("GeoJSON not found: {.path {geo_path}}")
    dist_geo <- .nfhs1_read_geo(geo_path)
    st_col <- if ("hv024" %in% names(df)) "hv024" else "v024"
    result <- dplyr::left_join(dist_geo, df, by = c(st_col, "shdist"))
    join_key <- "shdist"
  }

  n_matched <- length(intersect(unique(df[[join_key]]), unique(result[[join_key]])))
  cli::cli_alert_success(
    "Attached geometry: {nrow(result)} {level} feature(s). {n_matched} distinct {.code {join_key}} value(s) have data."
  )
  result
}
