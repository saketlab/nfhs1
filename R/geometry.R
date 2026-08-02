#' Attach NFHS-1 geometry to a summarised data frame
#'
#' Joins state or district boundaries to a data frame produced by
#' `nfhs1_by_state()` or `nfhs1_by_district()`. Returns an `sf` object
#' ready for `ggplot2::geom_sf()`.
#'
#' ## Geometry source
#'
#' Looks for corrected GeoJSON files (`nfhs1_states.geojson`,
#' `nfhs1_districts.geojson`) in the data directory set by
#' [nfhs1_connect()] or `options(nfhs1.data_dir = ...)`. These files are
#' produced by `inst/scripts/build_geometry.R`, which downloads the
#' bharatviz.org originals and applies fixes:
#'
#' * Adds numeric `v024` state codes for direct joins
#' * Renames `reg_code` to `shdist` to match the DTA variable
#' * Fixes UP Hamirpur (`reg_code` 28 -> 168)
#' * Normalises state names ("Himanchal" -> "Himachal", "&" -> "and",
#'   "New Delhi" -> "Delhi")
#'
#' ## Join keys
#'
#' * state: joins on `v024` (DHS state code, 1-36)
#' * district: joins on `shdist`
#'
#' ## District joins need a state code too
#'
#' NFHS-1's `shdist` is a **within-state** district code that restarts at 1 in
#' every state (56 distinct values, 393 distinct `(hv024, shdist)` pairs), so a
#' district GeoJSON keyed on `shdist` alone cannot be joined correctly. Any
#' round-appropriate district file you supply must carry the state code as
#' well, and you must join on the pair. Combined with the boundary caveat
#' below, district mapping is not usable out of the box for NFHS-1.
#'
#' @section Boundary caveat:
#' NFHS-1 state codes (`v024`) predate the creation of Chhattisgarh, Jharkhand,
#' Uttarakhand and Telangana, so the bharatviz NFHS-4 boundary files are **not**
#' directly applicable. Supply round-appropriate GeoJSON before mapping.
#'
#' @param df Data frame with a `v024` column (state) or `shdist` column
#'   (district). Typically the result of a `collect()` +
#'   `nfhs1_by_state()` or `nfhs1_by_district()` pipeline.
#' @param level `"state"` or `"district"`.
#' @param data_dir Directory containing the corrected GeoJSON files. Defaults
#'   to `getOption("nfhs1.data_dir")`.
#'
#' @return An `sf` data frame: one row per geographic unit, geometry column
#'   attached, columns from `df` added. Units without a match in `df` have `NA`
#'   for the data columns (so every map feature is drawn).
#' @export
#'
#' @examples
#' \dontrun{
#' con <- nfhs1_connect("~/data/nfhs1")
#'
#' # State map of stunting prevalence
#' pct_stunted <- nfhs1_domain(con, "nutrition", decode = FALSE) |>
#'   nfhs1_by_state() |>
#'   dplyr::summarise(pct_stunted = mean(as.integer(hw5 < -200L), na.rm = TRUE) * 100) |>
#'   dplyr::collect()
#'
#' map_sf <- nfhs1_attach_geometry(pct_stunted,
#'   level = "state",
#'   data_dir = "~/data/nfhs1"
#' )
#'
#' ggplot2::ggplot(map_sf, ggplot2::aes(fill = pct_stunted)) +
#'   ggplot2::geom_sf(colour = "white", linewidth = 0.3) +
#'   ggplot2::scale_fill_distiller(palette = "YlOrRd", direction = 1) +
#'   theme_nfhs1()
#'
#' # District map
#' edu_dist <- nfhs1_domain(con, "education", decode = FALSE) |>
#'   nfhs1_by_district() |>
#'   dplyr::summarise(mean_schooling = mean(v133, na.rm = TRUE)) |>
#'   dplyr::collect()
#'
#' map_sf <- nfhs1_attach_geometry(edu_dist,
#'   level = "district",
#'   data_dir = "~/data/nfhs1"
#' )
#' }
nfhs1_attach_geometry <- function(df, level = c("state", "district"),
                                  data_dir = getOption("nfhs1.data_dir")) {
  if (!requireNamespace("sf", quietly = TRUE)) {
    cli::cli_abort(c(
      "x" = "Package {.pkg sf} is required for geometry attachment.",
      "i" = "Install it with {.code install.packages(\"sf\")}."
    ))
  }

  level <- match.arg(level)

  if (is.null(data_dir)) {
    cli::cli_abort(c(
      "x" = "{.arg data_dir} is NULL.",
      "i" = "Set it with {.code options(nfhs1.data_dir = '/path/to/nfhs1')}",
      "i" = "or pass it explicitly."
    ))
  }
  data_dir <- normalizePath(data_dir, mustWork = TRUE)

  if (level == "state") {
    if (!"v024" %in% names(df)) {
      cli::cli_abort(c(
        "x" = "Column {.code v024} not found in {.arg df}.",
        "i" = "State-level geometry requires a numeric {.code v024} column.",
        "i" = "Use {.code nfhs1_by_state()} before {.fn dplyr::summarise}."
      ))
    }

    geo_path <- file.path(data_dir, "nfhs1_states.geojson")
    .check_geo_file(geo_path)

    state_geo <- sf::st_read(geo_path, quiet = TRUE)
    result <- dplyr::left_join(state_geo, df, by = "v024")
  } else {
    if (!"shdist" %in% names(df)) {
      cli::cli_abort(c(
        "x" = "Column {.code shdist} not found in {.arg df}.",
        "i" = "District-level geometry requires an {.code shdist} column.",
        "i" = "Use {.code nfhs1_by_district()} before {.fn dplyr::summarise}."
      ))
    }

    geo_path <- file.path(data_dir, "nfhs1_districts.geojson")
    .check_geo_file(geo_path)

    dist_geo <- sf::st_read(geo_path, quiet = TRUE)
    result <- dplyr::left_join(dist_geo, df, by = "shdist")
  }

  join_key <- if (level == "state") "v024" else "shdist"
  n_matched <- sum(df[[join_key]] %in% result[[join_key]])
  cli::cli_alert_success(
    "Geometry attached: {nrow(result)} {level} feature(s), {n_matched} of {nrow(df)} data rows matched."
  )

  result
}


.check_geo_file <- function(path) {
  if (!file.exists(path)) {
    cli::cli_abort(c(
      "x" = "GeoJSON not found: {.path {path}}",
      "i" = "Run {.code Rscript inst/scripts/build_geometry.R --output_dir <data_dir>} to create it."
    ))
  }
}
