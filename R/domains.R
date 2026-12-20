NFHS1_DOMAINS <- list(
  nutrition = list(
    view = "mother_child",
    decode_table = "individual",
    design = "individual",
    category = "Health & nutrition",
    description = "Child stunting, wasting and underweight z-scores with maternal nutrition variables.",
    vars = c("caseid", "v024", "v025", "hw5", "hw8", "hw11"),
    decode_vars = c("v024", "v025")
  ),
  reproductive_health = list(
    view = "individual",
    decode_table = "individual",
    design = "individual",
    category = "Demography & fertility",
    description = "Contraceptive use, unmet need for family planning (v626), parity and pregnancy status.",
    vars = c("caseid", "v024", "v025", "v012", "v201", "v312", "v313", "v302", "v213", "v626"),
    decode_vars = c("v024", "v025", "v312")
  ),
  education = list(
    view = "individual",
    decode_table = "individual",
    design = "individual",
    category = "Socioeconomic & education",
    description = "Women's educational attainment level, highest year and single years of schooling.",
    vars = c("caseid", "v024", "v025", "v106", "v107", "v133"),
    decode_vars = c("v024", "v025", "v106")
  ),
  wealth = list(
    view = "wealth",
    decode_table = "wealth",
    design = NULL,
    category = "Socioeconomic & education",
    description = "Standalone household wealth index table (join on whhid = hhid, or use hh_wealth view).",
    vars = c("whhid", "wlthindf", "wlthind5"),
    decode_vars = "wlthind5"
  ),
  marriage = list(
    view = "individual",
    decode_table = "individual",
    design = "individual",
    category = "Demography & fertility",
    description = "Marital status, age at first cohabitation and union timing.",
    vars = c("caseid", "v024", "v025", "v501", "v511", "v508", "v011", "v012"),
    decode_vars = c("v024", "v025", "v501")
  ),
  births = list(
    view = "births",
    decode_table = "births",
    design = "individual",
    category = "Demography & fertility",
    description = "Full birth history records: birth order, sex, date of birth, survival and age at death.",
    vars = c("caseid", "v024", "v025", "bord", "b4", "b3", "b5", "b7"),
    decode_vars = c("v024", "v025", "b4", "b5")
  ),
  household = list(
    view = "household",
    decode_table = "household",
    design = "household",
    category = "Household & living conditions",
    description = "Electricity, drinking water, sanitation, cooking fuel and household wealth.",
    vars = c("hhid", "hv024", "shdist", "hv025", "hv201", "hv205", "hv206"),
    decode_vars = c("hv024", "shdist", "hv025", "hv201", "hv205", "hv206")
  ),
  maternal_health = list(
    view = "children",
    decode_table = "children",
    design = "individual",
    category = "Maternal & child health",
    description = "Antenatal care visits, institutional delivery, C-section and birth weight.",
    vars = c("caseid", "v024", "v025", "m2a", "m2b", "m14", "m15", "m17", "m18", "m19"),
    decode_vars = c("v024", "v025", "m15", "m17")
  ),
  child_health = list(
    view = "children",
    decode_table = "children",
    design = "individual",
    category = "Maternal & child health",
    description = "Childhood vaccinations (BCG, DPT, measles), diarrhoea, fever and ARI symptoms.",
    vars = c("caseid", "v024", "v025", "b4", "b5", "h2", "h3", "h5", "h7", "h9", "h11", "h22", "h31"),
    decode_vars = c("v024", "v025", "b4", "b5", "h11", "h22")
  )
)


.nfhs1_domain_design <- function(spec) {
  if (is.null(spec$design)) {
    return(NULL)
  }
  d <- .NFHS1_DESIGN[[spec$design]]
  if (!is.null(spec$weight)) d[["weight"]] <- spec$weight
  d
}

.nfhs1_domain_design_cols <- function(spec) {
  if (is.null(spec$design)) {
    return(character())
  }
  unique(c(unname(.NFHS1_DESIGN[[spec$design]][c("weight", "psu", "strata")]), spec$weight))
}


#' List available research domains
#'
#' @param details If `TRUE`, return a metadata tibble with category,
#'   description, backing view, recode design and variable count (same as
#'   [nfhs1_domain_info()]). Default `FALSE` returns a character vector of
#'   domain names.
#' @return Character vector of domain names, or a tibble when `details = TRUE`.
#' @seealso [nfhs1_domain_info()], [nfhs1_domain()]
#' @export
#'
#' @examples
#' nfhs1_domains()
#' nfhs1_domains(details = TRUE)
nfhs1_domains <- function(details = FALSE) {
  if (isTRUE(details)) {
    return(nfhs1_domain_info())
  }
  names(NFHS1_DOMAINS)
}


#' Describe all research domains and their survey recodes
#'
#' Returns a structured catalog of all ready-made domains in `nfhs1`, grouped
#' by topic category, with the backing table/view, survey recode design,
#' recommended weight column, and number of variables.
#'
#' @return Tibble with columns `domain`, `category`, `description`, `view`,
#'   `recode`, `weight`, `n_vars`.
#' @seealso [nfhs1_domains()], [nfhs1_domain()]
#' @export
#'
#' @examples
#' nfhs1_domain_info()
nfhs1_domain_info <- function() {
  nms <- names(NFHS1_DOMAINS)
  tibble::tibble(
    domain = nms,
    category = unname(vapply(NFHS1_DOMAINS, function(x) x$category %||% "Other", character(1))),
    description = unname(vapply(NFHS1_DOMAINS, function(x) x$description %||% "", character(1))),
    view = unname(vapply(NFHS1_DOMAINS, `[[`, character(1), "view")),
    recode = unname(vapply(NFHS1_DOMAINS, function(x) x$design %||% NA_character_, character(1))),
    weight = unname(vapply(NFHS1_DOMAINS, function(x) .nfhs1_domain_design(x)[["weight"]] %||% NA_character_, character(1))),
    n_vars = unname(vapply(NFHS1_DOMAINS, function(x) length(x$vars), integer(1)))
  )
}


.check_domain <- function(domain, hint = "Available: {.val {nfhs1_domains()}}") {
  .check_scalar_string(domain, "domain")
  if (!domain %in% names(NFHS1_DOMAINS)) {
    cli::cli_abort(c("x" = "Unknown domain {.val {domain}}.", "i" = hint), call = rlang::caller_env())
  }
}


#' Get a pre-selected variable set for a research domain
#'
#' Gives a lazy tbl with the primary variables for a topic. `decode = TRUE`
#' collects the data and adds `_label` columns for factor variables.
#' `decode = FALSE` (default) gives a lazy `tbl_dbi` so DuckDB computes
#' summaries before collecting.
#'
#' Weighted domains automatically include the survey design variables for their
#' recode (for example `v005`/`v021`/`v022` for women's domains),
#' ready to pass directly to [nfhs1_svydesign()] after `dplyr::collect()`.
#'
#' @param con Connection from [nfhs1_connect()].
#' @param domain One of [nfhs1_domains()]. Run [nfhs1_domain_info()] to browse
#'   domains by category.
#' @param decode If `TRUE`, collects and decodes factor variables. Default
#'   `FALSE` returns a lazy `tbl_dbi`.
#'
#' @return Lazy `tbl_dbi` (`decode = FALSE`) or in-memory tibble with `_label`
#'   columns (`decode = TRUE`).
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs1.data_dir"))
#' con <- nfhs1_connect()
#' nfhs1_domain(con, "education", decode = FALSE)
#' nfhs1_disconnect(con)
nfhs1_domain <- function(con, domain, decode = FALSE) {
  .check_domain(domain)
  .nfhs1_check_con(con, require_labels = isTRUE(decode))

  spec <- NFHS1_DOMAINS[[domain]]
  avail <- .nfhs1_fields(con, spec$view)
  lazy <- .nfhs1_tbl(con, spec$view)
  dcols <- .nfhs1_domain_design_cols(spec)
  vars <- unique(c(spec$vars, dcols))
  sel_vars <- vars[vars %in% avail]
  missing <- vars[!vars %in% avail]

  required <- unique(c(dcols, spec$decode_vars))
  missing_required <- intersect(missing, required)
  if (length(missing_required) > 0) {
    cli::cli_abort(c(
      "x" = "Domain {.val {domain}}: required column{?s} not in view {.val {spec$view}}: {.val {missing_required}}",
      "i" = "Survey design columns and decode targets must be present. Build the data again or use a different view."
    ))
  }

  missing_optional <- setdiff(missing, required)
  if (length(missing_optional) > 0) {
    cli::cli_warn("Domain {.val {domain}}: these optional variables are not available and are not in the result: {.val {missing_optional}}")
  }

  lazy <- dplyr::select(lazy, dplyr::all_of(sel_vars))

  if (!decode) {
    return(lazy)
  }

  for (v in spec$decode_vars) {
    if (v %in% sel_vars) {
      lazy <- nfhs1_decode(lazy, con, !!rlang::sym(v), table = spec$decode_table)
    }
  }
  dplyr::collect(lazy)
}
