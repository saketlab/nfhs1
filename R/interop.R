# bharatversh pools these rows; every nfhsX_harmonize() returns the same columns
# NFHS-1 fallbacks: wealth from hh_wealth, NCHS z-scores without hw70-hw72, v312 without v313, no anemia


#' Harmonized rows of one domain for cross-round pooling
#'
#' Returns one domain with the column names and 0/1 coding that
#' `nfhs1_harmonize()` to `nfhs5_harmonize()` share. The cross-round
#' functions in the `bharatversh` package (`bharatversh_nfhs_pool()`,
#' `bharatversh_nfhs_compare()`) call it for each round.
#'
#' NFHS-1 has some round-specific sources. Wealth (`v190`, `v191`) comes from
#' the separate `hh_wealth` table, joined on state, cluster and household.
#' `cooking_fuel_code` is `sh030`, with NFHS-1 codes. Child z-scores use the NCHS reference
#' (`hw5`, `hw8`, `hw11`) when the WHO columns are absent; `zscore_ref` tells
#' which. Contraception uses `v312` when `v313` is absent. Unmet need uses
#' `v626`. NFHS-1 has no anemia module, thus `"anemia"` gives 0 rows and a
#' warning.
#'
#' @param con Connection from [nfhs1_connect()].
#' @param domain One of `"nutrition"`, `"anemia"`, `"education"`, `"wealth"`,
#'   `"reproductive_health"`, `"marriage"`, `"births"`, `"household"`.
#' @return A tibble with `round`, `round_num`, `survey_year`, `state` (NFHS-1
#'   label), `region`, `residence`, `weight` (already divided by `1e6`), `psu`,
#'   `strata` and the domain columns.
#' @examplesIf !is.null(getOption("nfhs1.data_dir"))
#' con <- nfhs1_connect()
#' df <- nfhs1_harmonize(con, "education")
#' nfhs1_disconnect(con)
#' @export
nfhs1_harmonize <- function(con,
                            domain = c(
                              "nutrition", "anemia", "education", "wealth",
                              "reproductive_health", "marriage", "births", "household"
                            )) {
  domain <- match.arg(domain)

  pick_col <- function(df, name) {
    if (name %in% names(df)) df[[name]] else rep(NA_real_, nrow(df))
  }

  design_cols <- function(recode) {
    .NFHS1_DESIGN[[recode]][c("state", "res", "weight", "psu", "strata")]
  }

  # the women's recode has no v190/v191; take them from the household wealth table
  read_cols <- function(view, recode, extra) {
    tbl <- .nfhs1_tbl(con, view)
    avail <- .nfhs1_fields(con, view)
    if (recode == "individual" && "v190" %in% extra && !"v190" %in% avail && "hh_wealth" %in% nfhs1_views(con)) {
      w <- dplyr::select(.nfhs1_tbl(con, "hh_wealth"),
        v024 = "hv024", v001 = "hv001", v002 = "hv002", v190 = "wlthind5", v191 = "wlthindf"
      )
      tbl <- dplyr::left_join(tbl, w, by = c("v024", "v001", "v002"))
      avail <- c(avail, "v190", "v191")
    }
    want <- intersect(c(design_cols(recode), extra), avail)
    dplyr::collect(dplyr::select(tbl, dplyr::all_of(unname(want))))
  }

  meta_cols <- function(df, d) {
    st_code <- pick_col(df, d[["state"]])
    res_code <- pick_col(df, d[["res"]])
    wt_val <- pick_col(df, d[["weight"]])
    psu_val <- pick_col(df, d[["psu"]])
    str_val <- pick_col(df, d[["strata"]])
    # label the few distinct codes, not every row
    u <- unique(st_code)
    i <- match(st_code, u)
    tibble::tibble(
      round = rep("NFHS-1", nrow(df)),
      round_num = rep(1L, nrow(df)),
      survey_year = rep("1992-93", nrow(df)),
      state = nfhs1_state_label(u)[i],
      region = as.character(nfhs1_region(u))[i],
      residence = ifelse(res_code == 1, "Urban", ifelse(res_code == 2, "Rural", NA_character_)),
      weight = as.numeric(wt_val) / .NFHS1_WT_SCALE,
      psu = as.integer(psu_val),
      strata = as.integer(str_val)
    )
  }

  if (domain == "anemia") {
    cli::cli_warn("NFHS-1 (1992-93) did not include a hemoglobin/anemia module. Returning 0 rows.")
    return(tibble::tibble(
      round = character(), round_num = integer(), survey_year = character(),
      state = character(), region = character(), residence = character(),
      weight = numeric(), psu = integer(), strata = integer(),
      age = integer(), anemia_level = integer(), anemic = integer(),
      wealth_quintile = integer()
    ))
  }

  if (domain == "household") {
    src <- if ("hh_wealth" %in% nfhs1_views(con)) "hh_wealth" else "household"
    df <- read_cols(src, "household", c("hv206", "hv201", "hv205", "sh030", "wlthind5", "wlthindf"))
    base <- meta_cols(df, .NFHS1_DESIGN$household)
    hv206 <- pick_col(df, "hv206")
    return(dplyr::bind_cols(base, tibble::tibble(
      electricity = ifelse(hv206 %in% c(0, 1), as.integer(hv206 == 1), NA_integer_),
      drinking_water_code = as.integer(pick_col(df, "hv201")),
      toilet_code = as.integer(pick_col(df, "hv205")),
      cooking_fuel_code = as.integer(pick_col(df, "sh030")),
      wealth_quintile = as.integer(pick_col(df, "wlthind5")),
      wealth_score = as.numeric(pick_col(df, "wlthindf"))
    )))
  }

  d <- .NFHS1_DESIGN$individual

  if (domain == "nutrition") {
    df <- read_cols("mother_child", "individual", c("v190", "v445", "hw1", "hw70", "hw71", "hw72", "hw5", "hw8", "hw11"))
    base <- meta_cols(df, d)
    # NFHS-1 recodes usually have only NCHS z-scores
    use_who <- "hw70" %in% names(df)
    haz_raw <- if (use_who) pick_col(df, "hw70") else pick_col(df, "hw5")
    waz_raw <- if (use_who) pick_col(df, "hw71") else pick_col(df, "hw8")
    whz_raw <- if (use_who) pick_col(df, "hw72") else pick_col(df, "hw11")
    v445 <- pick_col(df, "v445")
    return(dplyr::bind_cols(base, tibble::tibble(
      age_months = as.integer(pick_col(df, "hw1")),
      haz = nfhs1_zscore(haz_raw),
      waz = nfhs1_zscore(waz_raw),
      whz = nfhs1_zscore(whz_raw),
      stunted = nfhs1_zscore_below(haz_raw),
      underweight = nfhs1_zscore_below(waz_raw),
      wasted = nfhs1_zscore_below(whz_raw),
      zscore_ref = rep(if (use_who) "WHO" else "NCHS", nrow(df)),
      mother_bmi = ifelse(!is.na(v445) & v445 > 0 & v445 < 9990, as.numeric(v445) / 100, NA_real_),
      wealth_quintile = as.integer(pick_col(df, "v190"))
    )))
  }

  if (domain == "births") {
    df <- read_cols("births", "individual", c("v008", "v190", "bord", "b3", "b4", "b5", "b7"))
    base <- meta_cols(df, d)
    v008 <- pick_col(df, "v008")
    b3 <- pick_col(df, "b3")
    b4 <- pick_col(df, "b4")
    b5 <- pick_col(df, "b5")
    b7 <- pick_col(df, "b7")
    age_m <- v008 - b3
    return(dplyr::bind_cols(base, tibble::tibble(
      birth_order = as.integer(pick_col(df, "bord")),
      sex = ifelse(b4 == 1, "Male", ifelse(b4 == 2, "Female", NA_character_)),
      male = ifelse(b4 %in% c(1, 2), as.integer(b4 == 1), NA_integer_),
      birth_year = as.integer(nfhs1_cmc_year(b3)),
      birth_month = as.integer(nfhs1_cmc_month(b3)),
      alive = ifelse(b5 %in% c(0, 1), as.integer(b5 == 1), NA_integer_),
      age_at_death_months = as.numeric(b7),
      died_infant = nfhs1_died_before(b5, b7, age_m, 12L),
      died_under5 = nfhs1_died_before(b5, b7, age_m, 60L),
      wealth_quintile = as.integer(pick_col(df, "v190"))
    )))
  }


  extra <- switch(domain,
    education = c("v012", "v190", "v106", "v133"),
    wealth = c("v012", "v190", "v191"),
    reproductive_health = c("v012", "v190", "v201", "v213", "v312", "v313", "v626"),
    marriage = c("v012", "v190", "v501", "v511")
  )
  df <- read_cols("individual", "individual", extra)
  base <- meta_cols(df, d)
  wq <- as.integer(pick_col(df, "v190"))

  if (domain == "education") {
    v106 <- pick_col(df, "v106")
    return(dplyr::bind_cols(base, tibble::tibble(
      age = as.integer(pick_col(df, "v012")),
      education_level = as.integer(v106),
      schooling_years = as.integer(pick_col(df, "v133")),
      secondary_plus = ifelse(v106 %in% 0:3, as.integer(v106 >= 2), NA_integer_),
      wealth_quintile = wq
    )))
  }
  if (domain == "wealth") {
    return(dplyr::bind_cols(base, tibble::tibble(
      age = as.integer(pick_col(df, "v012")),
      wealth_quintile = wq,
      wealth_score = as.numeric(pick_col(df, "v191"))
    )))
  }
  if (domain == "reproductive_health") {
    v213 <- pick_col(df, "v213")
    v312 <- pick_col(df, "v312")
    v313 <- pick_col(df, "v313")
    unmet <- pick_col(df, "v626")
    if ("v313" %in% names(df)) {
      mod_contra <- ifelse(v313 %in% 0:3, as.integer(v313 == 3), NA_integer_)
      any_contra <- ifelse(v313 %in% 0:3, as.integer(v313 > 0), NA_integer_)
    } else {
      # modern method codes of v312 in NFHS-1
      mod_contra <- ifelse(!is.na(v312), as.integer(v312 %in% c(1, 2, 3, 5, 6, 7, 11, 13, 14, 16, 17, 18, 20)), NA_integer_)
      any_contra <- ifelse(!is.na(v312), as.integer(v312 > 0), NA_integer_)
    }
    return(dplyr::bind_cols(base, tibble::tibble(
      age = as.integer(pick_col(df, "v012")),
      children_ever_born = as.integer(pick_col(df, "v201")),
      currently_pregnant = ifelse(v213 %in% c(0, 1), as.integer(v213 == 1), NA_integer_),
      modern_contraception = mod_contra,
      any_contraception = any_contra,
      unmet_need = ifelse(!is.na(unmet), as.integer(unmet %in% c(1, 2)), NA_integer_),
      wealth_quintile = wq
    )))
  }
  # marriage
  v511 <- pick_col(df, "v511")
  dplyr::bind_cols(base, tibble::tibble(
    age = as.integer(pick_col(df, "v012")),
    marital_status = as.integer(pick_col(df, "v501")),
    age_first_cohabitation = as.integer(v511),
    married_before_18 = ifelse(!is.na(v511), as.integer(v511 < 18), NA_integer_),
    wealth_quintile = wq
  ))
}
