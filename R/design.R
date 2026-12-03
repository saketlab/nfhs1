# weights are integers scaled by .NFHS1_WT_SCALE
.NFHS1_DESIGN <- list(
  individual = c(
    weight = "v005", psu = "v021", strata = "v022", state = "v024", dist = NA_character_,
    res = "v025", sweight = "sweight"
  ),
  household = c(
    weight = "hv005", psu = "hv021", strata = "hv022", state = "hv024", dist = "shdist",
    res = "hv025", sweight = "hv005"
  )
)

.NFHS1_WT_SCALE <- 1e6


.NFHS1_STATE_VARS <- unname(vapply(.NFHS1_DESIGN, `[[`, character(1), "state"))
