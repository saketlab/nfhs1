# v024 codes to bharatverse names and the six NFHS regions
.NFHS1_STATES <- data.frame(
  code = c(2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 22, 23, 24, 30, 34, 35),
  name = c(
    "Andhra Pradesh",
    "Assam",
    "Bihar",
    "Goa",
    "Gujarat",
    "Haryana",
    "Himachal Pradesh",
    "Jammu & Kashmir",
    "Karnataka",
    "Kerala",
    "Madhya Pradesh",
    "Maharashtra",
    "Manipur",
    "Meghalaya",
    "Mizoram",
    "Nagaland",
    "Odisha",
    "Punjab",
    "Rajasthan",
    "Tamil Nadu",
    "West Bengal",
    "Uttar Pradesh",
    "Delhi",
    "Arunachal Pradesh",
    "Tripura"
  ),
  region = c(
    "South",
    "Northeast",
    "East",
    "West",
    "West",
    "North",
    "North",
    "North",
    "South",
    "South",
    "Central",
    "West",
    "Northeast",
    "Northeast",
    "Northeast",
    "Northeast",
    "East",
    "North",
    "North",
    "South",
    "East",
    "Central",
    "North",
    "Northeast",
    "Northeast"
  ),
  stringsAsFactors = FALSE
)

.NFHS1_STATE_ALIASES <- c(
  "india" = "India",
  "nct of delhi" = "Delhi",
  "nct delhi" = "Delhi",
  "new delhi" = "Delhi",
  "jammu" = "Jammu & Kashmir",
  "orissa" = "Odisha",
  "pondicherry" = "Puducherry",
  "uttaranchal" = "Uttarakhand",
  "arunachalpradesh" = "Arunachal Pradesh",
  "a and n islands" = "Andaman & Nicobar Islands",
  "andaman and nicobar" = "Andaman & Nicobar Islands",
  "dadra and nagar haveli and daman and diu" = "Dadra & Nagar Haveli & Daman & Diu"
)

# agencies mix & and and; NFHS-3 labels carry [XX] prefixes
.nfhs1_state_key <- function(x) {
  x <- sub("^\\[[A-Za-z0-9]+\\]\\s*", "", as.character(x))
  trimws(gsub("[^a-z0-9]+", " ", gsub("&", "and", tolower(x), fixed = TRUE)))
}


#' Harmonized state and union territory names for NFHS-1
#'
#' Converts NFHS-1 state codes (`v024`, `hv024`)
#' or variant spellings ("New Delhi", "Orissa", "Uttaranchal", "\[OR\] Orissa")
#' to the canonical names shared across `nfhs1` through `nfhs5`.
#' [nfhs1_decode()] applies this mapping to state columns automatically.
#'
#' @param x State codes (numeric) or names (character).
#' @return Character vector with the same length as `x`. Keeps unknown names as
#'   they are and gives a warning.
#' @export
#' @seealso [nfhs1_region()]
#'
#' @examples
#' nfhs1_state_label(c(2, 3))
#' nfhs1_state_label(c("New Delhi", "Orissa"))
nfhs1_state_label <- function(x) {
  if (is.numeric(x)) {
    return(.NFHS1_STATES$name[match(x, .NFHS1_STATES$code)])
  }
  keys <- .nfhs1_state_key(x)
  out <- .NFHS1_STATES$name[match(keys, .nfhs1_state_key(.NFHS1_STATES$name))]
  alias <- unname(.NFHS1_STATE_ALIASES[match(keys, names(.NFHS1_STATE_ALIASES))])
  out <- ifelse(is.na(out), alias, out)
  # states from other rounds: Telangana, Ladakh, merged UTs
  other_states <- c(
    "Andaman & Nicobar Islands", "Chandigarh", "Chhattisgarh",
    "Dadra & Nagar Haveli", "Daman & Diu", "Dadra & Nagar Haveli & Daman & Diu",
    "Jharkhand", "Ladakh", "Lakshadweep", "Puducherry", "Sikkim",
    "Telangana", "Uttarakhand"
  )
  other_hit <- other_states[match(keys, .nfhs1_state_key(other_states))]
  out <- ifelse(is.na(out), other_hit, out)
  missing <- is.na(out) & !is.na(x)
  if (any(missing)) {
    cli::cli_warn("Cannot harmonize state name{?s} {.val {unique(x[missing])}}. The output keeps the original text.")
    out[missing] <- x[missing]
  }
  out
}


#' NFHS-1 region of a state
#'
#' Puts the 25 NFHS-1 states/UTs into the six regions used in
#' NFHS national reports: North, Central, East, Northeast, West and South.
#'
#' @param v024 State code (`v024`, `hv024`).
#' @return A factor with levels in that order. Unknown codes give `NA`.
#' @export
#' @seealso [nfhs1_state_label()]
#'
#' @examples
#' nfhs1_region(c(2, 3))
nfhs1_region <- function(v024) {
  factor(.NFHS1_STATES$region[match(v024, .NFHS1_STATES$code)],
    levels = c("North", "Central", "East", "Northeast", "West", "South")
  )
}
