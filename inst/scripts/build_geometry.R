#!/usr/bin/env Rscript
# Download bharatviz.org NFHS-1 GeoJSON files and fix known issues:
#   - UP Hamirpur has reg_code=28 (duplicate of HP Hamirpur; should be 168)
#   - "Himanchal Pradesh" typo, "Jammu & Kashmir" vs "and", "New Delhi" vs "Delhi"
#   - No v024 (numeric state code) column in either file
#
# Usage:
#   Rscript inst/scripts/build_geometry.R --output_dir ~/data/nfhs1

if (!requireNamespace("sf", quietly = TRUE)) {
  stop("Package 'sf' is required. Install with: install.packages('sf')")
}

library(sf)

args <- commandArgs(trailingOnly = TRUE)
output_dir <- NULL
i <- 1
while (i <= length(args)) {
  if (args[i] == "--output_dir") {
    output_dir <- args[i + 1]
    i <- i + 2
  } else {
    i <- i + 1
  }
}

if (is.null(output_dir)) {
  cat("Usage: Rscript build_geometry.R --output_dir <path>\n")
  quit(status = 1)
}

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# GeoJSON -> DTA name mapping
STATE_NAME_FIXES <- c(
  "Himanchal Pradesh" = "Himachal Pradesh",
  "Jammu & Kashmir"   = "Jammu and Kashmir",
  "New Delhi"         = "Delhi"
)

V024_MAP <- c(
  "1"  = "Andaman and Nicobar Islands",
  "2"  = "Andhra Pradesh",
  "3"  = "Arunachal Pradesh",
  "4"  = "Assam",
  "5"  = "Bihar",
  "6"  = "Chandigarh",
  "7"  = "Chhattisgarh",
  "8"  = "Dadra and Nagar Haveli",
  "9"  = "Daman and Diu",
  "10" = "Goa",
  "11" = "Gujarat",
  "12" = "Haryana",
  "13" = "Himachal Pradesh",
  "14" = "Jammu and Kashmir",
  "15" = "Jharkhand",
  "16" = "Karnataka",
  "17" = "Kerala",
  "18" = "Lakshadweep",
  "19" = "Madhya Pradesh",
  "20" = "Maharashtra",
  "21" = "Manipur",
  "22" = "Meghalaya",
  "23" = "Mizoram",
  "24" = "Nagaland",
  "25" = "Delhi",
  "26" = "Odisha",
  "27" = "Puducherry",
  "28" = "Punjab",
  "29" = "Rajasthan",
  "30" = "Sikkim",
  "31" = "Tamil Nadu",
  "32" = "Tripura",
  "33" = "Uttar Pradesh",
  "34" = "Uttarakhand",
  "35" = "West Bengal",
  "36" = "Telangana"
)

name_to_v024 <- as.integer(names(V024_MAP))
names(name_to_v024) <- V024_MAP


fix_state_names <- function(names_vec) {
  for (old in names(STATE_NAME_FIXES)) {
    names_vec[names_vec == old] <- STATE_NAME_FIXES[[old]]
  }
  names_vec
}

add_v024 <- function(geo_sf) {
  geo_sf$v024 <- name_to_v024[geo_sf$state_name]
  geo_sf
}

check_v024 <- function(geo_sf, label) {
  n_na <- sum(is.na(geo_sf$v024))
  if (n_na > 0) {
    unmatched <- unique(geo_sf$state_name[is.na(geo_sf$v024)])
    cat(sprintf(
      "  WARNING: %d %s features have no v024 match: %s\n",
      n_na, label, paste(unmatched, collapse = ", ")
    ))
  }
}


cat("Downloading district GeoJSON from bharatviz.org...\n")
geo_d <- st_read("https://bharatviz.org/India_NFHS1_districts_simplified.geojson", quiet = TRUE)
cat(sprintf("  %d features\n", nrow(geo_d)))

geo_d$state_name <- fix_state_names(geo_d$state_name)

# bharatviz assigns reg_code=28 to both HP and UP Hamirpur; 168 is the correct sdistri
up_hamirpur <- geo_d$reg_code == 28 & geo_d$state_name == "Uttar Pradesh"
if (any(up_hamirpur)) {
  geo_d$reg_code[up_hamirpur] <- 168L
  cat("  Fixed: UP Hamirpur reg_code 28 -> 168\n")
}

names(geo_d)[names(geo_d) == "reg_code"] <- "sdistri"
geo_d$sdistri <- as.integer(geo_d$sdistri)
geo_d <- add_v024(geo_d)
check_v024(geo_d, "district")

dist_out <- file.path(output_dir, "nfhs1_districts.geojson")
st_write(geo_d, dist_out, delete_dsn = TRUE, quiet = TRUE)
cat(sprintf("  Written: %s (%d features)\n", dist_out, nrow(geo_d)))


cat("Downloading state GeoJSON from bharatviz.org...\n")
geo_s <- st_read("https://bharatviz.org/India_NFHS1_states_simplified.geojson", quiet = TRUE)
cat(sprintf("  %d features\n", nrow(geo_s)))

geo_s$state_name <- fix_state_names(geo_s$state_name)
geo_s <- add_v024(geo_s)
check_v024(geo_s, "state")

state_out <- file.path(output_dir, "nfhs1_states.geojson")
st_write(geo_s, state_out, delete_dsn = TRUE, quiet = TRUE)
cat(sprintf("  Written: %s (%d features)\n", state_out, nrow(geo_s)))

cat("\nDone.\n")
