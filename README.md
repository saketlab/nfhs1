# nfhs1 <img src="man/figures/logo.png" align="right" height="139" alt="nfhs1 logo" />

<!-- badges: start -->
[![R-CMD-check](https://github.com/saketlab/nfhs1/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/saketlab/nfhs1/actions/workflows/R-CMD-check.yaml)
[![pkgdown](https://img.shields.io/badge/docs-nfhs1.saketlab.org-blue)](https://nfhs1.saketlab.org)
[![License: MIT](https://img.shields.io/badge/license-MIT-green.svg)](https://opensource.org/licenses/MIT)
<!-- badges: end -->

nfhs1 is an R package for analysis of the unit-level data of the first
[National Family Health Survey](https://dhsprogram.com/methodology/survey/survey-display-46.cfm) of India (NFHS-1, 1992-93),
covering 25 states and UTs, Delhi included. Sikkim was not surveyed. **All builds and analyses run
on laptops with `<8GB RAM`**. It has full
functional parity with `nfhs5` and reproduces official fact sheets. The
[`bharatversh`](https://github.com/saketlab/bharatversH) package pools it with
`nfhs2` to `nfhs5`.

## Get the data

The DHS Program gives NFHS-1 microdata only to registered users. Register at the
[DHS Program](https://dhsprogram.com/data/dataset_admin/login_main.cfm) and
request the India 1992-93 datasets. Then download and build in one step (or run
`nfhs1_build()` if you already have the Stata DTA files):

```r
library(nfhs1)

# One-time guided DHS login setup inside R (no terminal needed; shared by nfhs1..nfhs5)
setup_dhsrc()

# One-step download (via DHS login) + build to Parquet and labels.duckdb
nfhs1_setup("~/data/nfhs1_dta", "~/data/nfhs1")

# Or build from Stata DTA files already on disk:
nfhs1_build(dta_root = "~/data/NFHS1", output_dir = "~/data/nfhs1")

# Inspect what is built
nfhs1_status("~/data/nfhs1")

# Download the official public NFHS-1 questionnaire PDFs and India Fact Sheet (no DHS login needed)
nfhs1_download_questionnaires("~/docs/nfhs1")
nfhs1_download_factsheet("~/docs/nfhs1")
```

All five packages (`nfhs1` through `nfhs5`) share one DHS login file by
default, so you only enter your DHS credentials once.

## Quickstart

```r
library(nfhs1)
library(dplyr)

con <- nfhs1_connect("~/data/nfhs1")

# Browse categorized research domains and harmonized fact sheet indicators
nfhs1_domain_info()
nfhs1_factsheet_indicators()

# Survey-weighted education estimate by state
options(survey.lonely.psu = "adjust")
edu <- nfhs1_domain(con, "education") |>
  collect() |>
  mutate(secondary_plus = as.integer(v106 >= 2))

design <- nfhs1_svydesign(edu)
by_state <- nfhs1_svyby(design, ~secondary_plus, ~v024) |>
  nfhs1_decode(con, v024, table = "individual")

nfhs1_plot_ranked_bar(by_state, secondary_plus) + scale_y_percent()
nfhs1_plot_map(by_state, secondary_plus, name = "% secondary+")

# Search variables and verbatim questionnaire wording
nfhs1_find(con, "education")
nfhs1_questions("drinking water")

nfhs1_disconnect(con)
```

## Cross-round analysis (NFHS-1 to NFHS-5)

The [`bharatversh`](https://github.com/saketlab/bharatversH) package pools and
compares `nfhs1` to `nfhs5`, and maps NFHS indicators to LASI Wave 1. Each round
package gives it the same harmonized rows with `nfhs1_harmonize()`:

```r
cons <- bharatversh::bharatversh_nfhs_connect(base_dir = "~/data")
pooled <- bharatversh::bharatversh_nfhs_pool(cons, "nutrition", era = "nfhs1")
nfhs1_svyby(nfhs1_svydesign(pooled), ~stunted, ~round)
bharatversh::bharatversh_nfhs_disconnect(cons)
```

## Memory (<8GB RAM)

Every operation in `nfhs1` runs on a laptop with **`<8GB RAM`**:

- **Queries (`nfhs1_connect()`)**: Run lazily in DuckDB with a default
  `memory_limit = "1GB"` and automatic disk spilling (`temp_directory`), so
  fact sheets, summaries, and joins never pull millions of rows into R RAM.
- **Builds (`nfhs1_build()`)**: Stream wide Stata `.DTA` files in bounded
  chunks (`chunk_bytes = 1e9`, `max_memory = "6GB"` guard), thus the peak
  memory stays below 8GB.

Read `vignette("getting-started")`, `vignette("data-preparation")`, and `vignette("reproducing-factsheets")` for step-by-step guides.
