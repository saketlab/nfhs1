# nfhs1 <img src="man/figures/logo.png" align="right" height="139" alt="nfhs1 logo" />

<!-- badges: start -->
[![R-CMD-check](https://github.com/saketlab/nfhs1/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/saketlab/nfhs1/actions/workflows/R-CMD-check.yaml)
[![pkgdown](https://img.shields.io/badge/docs-nfhs1.saketlab.org-blue)](https://nfhs1.saketlab.org)
[![License: MIT](https://img.shields.io/badge/license-MIT-green.svg)](https://opensource.org/licenses/MIT)
<!-- badges: end -->

nfhs1 is an R package for analysis of the unit-level data of the first
[National Family Health Survey](https://dhsprogram.com/methodology/survey/survey-display-46.cfm)
of India (NFHS-1, 1992-93). The survey covers 25 states, Delhi included. Sikkim was not surveyed.
The package finds variables, decodes value labels, sets up the survey design,
reproduces the official NFHS-1 Fact Sheet, and maps results by state. Builds and
analyses run on a laptop with 8 GB of RAM.

## Installation

```r
# install.packages("pak")
pak::pak("saketlab/nfhs1")
```

## Get the data

The DHS Program gives NFHS-1 only to registered users. Register at the
[DHS Program](https://dhsprogram.com/data/dataset_admin/login_main.cfm) and
request the India 1992-93 datasets. Then download and build in one step:

```r
library(nfhs1)

# One time: save the DHS login. nfhs1 to nfhs5 share it
setup_dhsrc()

# Download the Stata files, then build the Parquet files and labels.duckdb
nfhs1_setup("~/data/nfhs1_dta", "~/data/nfhs1")

# Or build from Stata files that you already have
nfhs1_build(dta_root = "~/data/NFHS1", output_dir = "~/data/nfhs1")

# Show what is built
nfhs1_status("~/data/nfhs1")
```

The questionnaires and the fact sheet are public. They need no login:

```r
nfhs1_download_questionnaires("~/docs/nfhs1")
nfhs1_download_factsheet("~/docs/nfhs1")
```

## Quickstart

Women with secondary or higher education by state, with survey weights, 95%
confidence intervals and a map:

```r
library(nfhs1)
library(dplyr)

con <- nfhs1_connect("~/data/nfhs1")

options(survey.lonely.psu = "adjust")
design <- nfhs1_domain(con, "education") |>
  collect() |>
  mutate(secondary_plus = as.integer(v106 >= 2)) |>
  nfhs1_svydesign()

by_state <- nfhs1_svyby(design, ~secondary_plus, ~v024) |>
  nfhs1_decode(con, v024, table = "individual")

nfhs1_plot_ranked_bar(by_state, secondary_plus) + scale_y_percent()
nfhs1_plot_map(by_state, secondary_plus, name = "% secondary+")

nfhs1_disconnect(con)
```

## Find variables and indicators

```r
nfhs1_find(con, "education")                       # variable names and labels
nfhs1_find(con, "eduction", fuzzy = TRUE)          # accepts misspellings
nfhs1_questions("drinking water")                  # full questionnaire wording
nfhs1_domain_info()                                # ready-made sets of variables
nfhs1_factsheet_indicators(search = "stunting")    # fact sheet indicators
nfhs1_explain("stunting")                          # definition of an indicator
```

## Command line

Install the `nfhs1` command one time from R. The directory must be on your `PATH`:

```r
nfhs1::nfhs1_install_cli("~/.local/bin")
```

```bash
# Search. These commands need no microdata
nfhs1 indicators stuntng --fuzzy
nfhs1 explain stunting
nfhs1 questions "drinking water" --limit 5

# Download and build
nfhs1 setup ~/data/nfhs1_dta ~/data/nfhs1
nfhs1 status

# Estimate from ~/data/nfhs1, $NFHS1_DATA_DIR or --data-dir
nfhs1 estimate stunting --sort desc --top 10
nfhs1 fertility --by state --tfr-only --sort desc --top 10
nfhs1 mortality --by residence --measure IMR,U5MR

# Export to CSV, TSV, JSON, Parquet or DuckDB
nfhs1 estimate stunting --out stunting_states.csv
```

`nfhs1 help` gives all commands and options.

## Other rounds and surveys

[bharatverse](https://bharatverse.saketlab.org) joins nfhs1 with `nfhs2`, `nfhs3`, `nfhs4` and `nfhs5`,
the Longitudinal Ageing Study in India and the National Sample Surveys. It tells you which
indicators are comparable. It also pools the NFHS rounds on common state borders:

```r
library(bharatverse)

cons <- connect_nfhs(base_dir = "~/data")
compare_nfhs(cons, indicators = "stunting")

pooled <- pool_nfhs(cons, "nutrition", era = "nfhs1")
nfhs1_svyby(nfhs1_svydesign(pooled), ~stunted, ~round)
disconnect_nfhs(cons)
```

## Memory

- **Queries (`nfhs1_connect()`)** run lazily in DuckDB with
  `memory_limit = "1GB"` and spill to `temp_directory`. Results stay in DuckDB
  until you call `collect()`.
- **Builds (`nfhs1_build()`)** read the Stata files in chunks
  (`chunk_bytes = 1e9`) and stop if the estimate exceeds `max_memory = "6GB"`.

## Learn more

- `vignette("getting-started")`: the sample design and survey weights.
- `vignette("data-preparation")`: download and build the data.
- `vignette("reproducing-factsheets")`: reproduce the official fact sheet.
