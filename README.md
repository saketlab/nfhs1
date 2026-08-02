# nfhs1

<!-- badges: start -->
<!-- badges: end -->

Query **NFHS-1** (National Family Health Survey, Round 1, 1992-93) unit-level
microdata in R via DuckDB and Parquet. Part of the
[indiastack](https://github.com/saketlab) family of survey packages, alongside
[`nfhs2`](https://nfhs2.saketlab.org), [`nfhs3`](https://nfhs3.saketlab.org),
[`nfhs4`](https://nfhs4.saketlab.org) and [`nfhs5`](https://nfhs5.saketlab.org).

## Installation

```r
# install.packages("pak")
pak::pak("saketlab/nfhs1")
```

## Data setup (one time)

NFHS-1 ships as Stata `.DTA` recode files. Convert them once to Parquet +
`labels.duckdb`:

```r
library(nfhs1)
nfhs1_build(
  dta_root   = "/path/to/NFHS1",   # folder containing Births/, Individual/, ...
  output_dir = "~/data/nfhs1"
)
```

## Usage

```r
library(nfhs1)
library(dplyr)

options(nfhs1.data_dir = "~/data/nfhs1")
con <- nfhs1_connect()

# tables: births, children, household, household_member,
#         individual, heights_weights, wealth
nfhs1_tables(con)

# lazy query
nfhs1_table(con, "individual") |>
  filter(v025 == 1) |>            # urban
  select(caseid, v024, v106) |>
  collect()

# find and decode variables
nfhs1_find(con, "education")
nfhs1_val_labels(con, "v106", as_vector = TRUE)

# analytical domains
nfhs1_domains()                   # nutrition, reproductive_health, education,
                                  # marriage, births, wealth
nfhs1_domain(con, "education")

nfhs1_disconnect(con)
```

## License

MIT
