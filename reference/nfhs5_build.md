# Build NFHS-5 Parquet files and labels database from Stata DTA sources

Reads each DTA file with
[`haven::read_dta()`](https://haven.tidyverse.org/reference/read_dta.html),
writes a Parquet file per table via
[`arrow::write_parquet()`](https://arrow.apache.org/docs/r/reference/write_parquet.html),
and stores all variable/value labels in a small `labels.duckdb`.

## Usage

``` r
nfhs5_build(
  dta_root,
  output_dir,
  compression = "zstd",
  tables = c("births", "children", "couples", "fieldworker", "household",
    "household_member", "individual", "men")
)
```

## Arguments

- dta_root:

  Path to the NFHS5 data root directory (the folder that contains
  `Births/`, `Children/`, etc.).

- output_dir:

  Directory where Parquet files and `labels.duckdb` will be written.
  Created if it does not exist.

- compression:

  Parquet compression codec. `"zstd"` gives the best ratio; `"snappy"`
  is faster to read. Default `"zstd"`.

- tables:

  Character vector of table names to build. Defaults to all 8.

## Value

Invisibly returns `output_dir`.
