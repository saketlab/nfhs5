#!/usr/bin/env Rscript
# Conversion (one time only): NFHS5 DTA files -> Parquet + labels.duckdb
#
# Usage:
#   Rscript inst/scripts/build_nfhs5.R \
#     --dta_root /path/to/data_NFHS1-5/NFHS5 \
#     --output_dir ~/data/nfhs5

library(nfhs5)

args <- commandArgs(trailingOnly = TRUE)

parse_args <- function(args) {
  out <- list(
    dta_root = NULL,
    output_dir = NULL,
    compression = "zstd"
  )
  i <- 1
  while (i <= length(args)) {
    switch(args[i],
      "--dta_root" = {
        out$dta_root <- args[i + 1]
        i <- i + 2
      },
      "--output_dir" = {
        out$output_dir <- args[i + 1]
        i <- i + 2
      },
      "--compression" = {
        out$compression <- args[i + 1]
        i <- i + 2
      },
      {
        i <- i + 1
      }
    )
  }
  out
}

cfg <- parse_args(args)

if (is.null(cfg$dta_root) || is.null(cfg$output_dir)) {
  cat("Usage: Rscript build_nfhs5.R --dta_root <path> --output_dir <path>\n")
  quit(status = 1)
}

nfhs5_build(
  dta_root    = cfg$dta_root,
  output_dir  = cfg$output_dir,
  compression = cfg$compression
)
