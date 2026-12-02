#!/usr/bin/env Rscript
# Download the official NFHS-5 (2019-21) India National Fact Sheet PDF (OF43).
# Usage: Rscript inst/scripts/download_factsheet.R [dest_dir]

args <- commandArgs(trailingOnly = TRUE)
dest <- if (length(args) >= 1L && nzchar(args[[1L]])) args[[1L]] else "data-raw/factsheet"
overwrite <- "--overwrite" %in% args

url <- "https://dhsprogram.com/pubs/pdf/OF43/India_National_Fact_Sheet.pdf"
filename <- "NFHS5_India_National_Fact_Sheet.pdf"

dir.create(dest, recursive = TRUE, showWarnings = FALSE)
target <- file.path(normalizePath(dest), filename)

if (file.exists(target) && !overwrite) {
  message("Already downloaded: ", target)
  quit(status = 0L)
}

options(timeout = max(600, getOption("timeout")))
message("Downloading NFHS-5 India National Fact Sheet PDF from ", url, " ...")
tmp <- paste0(target, ".tmp")
status <- utils::download.file(url, tmp, mode = "wb", quiet = TRUE)
if (!identical(as.integer(status), 0L) || !file.exists(tmp) || file.size(tmp) == 0) {
  unlink(tmp)
  stop("Failed to download ", url)
}
file.rename(tmp, target)
message(sprintf("Saved %s (%.2f MB)", target, file.size(target) / 2^20))
