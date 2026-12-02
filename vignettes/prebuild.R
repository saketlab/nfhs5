# Pre-build the vignettes that need NFHS-5 microdata
#
# This script knits each .Rmd.orig -> .Rmd with the output included.
# We commit the .Rmd files to git, so that pkgdown can
# render them in CI without the real data.
#
# Usage:
#   Rscript vignettes/prebuild.R                    # all vignettes
#   Rscript vignettes/prebuild.R getting-started    # one vignette
#
# Needs:
#   - NFHS-5 parquet data at ~/data/nfhs5/
#   - All package dependencies, installed

library(knitr)

# Load all indiastack packages from source, so that cross-round vignettes can
# use nfhs3/nfhs4/nfhs5 without a full new installation.
for (pkg_dir in c(".", "../nfhs1", "../nfhs2", "../nfhs3", "../nfhs4")) {
  if (file.exists(file.path(pkg_dir, "DESCRIPTION"))) {
    pkgload::load_all(pkg_dir, quiet = TRUE)
  }
}

vignette_dir <- "vignettes"

# Find all .Rmd.orig files (the sources with live code)
orig_files <- list.files(vignette_dir, pattern = "\\.Rmd\\.orig$")
# Optional arguments: knit only these vignettes, for example `getting-started`
only <- commandArgs(trailingOnly = TRUE)
if (length(only)) orig_files <- intersect(orig_files, paste0(only, ".Rmd.orig"))
started <- Sys.time()

if (length(orig_files) == 0) {
  message("No .Rmd.orig files found. Nothing to pre-build.")
  quit(status = 0)
}

message(sprintf("Pre-building %d vignette(s)...", length(orig_files)))

# The default fig.path of knit() is relative to the working directory, not to
# the directory of the input file. Run from vignettes/, so that the figures go
# into vignettes/images/ and not into the package root.
# Without a fig.cap, knitr writes "plot of chunk <label>" as the caption.
# An empty default removes it. Use fig.alt for the alt text.
# With error = FALSE, an error in a chunk stops the knit. Without it, knitr
# writes the error into the .Rmd.
opts_chunk$set(fig.cap = "", error = FALSE)

old_wd <- setwd(vignette_dir)
on.exit(setwd(old_wd), add = TRUE)

failed <- character()
for (orig in orig_files) {
  out <- sub("\\.orig$", "", orig)
  message(sprintf("  Knitting %s -> %s", orig, out))
  # knit() writes the output up to a failed chunk. Thus, knit to a temporary
  # file, and replace the committed .Rmd only when the knit is complete.
  tmp <- paste0(out, ".tmp")
  tryCatch(
    {
      knit(orig, output = tmp, envir = new.env(parent = globalenv()))
      file.rename(tmp, out)
      message(sprintf("  OK: %s", out))
    },
    error = function(e) {
      message(sprintf("  FAILED: %s - %s", orig, conditionMessage(e)))
      failed <<- c(failed, orig)
    },
    finally = unlink(tmp)
  )
}

# keeps the built tarball less than the CRAN 5 MB limit
if (nzchar(Sys.which("pngquant"))) {
  pngs <- list.files("images", pattern = "\\.png$", full.names = TRUE)
  pngs <- pngs[file.mtime(pngs) >= started]
  system2("pngquant", c("--quality", "70-95", "--strip", "--ext", ".png", "--force", pngs))
} else {
  message("pngquant not found; figures left uncompressed.")
}

if (length(failed)) {
  message(sprintf("FAILED: %s", paste(failed, collapse = ", ")))
  quit(status = 1)
}
message("Done.")
