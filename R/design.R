# Survey design columns of each recode. Weights are integers, scaled by .NFHS5_WT_SCALE.
.NFHS5_DESIGN <- list(
  individual = c(
    weight = "v005", psu = "v021", strata = "v022", state = "v024", dist = "sdist",
    res = "v025", sweight = "sweight", phase = "sphase"
  ),
  men = c(
    weight = "mv005", psu = "mv021", strata = "mv022", state = "mv024", dist = "smdist",
    res = "mv025", sweight = "smweight", phase = "smphase"
  ),
  household = c(
    weight = "hv005", psu = "hv021", strata = "hv022", state = "hv024", dist = "shdist",
    res = "hv025", sweight = "shweight", phase = "shphase"
  )
)

.NFHS5_WT_SCALE <- 1e6

# Weight, PSU and stratum of the individual recode. Each domain includes them.
.NFHS5_DESIGN_COLS <- unname(.NFHS5_DESIGN$individual[c("weight", "psu", "strata")])

.NFHS5_STATE_VARS <- unname(vapply(.NFHS5_DESIGN, `[[`, character(1), "state"))
