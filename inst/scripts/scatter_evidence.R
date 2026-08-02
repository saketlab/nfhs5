#!/usr/bin/env Rscript
# Scatter + regression plots + evidence summary for temperature-biomarker
suppressPackageStartupMessages({
  library(nfhs5)
  library(dplyr)
  library(tidyr)
  library(varunayan)
  library(sf)
  library(ggplot2)
  library(sandwich)
  library(lmtest)
})

# credentials
cdsapirc <- readLines("~/.cdsapirc", warn = FALSE)
Sys.setenv(CDS_API_KEY = trimws(sub("^key:\\s*", "", grep("^key:", cdsapirc, value = TRUE))))
assignInNamespace("wf_get_key", function(...) Sys.getenv("CDS_API_KEY"), ns = "ecmwfr")
assignInNamespace("wf_set_key", function(...) invisible(TRUE), ns = "ecmwfr")
assignInNamespace("get_cds_credentials", function(silent = FALSE) nzchar(Sys.getenv("CDS_API_KEY", "")), ns = "varunayan")

fig_dir <- "vignettes/figure"

cat("Loading NFHS5...\n")
con <- nfhs5_connect("~/data/nfhs5")
d <- nfhs5_table(con, "individual") |>
  select(caseid, v005, v006, v007, v012, v024, sdist, v025, v190, v445, v456, sb18s, sb18d, sb74) |>
  collect() |>
  mutate(
    hemoglobin = ifelse(v456 >= 30 & v456 <= 250, v456 / 10, NA_real_),
    bmi = ifelse(v445 >= 1200 & v445 <= 6000, v445 / 100, NA_real_),
    systolic_bp = ifelse(sb18s >= 60 & sb18s <= 250, sb18s, NA_real_),
    diastolic_bp = ifelse(sb18d >= 30 & sb18d <= 150, sb18d, NA_real_),
    glucose = ifelse(sb74 >= 30 & sb74 <= 500, sb74, NA_real_),
    month = as.integer(v006), year = as.integer(v007),
    state_code = as.integer(v024), urban = as.integer(v025 == 1),
    wealth = as.integer(v190), age = as.integer(v012), wt = v005 / 1e6)

cat("Loading ERA5 (cached)...\n")
era5_temp <- era5ify_bbox("nfhs5_era5_temp", "2m_temperature", "2019-01-01", "2021-12-31",
  north = 37.5, south = 6.5, east = 97.5, west = 68.0, frequency = "monthly", resolution = 0.25, use_cache = TRUE)
era5_dew <- era5ify_bbox("nfhs5_era5_dewpoint", "2m_dewpoint_temperature", "2019-01-01", "2021-12-31",
  north = 37.5, south = 6.5, east = 97.5, west = 68.0, frequency = "monthly", resolution = 0.25, use_cache = TRUE)

era5 <- era5_temp |> rename(temp_c = value) |>
  left_join(era5_dew |> rename(dewpoint_c = value), by = c("datetime", "latitude", "longitude")) |>
  filter(!is.na(temp_c), !is.na(dewpoint_c)) |>
  mutate(year = as.integer(format(datetime, "%Y")), month = as.integer(format(datetime, "%m")),
    rh = pmin(pmax(100 * exp(17.625 * dewpoint_c / (243.04 + dewpoint_c)) / exp(17.625 * temp_c / (243.04 + temp_c)), 0), 100),
    wet_bulb = wet_bulb_temperature(temp_c, rh))

cat("Spatial aggregation...\n")
state_geo <- geodata::gadm("IND", level = 1, path = tempdir()) |> st_as_sf()
sf_use_s2(FALSE)
gdf <- era5 |> distinct(latitude, longitude)
gsf <- st_as_sf(gdf, coords = c("longitude", "latitude"), crs = 4326)
gs <- st_join(gsf, state_geo[, c("NAME_1", "geometry")]) |> st_drop_geometry() |>
  bind_cols(gdf) |> filter(!is.na(NAME_1)) |> rename(gadm_state = NAME_1)

v024_labels <- nfhs5_val_labels(con, "v024", table = "individual")
dhs_states <- data.frame(state_code = as.integer(v024_labels$value), dhs_name = tolower(v024_labels$label))
cw <- data.frame(gadm_state = sort(unique(gs$gadm_state)))
cw$state_code <- sapply(tolower(cw$gadm_state), function(g) {
  idx <- which(dhs_states$dhs_name == g)
  if (length(idx) == 1) return(dhs_states$state_code[idx])
  idx <- which(sapply(dhs_states$dhs_name, function(dn) grepl(g, dn, fixed = TRUE) | grepl(dn, g, fixed = TRUE)))
  if (length(idx) == 1) return(dhs_states$state_code[idx])
  idx <- agrep(g, dhs_states$dhs_name, max.distance = 0.2)
  if (length(idx) == 1) return(dhs_states$state_code[idx])
  NA_integer_
})
cw <- cw[!is.na(cw$state_code), ]
gs <- inner_join(gs, cw, by = "gadm_state")

climate_state <- era5 |> inner_join(gs, by = c("latitude", "longitude")) |>
  group_by(state_code, gadm_state, year, month) |>
  summarise(tmean = mean(temp_c, na.rm = TRUE), rh = mean(rh, na.rm = TRUE),
            wet_bulb = mean(wet_bulb, na.rm = TRUE), .groups = "drop")

analysis <- d |>
  select(hemoglobin, bmi, systolic_bp, diastolic_bp, glucose, month, year, state_code, urban, wealth, age, wt) |>
  inner_join(climate_state, by = c("state_code", "year", "month"))

cat(sprintf("Matched: %s records\n", format(nrow(analysis), big.mark = ",")))

# State annual mean temp
state_mean <- climate_state |> group_by(state_code, gadm_state) |>
  summarise(annual_tmean = mean(tmean, na.rm = TRUE), .groups = "drop")

# Collapse to state-month cells
cells <- analysis |>
  group_by(state_code, gadm_state, month, year, tmean, rh, wet_bulb) |>
  summarise(
    hemoglobin = weighted.mean(hemoglobin, wt, na.rm = TRUE),
    systolic_bp = weighted.mean(systolic_bp, wt, na.rm = TRUE),
    diastolic_bp = weighted.mean(diastolic_bp, wt, na.rm = TRUE),
    glucose = weighted.mean(glucose, wt, na.rm = TRUE),
    bmi = weighted.mean(bmi, wt, na.rm = TRUE),
    n = n(), .groups = "drop") |>
  filter(n >= 50) |>
  left_join(state_mean, by = c("state_code", "gadm_state")) |>
  mutate(hot_state = ifelse(annual_tmean >= median(annual_tmean), "Hotter states", "Cooler states"))

biomarkers <- c("hemoglobin", "systolic_bp", "diastolic_bp", "glucose", "bmi")
bm_labels <- c("Hemoglobin (g/dL)", "Systolic BP (mmHg)", "Diastolic BP (mmHg)", "Glucose (mg/dL)", "BMI (kg/m\u00b2)")

# ========== PLOT 1: Raw scatter
cat("Plot 1: raw scatter...\n")
scatter_long <- cells |>
  pivot_longer(all_of(biomarkers), names_to = "biomarker", values_to = "value") |>
  mutate(biomarker = factor(biomarker, levels = biomarkers, labels = bm_labels))

cors <- scatter_long |> group_by(biomarker) |>
  summarise(r = cov.wt(cbind(tmean, value), wt = n, cor = TRUE)$cor[1, 2],
    x = max(tmean) - 2, y = max(value) - diff(range(value)) * 0.06, .groups = "drop") |>
  mutate(label = sprintf("r = %.3f", r))

p1 <- ggplot(scatter_long, aes(tmean, value)) +
  geom_point(aes(size = n), alpha = 0.3, colour = "grey40") +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, aes(weight = n),
    colour = nfhs5_palettes$qualitative[6], fill = nfhs5_palettes$qualitative[6], alpha = 0.15, linewidth = 0.9) +
  geom_text(data = cors, aes(x = x, y = y, label = label), inherit.aes = FALSE,
    hjust = 1, size = 3.5, fontface = "italic", colour = "grey30") +
  facet_wrap(~ biomarker, scales = "free_y", ncol = 3) +
  scale_size_area(max_size = 5) +
  labs(title = "State-month biomarker means vs. ambient temperature",
    subtitle = "Each dot = one state \u00d7 month cell (N \u2265 50) | Weighted OLS fit | Weighted Pearson r",
    x = "Mean monthly temperature (\u00b0C)", y = "Weighted mean biomarker value", size = "N obs",
    caption = "Source: NFHS-5 Individual Recode \u00d7 ERA5 0.25\u00b0 monthly reanalysis") +
  theme_nfhs5() + theme(legend.position = "bottom")
ggsave(file.path(fig_dir, "scatter-regression-all-1.png"), p1, width = 12, height = 8, dpi = 150)

# ========== PLOT 2: Within-state demeaned scatter
cat("Plot 2: within-state demeaned...\n")
cells_dm <- cells |> group_by(state_code) |>
  mutate(across(c(hemoglobin, systolic_bp, diastolic_bp, glucose, bmi, tmean),
    \(x) x - mean(x, na.rm = TRUE), .names = "{.col}_dm")) |> ungroup()

dm_long <- cells_dm |>
  pivot_longer(paste0(biomarkers, "_dm"), names_to = "biomarker", values_to = "value") |>
  mutate(biomarker = factor(sub("_dm$", "", biomarker), levels = biomarkers, labels = bm_labels))

cors_dm <- dm_long |> group_by(biomarker) |>
  summarise(r = cov.wt(cbind(tmean_dm, value), wt = n, cor = TRUE)$cor[1, 2],
    x = max(tmean_dm) - 1, y = max(value) - diff(range(value)) * 0.06, .groups = "drop") |>
  mutate(label = sprintf("r = %.3f", r))

p2 <- ggplot(dm_long, aes(tmean_dm, value)) +
  geom_point(aes(size = n), alpha = 0.25, colour = "grey45") +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, aes(weight = n),
    colour = nfhs5_palettes$qualitative[6], fill = nfhs5_palettes$qualitative[6], alpha = 0.15, linewidth = 0.9) +
  geom_text(data = cors_dm, aes(x = x, y = y, label = label), inherit.aes = FALSE,
    hjust = 1, size = 3.5, fontface = "italic", colour = "grey30") +
  facet_wrap(~ biomarker, scales = "free_y", ncol = 3) +
  scale_size_area(max_size = 5) +
  labs(title = "Within-state evidence: demeaned biomarker vs. demeaned temperature",
    subtitle = "State means subtracted \u2192 removes all cross-state confounders | Weighted OLS fit",
    x = "Temperature deviation from state mean (\u00b0C)", y = "Biomarker deviation from state mean", size = "N obs",
    caption = "Causal panel design: isolates seasonal temperature effect within each state") +
  theme_nfhs5() + theme(legend.position = "bottom")
ggsave(file.path(fig_dir, "scatter-within-state-1.png"), p2, width = 12, height = 8, dpi = 150)

# ========== PLOT 3: Hotter vs cooler states
cat("Plot 3: hotter vs cooler states...\n")
hot_long <- cells_dm |>
  pivot_longer(paste0(biomarkers, "_dm"), names_to = "biomarker", values_to = "value") |>
  mutate(biomarker = factor(sub("_dm$", "", biomarker), levels = biomarkers, labels = bm_labels))

p3 <- ggplot(hot_long, aes(tmean_dm, value, colour = hot_state)) +
  geom_point(aes(size = n), alpha = 0.15) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, aes(weight = n, fill = hot_state), alpha = 0.12, linewidth = 0.9) +
  facet_wrap(~ biomarker, scales = "free_y", ncol = 3) +
  scale_colour_manual(values = c("Cooler states" = nfhs5_colours["Urban"], "Hotter states" = nfhs5_colours["Mothers"])) +
  scale_fill_manual(values = c("Cooler states" = nfhs5_colours["Urban"], "Hotter states" = nfhs5_colours["Mothers"])) +
  scale_size_area(max_size = 4, guide = "none") +
  labs(title = "Do hotter states show a steeper temperature\u2013biomarker gradient?",
    subtitle = "Within-state (demeaned) scatter | States split at median annual temperature",
    x = "Temperature deviation from state mean (\u00b0C)", y = "Biomarker deviation from state mean",
    caption = "Steeper slope in hotter states = amplified effect at higher baseline temperatures") +
  theme_nfhs5() + theme(legend.position = "bottom")
ggsave(file.path(fig_dir, "hotter-vs-cooler-states-1.png"), p3, width = 12, height = 8, dpi = 150)

# ========== Evidence summary
cat("\n\u2550\u2550\u2550 Evidence summary (clustered SE) \u2550\u2550\u2550\n\n")
cat(sprintf("%-15s  %8s  %8s  %10s  %12s  %5s\n", "Biomarker", "r(raw)", "r(panel)", "b/10\u00b0C", "p(clustered)", "Evid?"))
cat(paste(rep("\u2500", 65), collapse = ""), "\n")

for (i in seq_along(biomarkers)) {
  bm <- biomarkers[i]
  r_raw <- cov.wt(cbind(cells$tmean, cells[[bm]]), wt = cells$n, cor = TRUE)$cor[1, 2]
  dm_col <- paste0(bm, "_dm")
  r_dm <- cov.wt(cbind(cells_dm$tmean_dm, cells_dm[[dm_col]]), wt = cells_dm$n, cor = TRUE)$cor[1, 2]
  df <- analysis |> filter(!is.na(.data[[bm]]))
  fit <- lm(as.formula(paste0(bm, " ~ tmean + age + I(age^2) + urban + factor(wealth) + factor(state_code)")),
    data = df, weights = wt)
  vcov_cl <- vcovCL(fit, cluster = df$state_code, type = "HC1")
  ct <- coeftest(fit, vcov. = vcov_cl)
  b10 <- ct["tmean", "Estimate"] * 10
  p_cl <- ct["tmean", "Pr(>|t|)"]
  sig <- ifelse(p_cl < 0.001, "YES", ifelse(p_cl < 0.05, "yes", "no"))
  cat(sprintf("%-15s  %+7.3f   %+7.3f   %+8.3f    %11.2e  %5s\n", bm, r_raw, r_dm, b10, p_cl, sig))
}

cat("\n\u2550\u2550\u2550 Hotter vs cooler state slopes (within-state) \u2550\u2550\u2550\n\n")
cat(sprintf("%-15s  %10s  %10s  %8s  %12s\n", "Biomarker", "b(cooler)", "b(hotter)", "Ratio", "p(interact)"))
cat(paste(rep("\u2500", 60), collapse = ""), "\n")

for (bm in biomarkers) {
  dm_col <- paste0(bm, "_dm")
  fit_int <- lm(as.formula(paste0(dm_col, " ~ tmean_dm * hot_state")), data = cells_dm, weights = n)
  co <- summary(fit_int)$coefficients
  b_cool <- co["tmean_dm", "Estimate"]
  b_hot <- b_cool + co["tmean_dm:hot_stateHotter states", "Estimate"]
  p_int <- co["tmean_dm:hot_stateHotter states", "Pr(>|t|)"]
  ratio <- ifelse(abs(b_cool) > 0.001, sprintf("%.1fx", abs(b_hot / b_cool)), "NA")
  cat(sprintf("%-15s  %+9.4f   %+9.4f   %8s  %12.4f\n", bm, b_cool, b_hot, ratio, p_int))
}

nfhs5_disconnect(con)
cat("\nDone.\n")
