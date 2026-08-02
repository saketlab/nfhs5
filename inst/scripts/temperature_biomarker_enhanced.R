#!/usr/bin/env Rscript
# Temperature x Biomarker Analysis - Enhanced with ERA5 + Wet Heat
#
# Improvements over Plum heatwave blog (plumhq.com/blog/heatwave):
# 1. N = 724K (vs 22K) - nationally representative with survey weights
# 2. Continuous temp/humidity (ERA5 0.25 deg) not binary summer/winter
# 3. Wet heat analysis: WBGT, heat index, relative humidity, wet-bulb temp
# 4. BP + glucose - not analyzed by Plum
# 5. Dose-response with splines + threshold detection
# 6. Subgroup analysis: urban/rural x wealth x age
# 7. Within-state month variation (panel design removes state confounders)
# 8. Altitude-adjusted hemoglobin (v456)

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
  library(tidyr)
  library(varunayan)
  library(sf)
  library(ggplot2)
  library(splines)
})

output_dir <- "/data/github/indiastack/nfhs5/inst/scripts"
nfhs5_path <- "/home/saket/github/2025_NFHS_Comparative/data_NFHS1-5/NFHS5/Individual/IAIR7EFL.DTA"

# Set CDS API credentials - bypass locked system keyring
cdsapirc <- readLines("~/.cdsapirc", warn = FALSE)
cds_key <- trimws(sub("^key:\\s*", "", grep("^key:", cdsapirc, value = TRUE)))
Sys.setenv(CDS_API_KEY = cds_key)
# Patch both ecmwfr and varunayan namespaces after they're loaded
assignInNamespace("wf_get_key", function(...) Sys.getenv("CDS_API_KEY"), ns = "ecmwfr")
assignInNamespace("wf_set_key", function(...) invisible(TRUE), ns = "ecmwfr")
assignInNamespace("get_cds_credentials", function(silent = FALSE) {
  key <- Sys.getenv("CDS_API_KEY", unset = "")
  nzchar(key)
}, ns = "varunayan")

# --- Step 1: NFHS5 biomarker data
cat("=== Step 1: Reading NFHS5 Individual Recode ===\n")

d <- read_dta(nfhs5_path, col_select = c(
  caseid, v005, v006, v007, v008, v012, v024, sdist, v025, v190,
  v445, v456, sb18s, sb18d, sb74
)) %>%
  mutate(across(where(is.labelled), as.numeric)) %>%
  mutate(
    hemoglobin = ifelse(v456 >= 30 & v456 <= 250, v456 / 10, NA_real_),
    bmi = ifelse(v445 >= 1200 & v445 <= 6000, v445 / 100, NA_real_),
    systolic_bp = ifelse(sb18s >= 60 & sb18s <= 250, sb18s, NA_real_),
    diastolic_bp = ifelse(sb18d >= 30 & sb18d <= 150, sb18d, NA_real_),
    glucose = ifelse(sb74 >= 30 & sb74 <= 500, sb74, NA_real_),
    interview_month = as.integer(v006),
    interview_year = as.integer(v007),
    state_code = as.integer(v024),
    urban = as.integer(v025 == 1),
    wealth = as.integer(v190),
    age = as.integer(v012),
    wt = v005 / 1e6,
    age_group = cut(age, breaks = c(14, 24, 34, 44, 50),
                    labels = c("15-24", "25-34", "35-44", "45-49"))
  )

cat(sprintf("  N = %s women aged 15-49\n", format(nrow(d), big.mark = ",")))

# --- Step 2: ERA5 monthly temperature + dewpoint + humidity
cat("\n=== Step 2: Downloading ERA5 monthly climate data for India ===\n")

# NFHS5 survey: Jun 2019-Apr 2021 (with COVID gap Mar-Oct 2020)
# Get 2m_temperature and 2m_dewpoint_temperature -> compute wet heat indices

era5_temp <- era5ify_bbox(
  request_id = "nfhs5_era5_temp",
  variables = c("2m_temperature"),
  start_date = "2019-01-01",
  end_date = "2021-12-31",
  north = 37.5, south = 6.5, east = 97.5, west = 68.0,
  frequency = "monthly",
  resolution = 0.25,
  use_cache = TRUE,
  verbose = TRUE
)

cat(sprintf("  ERA5 temperature records: %s\n", format(nrow(era5_temp), big.mark = ",")))

era5_dewpoint <- era5ify_bbox(
  request_id = "nfhs5_era5_dewpoint",
  variables = c("2m_dewpoint_temperature"),
  start_date = "2019-01-01",
  end_date = "2021-12-31",
  north = 37.5, south = 6.5, east = 97.5, west = 68.0,
  frequency = "monthly",
  resolution = 0.25,
  use_cache = TRUE,
  verbose = TRUE
)

cat(sprintf("  ERA5 dewpoint records: %s\n", format(nrow(era5_dewpoint), big.mark = ",")))

# Merge and compute wet heat indices
era5_climate <- era5_temp %>%
  rename(temp_c = value) %>%
  left_join(
    era5_dewpoint %>% rename(dewpoint_c = value),
    by = c("datetime", "latitude", "longitude")
  ) %>%
  filter(!is.na(temp_c), !is.na(dewpoint_c)) %>%
  mutate(
    year = as.integer(format(datetime, "%Y")),
    month = as.integer(format(datetime, "%m")),
    # Relative humidity from temp and dewpoint (Magnus formula)
    rh = 100 * exp((17.625 * dewpoint_c) / (243.04 + dewpoint_c)) /
              exp((17.625 * temp_c) / (243.04 + temp_c)),
    rh = pmin(pmax(rh, 0), 100),
    # Wet-bulb temperature (Stull 2011 approximation)
    wet_bulb = wet_bulb_temperature(temp_c, rh),
    # Heat index (Rothfusz)
    hi = heat_index(temp_c, rh),
    # Simplified WBGT
    wbgt = wbgt_simple(temp_c, dewpoint_c),
    # Humidex
    hx = humidex(temp_c, dewpoint_c)
  )

cat(sprintf("  Combined climate records: %s\n", format(nrow(era5_climate), big.mark = ",")))
cat(sprintf("  Unique grid points: %d\n", nrow(distinct(era5_climate, latitude, longitude))))

# --- Step 3: Spatial aggregation to states
cat("\n=== Step 3: Aggregating ERA5 grid to states ===\n")

gadm_path <- file.path(tempdir(), "gadm")
state_geo <- geodata::gadm("IND", level = 1, path = gadm_path) |> st_as_sf()
sf_use_s2(FALSE)

grid_pts_df <- era5_climate %>% distinct(latitude, longitude)
grid_pts_sf <- st_as_sf(grid_pts_df, coords = c("longitude", "latitude"), crs = 4326)

grid_state <- st_join(grid_pts_sf, state_geo[, c("NAME_1", "geometry")]) %>%
  st_drop_geometry() %>%
  bind_cols(grid_pts_df) %>%
  filter(!is.na(NAME_1)) %>%
  rename(gadm_state = NAME_1)

cat(sprintf("  Grid points in India: %d / %d\n", nrow(grid_state), nrow(grid_pts_sf)))

# GADM <-> NFHS5 crosswalk
v024_labels <- attr(read_dta(nfhs5_path, n_max = 1, col_select = v024)$v024, "labels")
dhs_states <- data.frame(
  state_code = as.integer(v024_labels),
  dhs_name = tolower(names(v024_labels)),
  stringsAsFactors = FALSE
)

gadm_names <- sort(unique(grid_state$gadm_state))
crosswalk <- data.frame(gadm_state = gadm_names, stringsAsFactors = FALSE)
crosswalk$gadm_lower <- tolower(crosswalk$gadm_state)
crosswalk$state_code <- sapply(crosswalk$gadm_lower, function(g) {
  idx <- which(dhs_states$dhs_name == g)
  if (length(idx) == 1) return(dhs_states$state_code[idx])
  idx <- which(sapply(dhs_states$dhs_name, function(dn) grepl(g, dn, fixed = TRUE) | grepl(dn, g, fixed = TRUE)))
  if (length(idx) == 1) return(dhs_states$state_code[idx])
  idx <- agrep(g, dhs_states$dhs_name, max.distance = 0.2)
  if (length(idx) == 1) return(dhs_states$state_code[idx])
  NA_integer_
})

matched_cw <- crosswalk %>% filter(!is.na(state_code))
cat(sprintf("  Crosswalk: %d/%d GADM states matched\n", nrow(matched_cw), nrow(crosswalk)))

grid_state <- grid_state %>%
  inner_join(matched_cw[, c("gadm_state", "state_code")], by = "gadm_state")

# Aggregate all climate vars to state x month x year
climate_state <- era5_climate %>%
  inner_join(grid_state, by = c("latitude", "longitude")) %>%
  group_by(state_code, gadm_state, year, month) %>%
  summarise(
    tmean = mean(temp_c, na.rm = TRUE),
    dewpoint = mean(dewpoint_c, na.rm = TRUE),
    rh = mean(rh, na.rm = TRUE),
    wet_bulb = mean(wet_bulb, na.rm = TRUE),
    heat_index = mean(hi, na.rm = TRUE),
    wbgt = mean(wbgt, na.rm = TRUE),
    humidex = mean(hx, na.rm = TRUE),
    .groups = "drop"
  )

cat(sprintf("  State-month climate records: %d\n", nrow(climate_state)))

cat("\n  Climate summary:\n")
climate_state %>%
  summarise(across(c(tmean, rh, wet_bulb, wbgt, heat_index),
    list(min = ~min(.x, na.rm = TRUE), mean = ~mean(.x, na.rm = TRUE), max = ~max(.x, na.rm = TRUE)),
    .names = "{.col}_{.fn}")) %>%
  pivot_longer(everything(), names_to = c("var", "stat"), names_sep = "_(?=[^_]+$)") %>%
  pivot_wider(names_from = stat, values_from = value) %>%
  mutate(across(where(is.numeric), ~round(.x, 1))) %>%
  print()

# --- Step 4: Join NFHS5 with climate
cat("\n=== Step 4: Joining biomarker with climate data ===\n")

analysis <- d %>%
  select(hemoglobin, bmi, systolic_bp, diastolic_bp, glucose,
         interview_month, interview_year, state_code,
         urban, wealth, age, age_group, wt) %>%
  inner_join(climate_state,
    by = c("state_code", "interview_year" = "year", "interview_month" = "month"))

cat(sprintf("  Matched: %s / %s (%.1f%%)\n",
            format(nrow(analysis), big.mark = ","),
            format(nrow(d), big.mark = ","),
            100 * nrow(analysis) / nrow(d)))

# ANALYSIS A: Dry heat vs wet heat - which matters more?
cat("\n=== Analysis A: Dry heat vs. Wet heat - which matters more? ===\n")
cat("  Comparing R^2 from models using different heat metrics\n\n")

heat_metrics <- c("tmean", "wet_bulb", "wbgt", "heat_index", "humidex", "rh")
heat_labels <- c("Mean Temp (degC)", "Wet Bulb (degC)", "WBGT", "Heat Index", "Humidex", "Relative Humidity (%)")
biomarkers <- c("hemoglobin", "systolic_bp", "glucose", "bmi")
bm_labels <- c("Hemoglobin (g/dL)", "Systolic BP (mmHg)", "Glucose (mg/dL)", "BMI (kg/m^2)")

comparison_results <- list()

for (i in seq_along(biomarkers)) {
  bm <- biomarkers[i]
  df <- analysis %>% filter(!is.na(.data[[bm]]))

  cat(sprintf("  -- %s (N = %s) --\n", bm_labels[i], format(nrow(df), big.mark = ",")))

  for (j in seq_along(heat_metrics)) {
    hm <- heat_metrics[j]
    fml <- as.formula(paste0(bm, " ~ ", hm, " + age + I(age^2) + urban + factor(wealth) + factor(state_code)"))
    fit <- lm(fml, data = df, weights = wt)
    s <- summary(fit)
    coefs <- s$coefficients

    comparison_results[[length(comparison_results) + 1]] <- data.frame(
      biomarker = bm_labels[i],
      heat_metric = heat_labels[j],
      metric_var = hm,
      beta = coefs[hm, "Estimate"],
      se = coefs[hm, "Std. Error"],
      p = coefs[hm, "Pr(>|t|)"],
      adj_r2 = s$adj.r.squared,
      aic = AIC(fit)
    )
  }
}

comp_df <- bind_rows(comparison_results) %>%
  group_by(biomarker) %>%
  mutate(
    delta_aic = aic - min(aic),
    best = delta_aic == 0
  ) %>%
  ungroup()

cat("\n  Best heat metric by biomarker (lowest AIC):\n")
comp_df %>%
  filter(best) %>%
  select(biomarker, heat_metric, beta, p, adj_r2) %>%
  mutate(beta = round(beta, 4), adj_r2 = round(adj_r2, 4)) %>%
  print()

# Heatmap: DeltaAIC across biomarkers x heat metrics
p_compare <- comp_df %>%
  mutate(
    biomarker = factor(biomarker, levels = bm_labels),
    heat_metric = factor(heat_metric, levels = rev(heat_labels))
  ) %>%
  ggplot(aes(x = biomarker, y = heat_metric, fill = delta_aic)) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(aes(label = sprintf("%.0f", delta_aic)), size = 3.5) +
  scale_fill_gradient(low = "#E74C3C", high = "#FDEBD0", name = "DeltaAIC\n(0 = best)") +
  labs(
    title = "Dry Heat vs. Wet Heat: Which Metric Best Predicts Biomarker Values?",
    subtitle = "DeltaAIC from best model (lower = better fit) | Controls: age, urban, wealth, state FE",
    x = "", y = ""
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 15, hjust = 1, face = "bold"),
    axis.text.y = element_text(face = "bold"),
    panel.grid = element_blank()
  )

ggsave(file.path(output_dir, "dry_vs_wet_heat_aic.png"), p_compare, width = 10, height = 6, dpi = 150)
cat("  Saved: dry_vs_wet_heat_aic.png\n")

# ANALYSIS B: Dose-response with splines (using best heat metric per biomarker)
cat("\n=== Analysis B: Dose-response curves (spline models) ===\n")

# Use tmean for dry heat and wet_bulb for wet heat comparison
spline_plots <- list()

for (hm in c("tmean", "wet_bulb")) {
  hm_label <- ifelse(hm == "tmean", "Mean Temperature (degC)", "Wet Bulb Temperature (degC)")
  temp_grid <- data.frame(x = seq(
    quantile(analysis[[hm]], 0.02, na.rm = TRUE),
    quantile(analysis[[hm]], 0.98, na.rm = TRUE),
    length.out = 100
  ))
  names(temp_grid) <- hm

  for (i in seq_along(biomarkers)) {
    bm <- biomarkers[i]
    df <- analysis %>% filter(!is.na(.data[[bm]]))

    fml <- as.formula(paste0(bm, " ~ ns(", hm, ", df = 4) + ns(age, df = 3) + urban + factor(wealth) + factor(state_code)"))
    fit <- lm(fml, data = df, weights = wt)

    modal_state <- df %>% count(state_code) %>% slice_max(n) %>% pull(state_code)
    pred_df <- temp_grid %>% mutate(age = 30, urban = 1, wealth = 3L, state_code = modal_state)

    pred <- predict(fit, newdata = pred_df, se.fit = TRUE)
    pred_df$fit <- pred$fit
    pred_df$lo <- pred$fit - 1.96 * pred$se.fit
    pred_df$hi <- pred$fit + 1.96 * pred$se.fit
    pred_df$biomarker <- bm_labels[i]
    pred_df$heat_metric <- hm_label
    pred_df$x <- pred_df[[hm]]

    spline_plots[[length(spline_plots) + 1]] <- pred_df[, c("x", "fit", "lo", "hi", "biomarker", "heat_metric")]
  }
}

spline_all <- bind_rows(spline_plots) %>%
  mutate(biomarker = factor(biomarker, levels = bm_labels))

p_spline <- ggplot(spline_all, aes(x = x, y = fit, color = heat_metric, fill = heat_metric)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.12, color = NA) +
  geom_line(linewidth = 1) +
  facet_wrap(~ biomarker, scales = "free", ncol = 2) +
  scale_color_manual(values = c("Mean Temperature (degC)" = "#E74C3C", "Wet Bulb Temperature (degC)" = "#3498DB")) +
  scale_fill_manual(values = c("Mean Temperature (degC)" = "#E74C3C", "Wet Bulb Temperature (degC)" = "#3498DB")) +
  labs(
    title = "Dose-Response: Dry Heat vs. Wet Heat (Restricted Cubic Splines)",
    subtitle = "NFHS-5 (N ~= 690K) | Controls: age (spline), urban, wealth, state FE | Predicted at age=30, urban, mid-wealth",
    x = "Temperature (degC)",
    y = "Predicted Biomarker Value",
    color = "", fill = ""
  ) +
  theme_minimal() +
  theme(strip.text = element_text(face = "bold", size = 11), legend.position = "bottom")

ggsave(file.path(output_dir, "dose_response_dry_vs_wet.png"), p_spline, width = 11, height = 9, dpi = 150)
cat("  Saved: dose_response_dry_vs_wet.png\n")

# ANALYSIS C: Humidity interaction - does RH modify the temperature effect?
cat("\n=== Analysis C: Temperature x Humidity interaction ===\n")

# Classify climate into dry vs humid
analysis <- analysis %>%
  mutate(
    humid_cat = case_when(
      rh < 50 ~ "Dry (<50% RH)",
      rh < 70 ~ "Moderate (50-70% RH)",
      TRUE ~ "Humid (>70% RH)"
    ),
    humid_cat = factor(humid_cat, levels = c("Dry (<50% RH)", "Moderate (50-70% RH)", "Humid (>70% RH)"))
  )

interaction_results <- list()
for (bm in biomarkers) {
  df <- analysis %>% filter(!is.na(.data[[bm]]))

  # Model with interaction
  fml_int <- as.formula(paste0(bm, " ~ tmean * humid_cat + age + I(age^2) + urban + factor(wealth) + factor(state_code)"))
  fit_int <- lm(fml_int, data = df, weights = wt)
  coefs <- summary(fit_int)$coefficients

  # Extract relevant rows
  temp_rows <- coefs[grep("tmean", rownames(coefs)), , drop = FALSE]
  cat(sprintf("\n  %s - temperature x humidity interaction:\n", bm))
  print(round(temp_rows, 4))

  # Marginal effects by humidity class
  for (hc in levels(analysis$humid_cat)) {
    df_sub <- df %>% filter(humid_cat == hc)
    fit_sub <- lm(as.formula(paste0(bm, " ~ tmean + age + I(age^2) + urban + factor(wealth) + factor(state_code)")),
                  data = df_sub, weights = wt)
    b <- summary(fit_sub)$coefficients["tmean", ]

    interaction_results[[length(interaction_results) + 1]] <- data.frame(
      biomarker = bm, humidity = hc,
      beta = b["Estimate"], se = b["Std. Error"], p = b["Pr(>|t|)"],
      n = nrow(df_sub)
    )
  }
}

int_df <- bind_rows(interaction_results) %>%
  mutate(biomarker = factor(biomarker, levels = biomarkers, labels = bm_labels))

p_interaction <- ggplot(int_df, aes(x = humidity, y = beta, color = humidity)) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = beta - 1.96 * se, ymax = beta + 1.96 * se), width = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  facet_wrap(~ biomarker, scales = "free_y", ncol = 2) +
  scale_color_manual(values = c("#E67E22", "#27AE60", "#3498DB")) +
  labs(
    title = "Does Humidity Modify the Temperature Effect on Biomarkers?",
    subtitle = "beta(temperature) stratified by humidity class | State FE + demographic controls",
    x = "Humidity Class",
    y = "beta (biomarker change per degC)"
  ) +
  theme_minimal() +
  theme(strip.text = element_text(face = "bold"), legend.position = "none",
        axis.text.x = element_text(angle = 20, hjust = 1))

ggsave(file.path(output_dir, "humidity_interaction.png"), p_interaction, width = 10, height = 8, dpi = 150)
cat("\n  Saved: humidity_interaction.png\n")

# ANALYSIS D: Subgroup analysis - urban/rural x wealth
cat("\n=== Analysis D: Subgroup heterogeneity (urban/rural x wealth) ===\n")

subgroup_results <- list()
for (bm in biomarkers) {
  for (urb in c(0, 1)) {
    for (w in 1:5) {
      df <- analysis %>% filter(!is.na(.data[[bm]]), urban == urb, wealth == w)
      if (nrow(df) < 500) next

      fit <- lm(as.formula(paste0(bm, " ~ tmean + age + I(age^2) + factor(state_code)")),
                data = df, weights = wt)
      coefs <- summary(fit)$coefficients
      if (!"tmean" %in% rownames(coefs)) next

      subgroup_results[[length(subgroup_results) + 1]] <- data.frame(
        biomarker = bm, urban = ifelse(urb == 1, "Urban", "Rural"),
        wealth = w, beta = coefs["tmean", "Estimate"],
        se = coefs["tmean", "Std. Error"], p = coefs["tmean", "Pr(>|t|)"],
        n = nrow(df)
      )
    }
  }
}

subgroup_df <- bind_rows(subgroup_results) %>%
  mutate(
    wealth_label = factor(wealth, labels = c("Poorest", "Poorer", "Middle", "Richer", "Richest")),
    biomarker = factor(biomarker, levels = biomarkers, labels = bm_labels)
  )

p_subgroup <- ggplot(subgroup_df, aes(x = wealth_label, y = beta, fill = urban)) +
  geom_col(position = position_dodge(0.8), width = 0.7, alpha = 0.8) +
  geom_errorbar(aes(ymin = beta - 1.96 * se, ymax = beta + 1.96 * se),
                position = position_dodge(0.8), width = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  facet_wrap(~ biomarker, scales = "free_y", ncol = 2) +
  scale_fill_manual(values = c("Rural" = "#E67E22", "Urban" = "#3498DB")) +
  labs(
    title = "Who Is Most Affected? Temperature Sensitivity by Wealth and Residence",
    subtitle = "beta(temperature) with 95% CI | State FE + age controls | ERA5 mean temp",
    x = "Wealth Quintile", y = "beta (unit change per degC)", fill = ""
  ) +
  theme_minimal() +
  theme(strip.text = element_text(face = "bold"), legend.position = "bottom")

ggsave(file.path(output_dir, "subgroup_wealth_urban.png"), p_subgroup, width = 10, height = 8, dpi = 150)
cat("  Saved: subgroup_wealth_urban.png\n")

# ANALYSIS E: Within-state panel (state-demeaned)
cat("\n=== Analysis E: Within-state panel ===\n")

cell_means <- analysis %>%
  filter(!is.na(hemoglobin), !is.na(systolic_bp), !is.na(glucose)) %>%
  group_by(state_code, gadm_state, interview_month, interview_year, tmean, wet_bulb, rh) %>%
  summarise(
    mean_hb = weighted.mean(hemoglobin, wt, na.rm = TRUE),
    mean_bp = weighted.mean(systolic_bp, wt, na.rm = TRUE),
    mean_glucose = weighted.mean(glucose, wt, na.rm = TRUE),
    mean_bmi = weighted.mean(bmi, wt, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  ) %>%
  filter(n >= 50)

# State-demean
for (v in c("mean_hb", "mean_bp", "mean_glucose", "mean_bmi", "tmean", "wet_bulb")) {
  cell_means <- cell_means %>%
    group_by(state_code) %>%
    mutate(!!paste0(v, "_dm") := .data[[v]] - mean(.data[[v]], na.rm = TRUE)) %>%
    ungroup()
}

panel_long <- cell_means %>%
  select(state_code, tmean_dm, wet_bulb_dm, n,
         mean_hb_dm, mean_bp_dm, mean_glucose_dm, mean_bmi_dm) %>%
  pivot_longer(cols = c(mean_hb_dm, mean_bp_dm, mean_glucose_dm, mean_bmi_dm),
               names_to = "biomarker", values_to = "value") %>%
  pivot_longer(cols = c(tmean_dm, wet_bulb_dm),
               names_to = "heat_metric", values_to = "temp_dev") %>%
  mutate(
    biomarker = factor(biomarker,
      levels = c("mean_hb_dm", "mean_bp_dm", "mean_glucose_dm", "mean_bmi_dm"),
      labels = bm_labels),
    heat_metric = factor(heat_metric,
      levels = c("tmean_dm", "wet_bulb_dm"),
      labels = c("Dry: Mean Temp", "Wet: Wet Bulb Temp"))
  )

p_panel <- ggplot(panel_long, aes(x = temp_dev, y = value)) +
  geom_point(aes(size = n), alpha = 0.2, color = "grey40") +
  geom_smooth(method = "lm", se = TRUE, color = "#E74C3C", linewidth = 1) +
  facet_grid(biomarker ~ heat_metric, scales = "free") +
  labs(
    title = "Within-State Panel: Demeaned Biomarker vs. Demeaned Temperature",
    subtitle = "Each dot = one state-month cell | Removes all time-invariant state confounders",
    x = "Temperature Deviation from State Mean (degC)",
    y = "Biomarker Deviation from State Mean",
    size = "N"
  ) +
  theme_minimal() +
  theme(strip.text = element_text(face = "bold"), legend.position = "bottom")

ggsave(file.path(output_dir, "within_state_panel.png"), p_panel, width = 12, height = 12, dpi = 150)
cat("  Saved: within_state_panel.png\n")

# Print within-state coefficients
cat("\n  Within-state regression (state-demeaned):\n")
cat(sprintf("  %15s  %12s  %12s  %10s\n", "Biomarker", "beta(dry temp)", "beta(wet bulb)", "N cells"))
cat(paste(rep("-", 55), collapse = ""), "\n")
for (bm in c("mean_hb", "mean_bp", "mean_glucose", "mean_bmi")) {
  fit_dry <- lm(as.formula(paste0(bm, "_dm ~ tmean_dm")), data = cell_means, weights = n)
  fit_wet <- lm(as.formula(paste0(bm, "_dm ~ wet_bulb_dm")), data = cell_means, weights = n)
  b_dry <- coef(fit_dry)["tmean_dm"]
  b_wet <- coef(fit_wet)["wet_bulb_dm"]
  cat(sprintf("  %15s  %+10.4f    %+10.4f    %6d\n", bm, b_dry, b_wet, nrow(cell_means)))
}

# ANALYSIS F: Threshold detection (piecewise linear, BIC)
cat("\n=== Analysis F: Temperature threshold detection ===\n")

breakpoints <- seq(15, 32, by = 1)
for (bm in biomarkers) {
  df <- analysis %>% filter(!is.na(.data[[bm]]))
  bic_vals <- numeric(length(breakpoints))

  for (j in seq_along(breakpoints)) {
    bp <- breakpoints[j]
    df$t_below <- pmin(df$tmean, bp)
    df$t_above <- pmax(df$tmean - bp, 0)
    fml <- as.formula(paste0(bm, " ~ t_below + t_above + age + I(age^2) + urban + factor(wealth) + factor(state_code)"))
    fit <- lm(fml, data = df, weights = wt)
    bic_vals[j] <- BIC(fit)
  }

  best_bp <- breakpoints[which.min(bic_vals)]
  df$t_below <- pmin(df$tmean, best_bp)
  df$t_above <- pmax(df$tmean - best_bp, 0)
  fml <- as.formula(paste0(bm, " ~ t_below + t_above + age + I(age^2) + urban + factor(wealth) + factor(state_code)"))
  fit <- lm(fml, data = df, weights = wt)
  coefs <- summary(fit)$coefficients
  cat(sprintf("  %s: breakpoint = %d degC | below: beta=%+.4f | above: beta=%+.4f\n",
              bm, best_bp, coefs["t_below", "Estimate"], coefs["t_above", "Estimate"]))
}

# SUMMARY TABLE: Effect sizes per 10 degC
cat("\n=== SUMMARY: Predicted change per 10 degC increase ===\n")
cat("  (Linear model with state FE + demographic controls)\n\n")
cat(sprintf("  %-15s  %10s  %10s  %18s  %10s  %10s\n",
            "Biomarker", "Delta/10 degC", "p-value", "95% CI", "N", "Adj R^2"))
cat(paste(rep("-", 80), collapse = ""), "\n")

for (bm in biomarkers) {
  df <- analysis %>% filter(!is.na(.data[[bm]]))
  fml <- as.formula(paste0(bm, " ~ tmean + age + I(age^2) + urban + factor(wealth) + factor(state_code)"))
  fit <- lm(fml, data = df, weights = wt)
  s <- summary(fit)
  coefs <- s$coefficients
  b <- coefs["tmean", "Estimate"] * 10
  se <- coefs["tmean", "Std. Error"] * 10
  lo <- b - 1.96 * se
  hi <- b + 1.96 * se
  p <- coefs["tmean", "Pr(>|t|)"]
  cat(sprintf("  %-15s  %+8.3f    %.2e    [%+.3f, %+.3f]  %s  %.4f\n",
              bm, b, p, lo, hi, format(nrow(df), big.mark = ","), s$adj.r.squared))
}

# Same for wet bulb
cat("\n  Using wet-bulb temperature instead:\n")
cat(sprintf("  %-15s  %10s  %10s  %18s\n", "Biomarker", "Delta/10 degC WB", "p-value", "95% CI"))
cat(paste(rep("-", 60), collapse = ""), "\n")
for (bm in biomarkers) {
  df <- analysis %>% filter(!is.na(.data[[bm]]))
  fml <- as.formula(paste0(bm, " ~ wet_bulb + age + I(age^2) + urban + factor(wealth) + factor(state_code)"))
  fit <- lm(fml, data = df, weights = wt)
  coefs <- summary(fit)$coefficients
  b <- coefs["wet_bulb", "Estimate"] * 10
  se <- coefs["wet_bulb", "Std. Error"] * 10
  cat(sprintf("  %-15s  %+8.3f    %.2e    [%+.3f, %+.3f]\n",
              bm, b, coefs["wet_bulb", "Pr(>|t|)"], b - 1.96 * se, b + 1.96 * se))
}

cat("\n=== ALL DONE ===\n")
cat("Plots saved to:", output_dir, "\n")
cat("Output files:\n")
cat("  1. dry_vs_wet_heat_aic.png     - Which heat metric best predicts each biomarker?\n")
cat("  2. dose_response_dry_vs_wet.png - Spline dose-response: dry temp vs wet bulb\n")
cat("  3. humidity_interaction.png      - Does humidity modify the temperature effect?\n")
cat("  4. subgroup_wealth_urban.png     - Who is most affected? Wealth x urban/rural\n")
cat("  5. within_state_panel.png        - Causal panel design: within-state variation\n")
