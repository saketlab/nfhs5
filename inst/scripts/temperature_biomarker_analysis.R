#!/usr/bin/env Rscript
# Temperature x Biomarker Analysis
# Hypothesis: ambient temperature at time of survey affects biomarker measurements
#
# Biomarkers: hemoglobin (v456), systolic BP (sb18s), blood glucose (sb74), BMI (v445)
# Temperature: IMD monthly tmax/tmin aggregated to state level
# Linkage: state x interview month x interview year

library(haven)
library(dplyr)
library(varunayan)
library(sf)
library(ggplot2)

# --- Step 1: Extract NFHS5 biomarker data
cat("=== Step 1: Reading NFHS5 Individual Recode ===\n")

nfhs5_path <- "/home/saket/github/2025_NFHS_Comparative/data_NFHS1-5/NFHS5/Individual/IAIR7EFL.DTA"

d <- read_dta(nfhs5_path, col_select = c(
  caseid, v005, v006, v007, v008, v012, v024, sdist, v025, v190,
  v445,   # BMI x 100

v456,   # hemoglobin adjusted (g/dL x 10)
  sb18s,  # systolic BP (mmHg)
  sb18d,  # diastolic BP (mmHg)
  sb74    # random capillary blood glucose (mg/dL)
))

cat(sprintf("  Raw records: %s\n", format(nrow(d), big.mark = ",")))

# Strip haven labels to plain numeric
d <- d %>%
  mutate(across(where(is.labelled), as.numeric))

# --- Step 2: Clean biomarker values
cat("=== Step 2: Cleaning biomarker values ===\n")

d <- d %>%
  mutate(
    # Hemoglobin: g/dL with 1 decimal -> divide by 10; valid range 3-25 g/dL
    hemoglobin = ifelse(v456 >= 30 & v456 <= 250, v456 / 10, NA_real_),
    # BMI: stored x 100; valid range 12-60 kg/m^2
    bmi = ifelse(v445 >= 1200 & v445 <= 6000, v445 / 100, NA_real_),
    # Systolic BP: valid range 60-250 mmHg
    systolic_bp = ifelse(sb18s >= 60 & sb18s <= 250, sb18s, NA_real_),
    # Diastolic BP: valid range 30-150 mmHg
    diastolic_bp = ifelse(sb18d >= 30 & sb18d <= 150, sb18d, NA_real_),
    # Blood glucose: valid range 30-500 mg/dL
    glucose = ifelse(sb74 >= 30 & sb74 <= 500, sb74, NA_real_),
    # Controls
    interview_month = as.integer(v006),
    interview_year = as.integer(v007),
    state_code = as.integer(v024),
    district_code = as.integer(sdist),
    urban = as.integer(v025 == 1),
    wealth = as.integer(v190),
    age = as.integer(v012),
    wt = v005 / 1e6
  )

cat(sprintf("  Non-missing hemoglobin: %s\n", format(sum(!is.na(d$hemoglobin)), big.mark = ",")))
cat(sprintf("  Non-missing systolic BP: %s\n", format(sum(!is.na(d$systolic_bp)), big.mark = ",")))
cat(sprintf("  Non-missing glucose: %s\n", format(sum(!is.na(d$glucose)), big.mark = ",")))
cat(sprintf("  Non-missing BMI: %s\n", format(sum(!is.na(d$bmi)), big.mark = ",")))

# Survey coverage: which months/years?
cat("\n  Interview year x month distribution:\n")
print(table(d$interview_year, d$interview_month))

cat("\n=== Step 3: Downloading IMD temperature (tmax/tmin, monthly, 1.0 deg) ===\n")

# IMD ships tmax and tmin as separate series; mean temperature is their midpoint.
imd_monthly <- function(var_type) {
  imd_temperature_bbox(
    request_id = paste0("nfhs5_imd_", var_type, "_2019_2021"),
    start_year = 2019, end_year = 2021,
    north = 37.5, south = 6.5,
    east = 97.5, west = 68.0,
    var_type = var_type,
    frequency = "monthly",
    use_cache = TRUE
  )
}

imd_tmax <- imd_monthly("tmax") %>% rename(tmax = temperature)
imd_tmin <- imd_monthly("tmin") %>% rename(tmin = temperature)

imd_temp <- inner_join(imd_tmax, imd_tmin,
                       by = c("date", "latitude", "longitude")) %>%
  mutate(
    year = as.integer(format(date, "%Y")),
    month = as.integer(format(date, "%m")),
    temperature = (tmax + tmin) / 2
  ) %>%
  filter(year >= 2019, year <= 2021) %>%
  select(latitude, longitude, year, month, temperature)

cat(sprintf("  IMD temp records: %s\n", format(nrow(imd_temp), big.mark = ",")))
cat(sprintf("  Year range: %d to %d\n", min(imd_temp$year), max(imd_temp$year)))
cat(sprintf("  Unique grid points: %d\n", nrow(distinct(imd_temp, latitude, longitude))))

# --- Step 4: Aggregate temperature to states
cat("\n=== Step 4: Spatial aggregation to states ===\n")

# Get India state boundaries from GADM
gadm_path <- file.path(tempdir(), "gadm")
state_geo <- geodata::gadm("IND", level = 1, path = gadm_path) |> st_as_sf()
cat(sprintf("  GADM states: %d\n", nrow(state_geo)))

sf_use_s2(FALSE)

# Spatial join: assign each IMD grid point to a GADM state
grid_pts_df <- imd_temp %>% distinct(latitude, longitude)
grid_pts_sf <- st_as_sf(grid_pts_df, coords = c("longitude", "latitude"), crs = 4326)

grid_state <- st_join(grid_pts_sf, state_geo[, c("NAME_1", "geometry")]) %>%
  st_drop_geometry() %>%
  bind_cols(grid_pts_df) %>%
  filter(!is.na(NAME_1)) %>%
  rename(gadm_state = NAME_1)

cat(sprintf("  Grid points in India: %d / %d\n", nrow(grid_state), nrow(grid_pts_sf)))

# Build GADM <-> NFHS5 state code crosswalk
# Extract value labels from the DTA
v024_labels <- attr(read_dta(nfhs5_path, n_max = 1, col_select = v024)$v024, "labels")
dhs_states <- data.frame(
  state_code = as.integer(v024_labels),
  dhs_name = tolower(names(v024_labels)),
  stringsAsFactors = FALSE
)

# Fuzzy match GADM names to DHS names
gadm_names <- sort(unique(grid_state$gadm_state))
crosswalk <- data.frame(gadm_state = gadm_names, stringsAsFactors = FALSE)
crosswalk$gadm_lower <- tolower(crosswalk$gadm_state)

# Use agrep for fuzzy matching
crosswalk$state_code <- sapply(crosswalk$gadm_lower, function(g) {
  # Try exact substring first
  idx <- which(dhs_states$dhs_name == g)
  if (length(idx) == 1) return(dhs_states$state_code[idx])
  # Try partial match
  idx <- which(sapply(dhs_states$dhs_name, function(d) grepl(g, d, fixed = TRUE) | grepl(d, g, fixed = TRUE)))
  if (length(idx) == 1) return(dhs_states$state_code[idx])
  # Fuzzy match
  idx <- agrep(g, dhs_states$dhs_name, max.distance = 0.2)
  if (length(idx) == 1) return(dhs_states$state_code[idx])
  NA_integer_
})

matched <- crosswalk %>% filter(!is.na(state_code))
unmatched <- crosswalk %>% filter(is.na(state_code))
cat(sprintf("  Crosswalk: %d/%d GADM states matched to NFHS5 codes\n",
            nrow(matched), nrow(crosswalk)))
if (nrow(unmatched) > 0) {
  cat("  Unmatched GADM states:", paste(unmatched$gadm_state, collapse = ", "), "\n")
}

# Apply crosswalk and aggregate
grid_state <- grid_state %>%
  inner_join(matched[, c("gadm_state", "state_code")], by = "gadm_state")

temp_state <- imd_temp %>%
  inner_join(grid_state, by = c("latitude", "longitude")) %>%
  group_by(state_code, gadm_state, year, month) %>%
  summarise(tmean = mean(temperature, na.rm = TRUE), .groups = "drop")

cat(sprintf("  State-month temperature records: %d\n", nrow(temp_state)))
cat("\n  Temperature summary (degC):\n")
print(summary(temp_state$tmean))

# --- Step 5: Join NFHS5 with temperature
cat("\n=== Step 5: Joining biomarker data with temperature ===\n")

analysis <- d %>%
  select(hemoglobin, bmi, systolic_bp, diastolic_bp, glucose,
         interview_month, interview_year, state_code, district_code,
         urban, wealth, age, wt) %>%
  inner_join(
    temp_state,
    by = c("state_code", "interview_year" = "year", "interview_month" = "month")
  )

cat(sprintf("  Matched records: %s / %s (%.1f%%)\n",
            format(nrow(analysis), big.mark = ","),
            format(nrow(d), big.mark = ","),
            100 * nrow(analysis) / nrow(d)))

# --- Step 6: Regression models
cat("\n=== Step 6: Regression - Biomarker ~ Temperature + Controls ===\n")
cat("Controls: age + I(age^2) + urban + factor(wealth) + factor(state_code)\n\n")

biomarkers <- c("hemoglobin", "systolic_bp", "glucose", "bmi")
results <- list()

for (bm in biomarkers) {
  cat(sprintf("--- %s ---\n", toupper(bm)))

  df <- analysis %>% filter(!is.na(.data[[bm]]))
  cat(sprintf("  N = %s\n", format(nrow(df), big.mark = ",")))

  if (nrow(df) < 100) {
    cat("  Skipping: too few observations\n\n")
    next
  }

  # Model with state fixed effects
  fml <- as.formula(paste0(bm, " ~ tmean + I(tmean^2) + age + I(age^2) + urban + factor(wealth) + factor(state_code)"))
  fit <- lm(fml, data = df, weights = wt)

  # Extract temperature coefficients
  coefs <- summary(fit)$coefficients
  temp_rows <- coefs[c("tmean", "I(tmean^2)"), , drop = FALSE]
  cat("  Temperature coefficients:\n")
  print(round(temp_rows, 4))
  cat(sprintf("  R^2 = %.4f, Adj R^2 = %.4f\n", summary(fit)$r.squared, summary(fit)$adj.r.squared))

  results[[bm]] <- list(
    fit = fit,
    n = nrow(df),
    temp_coef = temp_rows
  )

  # Simple model without state FE for cleaner temperature signal
  fml_simple <- as.formula(paste0(bm, " ~ tmean + age + I(age^2) + urban + factor(wealth)"))
  fit_simple <- lm(fml_simple, data = df, weights = wt)
  cat("  Without state FE - tmean coefficient:\n")
  print(round(summary(fit_simple)$coefficients["tmean", , drop = FALSE], 4))
  cat("\n")
}

# --- Step 7: Visualization
cat("=== Step 7: Generating plots ===\n")

output_dir <- "/data/github/indiastack/nfhs5/inst/scripts"

# Binned scatter: biomarker means by temperature decile
plot_data <- analysis %>%
  filter(!is.na(hemoglobin), !is.na(tmean)) %>%
  mutate(temp_bin = cut(tmean, breaks = 20)) %>%
  group_by(temp_bin) %>%
  summarise(
    mean_hb = weighted.mean(hemoglobin, wt, na.rm = TRUE),
    mean_bp = weighted.mean(systolic_bp, wt, na.rm = TRUE),
    mean_glucose = weighted.mean(glucose, wt, na.rm = TRUE),
    mean_bmi = weighted.mean(bmi, wt, na.rm = TRUE),
    temp_mid = mean(tmean, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  ) %>%
  filter(n >= 100)

# Hemoglobin vs temperature
p1 <- ggplot(plot_data, aes(x = temp_mid, y = mean_hb)) +
  geom_point(aes(size = n), alpha = 0.7) +
  geom_smooth(method = "lm", formula = y ~ x + I(x^2), se = TRUE, color = "#E74C3C") +
  labs(
    title = "Mean Hemoglobin vs. Ambient Temperature",
    subtitle = "NFHS-5 (2019-21) x IMD monthly mean temperature by state",
    x = "Mean Temperature (degC)",
    y = "Hemoglobin (g/dL)",
    size = "N"
  ) +
  theme_minimal()

ggsave(file.path(output_dir, "hemoglobin_vs_temperature.png"), p1, width = 8, height = 5, dpi = 150)

# Systolic BP vs temperature
p2 <- ggplot(plot_data, aes(x = temp_mid, y = mean_bp)) +
  geom_point(aes(size = n), alpha = 0.7) +
  geom_smooth(method = "lm", formula = y ~ x + I(x^2), se = TRUE, color = "#3498DB") +
  labs(
    title = "Mean Systolic Blood Pressure vs. Ambient Temperature",
    subtitle = "NFHS-5 (2019-21) x IMD monthly mean temperature by state",
    x = "Mean Temperature (degC)",
    y = "Systolic BP (mmHg)",
    size = "N"
  ) +
  theme_minimal()

ggsave(file.path(output_dir, "systolic_bp_vs_temperature.png"), p2, width = 8, height = 5, dpi = 150)

# Blood glucose vs temperature
p3 <- ggplot(plot_data, aes(x = temp_mid, y = mean_glucose)) +
  geom_point(aes(size = n), alpha = 0.7) +
  geom_smooth(method = "lm", formula = y ~ x + I(x^2), se = TRUE, color = "#27AE60") +
  labs(
    title = "Mean Blood Glucose vs. Ambient Temperature",
    subtitle = "NFHS-5 (2019-21) x IMD monthly mean temperature by state",
    x = "Mean Temperature (degC)",
    y = "Blood Glucose (mg/dL)",
    size = "N"
  ) +
  theme_minimal()

ggsave(file.path(output_dir, "glucose_vs_temperature.png"), p3, width = 8, height = 5, dpi = 150)

# BMI vs temperature
p4 <- ggplot(plot_data, aes(x = temp_mid, y = mean_bmi)) +
  geom_point(aes(size = n), alpha = 0.7) +
  geom_smooth(method = "lm", formula = y ~ x + I(x^2), se = TRUE, color = "#9B59B6") +
  labs(
    title = "Mean BMI vs. Ambient Temperature",
    subtitle = "NFHS-5 (2019-21) x IMD monthly mean temperature by state",
    x = "Mean Temperature (degC)",
    y = "BMI (kg/m^2)",
    size = "N"
  ) +
  theme_minimal()

ggsave(file.path(output_dir, "bmi_vs_temperature.png"), p4, width = 8, height = 5, dpi = 150)

# Multi-panel
library(tidyr)

multi_data <- analysis %>%
  select(hemoglobin, systolic_bp, glucose, bmi, tmean, wt) %>%
  pivot_longer(cols = c(hemoglobin, systolic_bp, glucose, bmi),
               names_to = "biomarker", values_to = "value") %>%
  filter(!is.na(value), !is.na(tmean)) %>%
  mutate(temp_bin = cut(tmean, breaks = 15)) %>%
  group_by(biomarker, temp_bin) %>%
  summarise(
    mean_val = weighted.mean(value, wt, na.rm = TRUE),
    temp_mid = mean(tmean, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  ) %>%
  filter(n >= 50) %>%
  mutate(biomarker = factor(biomarker,
    levels = c("hemoglobin", "systolic_bp", "glucose", "bmi"),
    labels = c("Hemoglobin (g/dL)", "Systolic BP (mmHg)", "Glucose (mg/dL)", "BMI (kg/m^2)")
  ))

p_all <- ggplot(multi_data, aes(x = temp_mid, y = mean_val)) +
  geom_point(aes(size = n), alpha = 0.6) +
  geom_smooth(method = "lm", formula = y ~ x + I(x^2), se = TRUE, color = "#E74C3C") +
  facet_wrap(~ biomarker, scales = "free_y", ncol = 2) +
  labs(
    title = "Biomarker Measurements vs. Ambient Temperature at Time of Survey",
    subtitle = "NFHS-5 Individual Recode (2019-21) x IMD gridded temperature aggregated to state-month",
    x = "Mean Temperature (degC)",
    y = "Weighted Mean Biomarker Value",
    size = "N obs"
  ) +
  theme_minimal() +
  theme(strip.text = element_text(face = "bold"))

ggsave(file.path(output_dir, "all_biomarkers_vs_temperature.png"), p_all, width = 10, height = 8, dpi = 150)

cat("  Plots saved to:", output_dir, "\n")

# --- Summary
cat("\n=== SUMMARY ===\n")
for (bm in names(results)) {
  r <- results[[bm]]
  coef_val <- r$temp_coef["tmean", "Estimate"]
  pval <- r$temp_coef["tmean", "Pr(>|t|)"]
  sig <- ifelse(pval < 0.001, "***", ifelse(pval < 0.01, "**", ifelse(pval < 0.05, "*", "ns")))
  cat(sprintf("  %15s: beta(tmean) = %+.4f [%s]  (N = %s)\n",
              bm, coef_val, sig, format(r$n, big.mark = ",")))
}
cat("\nDone.\n")
