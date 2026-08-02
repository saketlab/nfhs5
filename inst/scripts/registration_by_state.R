# registration_by_state.R
#
# Computes weighted birth and death registration % by state from NFHS-5
# unit-level data.
#
# Birth registration: household_member.hv140
#   Denominator : hv140 is not NA  (children under 5 only - confirmed by data)
#   Registered  : hv140 %in% c(1, 2)  (1=has cert, 2=registered without cert)
#
# Death registration: household.sh91_1 .. sh91_5
#   Each slot represents one death in the household.
#   NA = no death in that slot (excluded from denominator).
#   0 = not registered, 1 = registered.
#   Weight is the household weight applied per-slot.
#
# Weight: hv005 / 1e6 (household sample weight, 6 decimal places)
# State:  hv024 (numeric code decoded via labels.duckdb)

library(devtools)
load_all(".")   # or: library(nfhs5)

DATA_DIR <- "/home/saket/data/nfhs5"

con <- nfhs5_connect(DATA_DIR)

state_labels <- nfhs5_val_labels(con, "hv024", table = "household", as_vector = TRUE)

# -- 1. Birth registration
hm <- dplyr::tbl(con, "household_member")

birth_reg <- hm |>
  dplyr::filter(!is.na(hv140)) |>
  dplyr::mutate(
    w      = hv005 / 1e6,
    is_reg = as.integer(hv140 %in% c(1L, 2L))
  ) |>
  dplyr::group_by(hv024) |>
  dplyr::summarise(
    total_births      = sum(w,          na.rm = TRUE),
    registered_births = sum(w * is_reg, na.rm = TRUE),
    .groups = "drop"
  ) |>
  dplyr::mutate(birth_reg_pct = registered_births / total_births * 100) |>
  dplyr::collect()

birth_reg$State <- tools::toTitleCase(state_labels[as.character(birth_reg$hv024)])

# -- 2. Death registration
hh <- dplyr::tbl(con, "household")

death_wide <- hh |>
  dplyr::mutate(w = hv005 / 1e6) |>
  dplyr::select(hv024, w, sh91_1, sh91_2, sh91_3, sh91_4, sh91_5) |>
  dplyr::collect()

death_agg <- tidyr::pivot_longer(
  death_wide,
  cols      = dplyr::starts_with("sh91_"),
  names_to  = "slot",
  values_to = "registered"
) |>
  dplyr::filter(!is.na(registered)) |>
  dplyr::group_by(hv024) |>
  dplyr::summarise(
    total_deaths      = sum(w,               na.rm = TRUE),
    registered_deaths = sum(w * registered,  na.rm = TRUE),
    .groups = "drop"
  ) |>
  dplyr::mutate(death_reg_pct = registered_deaths / total_deaths * 100)

death_agg$State <- tools::toTitleCase(state_labels[as.character(death_agg$hv024)])

# -- 3. Combine and display
result <- dplyr::inner_join(
  dplyr::select(birth_reg, State, hv024, birth_reg_pct),
  dplyr::select(death_agg, State, hv024, death_reg_pct),
  by = c("State", "hv024")
) |>
  dplyr::arrange(State) |>
  dplyr::select(State, birth_reg_pct, death_reg_pct)

cat("\n==========================================================\n")
cat("NFHS-5  Vital Registration % by State (survey-weighted)\n")
cat("==========================================================\n")
print(result, n = Inf, digits = 4)

# -- 4. 18 major states
major18 <- c(
  "Andhra Pradesh", "Assam", "Bihar", "Chhattisgarh", "Gujarat",
  "Haryana", "Jharkhand", "Karnataka", "Kerala", "Madhya Pradesh",
  "Maharashtra", "Odisha", "Punjab", "Rajasthan", "Tamil Nadu",
  "Telangana", "Uttar Pradesh", "West Bengal"
)

cat("\n==========================================================\n")
cat("18 Major States\n")
cat("==========================================================\n")
result |>
  dplyr::filter(State %in% major18) |>
  dplyr::arrange(State) |>
  print(n = Inf, digits = 4)

nfhs5_disconnect(con)
