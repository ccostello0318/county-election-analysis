library(tidyverse)

prepare_county_2026_predictors <- function(filepath = "data_list_file_cache.rds") {
  data_list <- readRDS(filepath)
  
  presidential_data <- combine_results(
    data_list,
    years = c(2020, 2024),
    offices =
      "US PRESIDENT"
  )
  
  # Extract county and statewide margins for each presidential election.
  pres_2020 <- presidential_data |>
    filter(year == 2020) |>
    transmute(
      fips,
      margin_2020 = margin,
      state_margin_2020 = state_margin
    )
  
  pres_2024 <- presidential_data |>
    filter(year == 2024) |>
    group_by(state_name) |>
    mutate(
      previous_presidential_county_weight =
        total / sum(total, na.rm = TRUE)
    ) |>
    ungroup() |>
    transmute(
      state_name,
      county_name,
      fips,
      population,
      median_household_income,
      log_10_median_household_income,
      land_sq_mi,
      density_per_sq_mi,
      majority_65_plus,
      majority_white,
      majority_black,
      majority_hispanic,
      majority_american_indian,
      plurality_white,
      majority_college,
      county_type,
      margin_2024 = margin,
      state_margin_2024 = state_margin,
      previous_presidential_county_weight
    ) |>
    distinct(fips, .keep_all = TRUE)
  
  
  # Calculate each county's swing relative to its state's swing.
  # This is the untransformed D_i predictor. The logit transformation
  # applies only to the observed county-swing response in the Bayesian
  # posterior function; these predictor values stay in percentage points.
  county_swing <- pres_2024 |>
    select(fips, margin_2024, state_margin_2024) |>
    inner_join(
      pres_2020,
      by = "fips"
    ) |>
    mutate(
      county_swing = margin_2024 - margin_2020,
      state_swing = state_margin_2024 - state_margin_2020,
      previous_cycle_relative_state_shift =
        county_swing - state_swing
    ) |>
    select(
      fips,
      previous_cycle_relative_state_shift
    )
  
  # Prepare the 2026 county-level predictor dataset.
  county_2026_predictors <- pres_2024 |>
    transmute(
      state_name,
      county_name,
      fips,
      population,
      median_household_income,
      log_10_median_household_income,
      land_sq_mi,
      density_per_sq_mi,
      majority_65_plus,
      majority_white,
      majority_black,
      majority_hispanic,
      majority_american_indian,
      plurality_white,
      majority_college,
      county_type,
      previous_presidential_margin = margin_2024,
      previous_statewide_presidential_margin = state_margin_2024,
      previous_presidential_county_weight
    ) |>
    left_join(county_swing, by = "fips") |>
    mutate(
      year = 2026,
      current_county_margin = NA_real_,
      county_estimated_reported_pct = NA_real_
    )
  
  return(county_2026_predictors)
}
