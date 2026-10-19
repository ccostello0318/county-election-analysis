train_model <- function(formula, data) {
  lmodel <- lm(formula, data = data)
  
  summary(lmodel)
  
  res <- residuals(lmodel)
  fit <- fitted(lmodel)
  
  plot(res ~ fit)
  
  qqnorm(res)
  qqline(res)
  
  return(list(
    model = lmodel,
    mean_res = mean(res),
    sd_res = sd(res),
    skew_res = e1071::skewness(res)
  ))  
}

validate_model <- function(model, transform = "none", response_is_change = FALSE) {
  
  # Create testing data
  test_data <- combine_results(
    data_list,
    transform = transform,
    years = 2024
  ) |>
    filter(
      !(state_name %in% c(
        "Alaska",
        "District of Columbia",
        "Connecticut",
        "Hawaii"
      ))
    )
  
  # Check missing data
  missing_data <- test_data |>
    summarise(
      n = n(),
      missing_margin = sum(is.na(margin)),
      missing_state_margin = sum(is.na(state_margin)),
      missing_population = sum(is.na(population)),
      missing_race = sum(
        is.na(race_black) |
          is.na(race_hispanic) |
          is.na(race_asian) |
          is.na(race_american_indian) |
          is.na(race_pacific_islander) |
          is.na(race_mixed)
      ),
      missing_age = sum(
        is.na(age_18_29) |
          is.na(age_30_64) |
          is.na(age_65_plus)
      ),
      missing_sex = sum(is.na(sex_female)),
      missing_education = sum(
        is.na(edu_high_school) |
          is.na(edu_some_college) |
          is.na(edu_bachelors_plus)
      )
    )
  
  
  # Predict county margins
  test_data$predicted_margin <- predict(
    model,
    newdata = test_data,
    type = "response"
  )
  
  if (response_is_change == TRUE) {
    test_data$predicted_margin <- test_data$predicted_margin + test_data$previous_presidential_margin
  }
  
  # Calculate errors
  test_data <- test_data |>
    mutate(
      error = margin - predicted_margin,
      abs_error = abs(error),
      squared_error = error^2
    )
  
  # Calculate performance metrics
  metrics <- c(
    MAE = mean(test_data$abs_error, na.rm = TRUE),
    RMSE = sqrt(mean(test_data$squared_error, na.rm = TRUE)),
    Correlation = cor(
      test_data$margin,
      test_data$predicted_margin,
      use = "complete.obs"
    )
  )
  
  # Store prediction results
  predictions <- test_data |>
    select(
      state_name,
      county_name,
      office,
      year,
      margin,
      state_margin,
      predicted_margin,
      error,
      abs_error
    ) |>
    arrange(desc(abs_error))
  
  # Return results
  list(
    model = model,
    missing_data = missing_data,
    predictions = predictions,
    test_data = test_data,
    metrics = metrics
  )
}
