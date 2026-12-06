library(car)

train_model <- function(formula, data, weights = FALSE) {
  if (weights) {
    lmodel <- lm(formula, data = data, weights = previous_presidential_county_weight)
  } else {
    lmodel <- lm(formula, data = data)
  }
  
  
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

validate_model <- function(model, transform = "none", response_is_change = FALSE, logit = FALSE) {
  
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
  
  
  # Predict county margins
  test_data$predicted_margin <- predict(
    model,
    newdata = test_data,
    type = "response"
  )
  
  if (logit == TRUE) {
    test_data$predicted_margin <- plogis(test_data$predicted_margin) * 400 - 200
  }
  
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
    predictions = predictions,
    test_data = test_data,
    metrics = metrics
  )
}
