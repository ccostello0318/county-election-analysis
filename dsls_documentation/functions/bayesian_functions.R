update_state_posterior <- function(
    M_i,
    P_i,
    P_S,
    X_i = NULL,
    w_i = NULL,
    weighted = FALSE,
    parameters = list(
      alpha = 1.4658,
      beta = 0.97128,
      gamma = 0.7921313,
      sigma = 6.2373467
    ),
    priors = list(
      mu_p = 0,
      tau_p = 5
    )
) {
  alpha <- parameters$alpha
  beta  <- parameters$beta
  gamma <- parameters$gamma
  sigma <- parameters$sigma
  
  mu_p  <- priors$mu_p
  tau_p <- priors$tau_p
  
  stopifnot(
    length(M_i) > 0,
    length(M_i) == length(P_i),
    length(P_S) == 1,
    is.numeric(M_i),
    is.numeric(P_i),
    is.finite(P_S),
    is.finite(sigma), sigma > 0,
    is.finite(tau_p), tau_p > 0
  )
  
  j <- length(M_i)
  
  # County-specific intercepts
  a_i <- alpha + P_i * beta - P_S * gamma
  
  # Add county-level predictor contributions, if provided
  if (!is.null(X_i)) {
    stopifnot(length(X_i) == j)
    a_i <- a_i + X_i
  }
  
  # Set county weights
  if (weighted) {
    if (is.null(w_i)) {
      stop("w_i must be provided when weighted = TRUE.")
    }
    
    stopifnot(
      length(w_i) == j,
      is.numeric(w_i),
      all(is.finite(w_i)),
      all(w_i > 0)
    )
    
    # Normalize weights to sum to the number of reporting counties
    # so the overall precision remains on a similar scale.
    w_i <- w_i * j / sum(w_i)
  } else {
    w_i <- rep(1, j)
  }
  
  # Posterior precision and variance
  posterior_precision <- 1 / tau_p^2 +
    gamma^2 * sum(w_i) / sigma^2
  
  posterior_variance <- 1 / posterior_precision
  
  # Posterior mean
  posterior_mean <- posterior_variance * (
    mu_p / tau_p^2 +
      gamma * sum(w_i * (M_i - a_i)) / sigma^2
  )
  
  posterior_sd <- sqrt(posterior_variance)
  
  list(
    mean = as.numeric(posterior_mean),
    variance = as.numeric(posterior_variance),
    sd = as.numeric(posterior_sd),
    lower_95 = as.numeric(posterior_mean - 1.96 * posterior_sd),
    upper_95 = as.numeric(posterior_mean + 1.96 * posterior_sd),
    n_reporting = j
  )
}

test_first_county_reporting <- function(
    county_data,
    state_name,
    year,
    office,
    parameters = list(
      alpha = 1.4658,
      beta = 0.97128,
      gamma = 0.7921313,
      sigma = 6.2373467
    ),
    priors = list(
      mu_p = 0,
      tau_p = 5
    )
) {
  
  # Filter to the selected election
  data <- county_data |>
    filter(
      state_name == .env$state_name,
      year == .env$year,
      office == .env$office,
      !is.na(.data$margin),
      !is.na(.data$previous_presidential_margin),
      !is.na(.data$previous_statewide_presidential_margin)
    )
  
  if (nrow(data) == 0) {
    stop("No matching county observations found.")
  }
  
  # Calculate one statewide reference margin
  P_S <- mean(
    data$previous_statewide_presidential_margin,
    na.rm = TRUE
  )
  
  # Treat each county independently as the first reported county
  results <- lapply(seq_len(nrow(data)), function(j) {
    
    posterior <- update_state_posterior(
      M_i = data$margin[j],
      P_i = data$previous_presidential_margin[j],
      P_S = P_S,
      parameters = parameters,
      priors = priors
    )
    
    true_margin <- data$state_margin[j]
    
    data.frame(
      county_name = data$county_name[j],
      county_margin = data$margin[j],
      true_state_margin = true_margin,
      posterior_mean = posterior$mean,
      posterior_variance = posterior$variance,
      posterior_sd = posterior$sd,
      lower_95 = posterior$lower_95,
      upper_95 = posterior$upper_95,
      contains_true_result =
        true_margin >= posterior$lower_95 &&
        true_margin <= posterior$upper_95
    )
  })
  
  bind_rows(results)
}



simulate_election_forecasts <- function(
    county_data,
    state_name,
    year,
    office,
    weighted = FALSE,
    n_simulations = 1000,
    parameters = list(
      alpha = 1.4658,
      beta = 0.97128,
      gamma = 0.7921313,
      sigma = 6.2373467
    ),
    priors = list(mu_p = 0, tau_p = 5)
) {
  # Filter data for the specified election
  data <- county_data |>
    dplyr::filter(
      .data$state_name == .env$state_name,
      .data$year == .env$year,
      toupper(.data$office) == toupper(.env$office),
      !is.na(.data$margin),
      !is.na(.data$previous_presidential_margin),
      !is.na(.data$previous_statewide_presidential_margin),
      !is.na(.data$state_margin),
      !weighted | !is.na(.data$previous_presidential_county_weight)
    )
  
  if (nrow(data) == 0) {
    stop("No matching county observations found.")
  }
  
  if (dplyr::n_distinct(data$state_margin) != 1) {
    stop("Expected exactly one distinct statewide margin.")
  }
  
  if (n_simulations < 1 || n_simulations != as.integer(n_simulations)) {
    stop("n_simulations must be a positive integer.")
  }
  
  true_margin <- unique(data$state_margin)[1]
  P_S <- mean(data$previous_statewide_presidential_margin)
  n_counties <- nrow(data)
  
  z <- qnorm(0.975)
  
  # Simulate random county reporting orders
  forecasts <- lapply(seq_len(n_simulations), function(s) {
    reporting_order <- sample(seq_len(n_counties))
    
    dplyr::bind_rows(lapply(seq_len(n_counties), function(j) {
      observed <- data[reporting_order[seq_len(j)], ]
      
      posterior <- update_state_posterior(
        M_i = observed$margin,
        P_i = observed$previous_presidential_margin,
        P_S = P_S,
        w_i = if (weighted) {
          observed$previous_presidential_county_weight
        } else {
          NULL
        },
        weighted = weighted,
        parameters = parameters,
        priors = priors
      )
      
      forecast <- posterior$mean
      error <- forecast - true_margin
      
      data.frame(
        simulation = s,
        counties_reported = j,
        fraction_reported = j / n_counties,
        forecast_margin = forecast,
        posterior_lower = posterior$lower_95,
        posterior_upper = posterior$upper_95,
        true_margin = true_margin,
        forecast_error = error,
        absolute_error = abs(error)
      )
    }))
  })
  
  forecast_results <- dplyr::bind_rows(forecasts)
  
  # Summarize forecasts across reporting orders
  forecast_summary <- forecast_results |>
    dplyr::group_by(counties_reported, fraction_reported) |>
    dplyr::summarise(
      posterior_mean = mean(forecast_margin),
      posterior_lower = mean(posterior_lower),
      posterior_upper = mean(posterior_upper),
      mean_absolute_error = mean(absolute_error),
      RMSE = sqrt(mean(forecast_error^2)),
      true_margin = dplyr::first(true_margin),
      .groups = "drop"
    )
  
  # Plot posterior mean, credible interval, and true state margin
  forecast_plot <- ggplot2::ggplot(
    forecast_summary,
    ggplot2::aes(x = counties_reported)
  ) +
    ggplot2::geom_ribbon(
      ggplot2::aes(
        ymin = posterior_lower,
        ymax = posterior_upper
      ),
      fill = "gray70",
      alpha = 0.6
    ) +
    ggplot2::geom_line(
      ggplot2::aes(y = posterior_mean),
      linewidth = 1
    ) +
    ggplot2::geom_hline(
      ggplot2::aes(yintercept = true_margin),
      linetype = "dotted",
      linewidth = 1
    ) +
    ggplot2::labs(
      title = paste(
        "State Margin Forecast:",
        state_name, year, office
      ),
      subtitle = paste(
        "Average across", n_simulations,
        "random county reporting orders",
        if (weighted) "(weighted counties)" else "(unweighted counties)"
      ),
      x = "Number of Counties Reported",
      y = "Statewide Margin (percentage points)",
      caption = paste(
        "Solid line: average posterior mean.",
        "Gray band: average 95% credible interval.",
        "Dotted line: actual final statewide margin."
      )
    ) +
    ggplot2::theme_minimal()
  
  print(forecast_plot)
  
  invisible(list(
    forecasts = forecast_results,
    summary = forecast_summary,
    forecast_plot = forecast_plot
  ))
}
