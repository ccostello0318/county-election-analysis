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
    county_data, state_name, year, office,
    weighted = FALSE, n_simulations = 1000,
    parameters = list(
      alpha = 1.4658,
      beta = 0.97128,
      gamma = 0.7921313,
      sigma = 6.2373467
    ),
    priors = list(mu_p = 0, tau_p = 5)
) {
  data <- county_data |>
    dplyr::filter(
      .data$state_name == .env$state_name,
      .data$year == .env$year,
      toupper(.data$office) == toupper(.env$office),
      !is.na(.data$margin),
      !is.na(.data$diff),
      !is.na(.data$total),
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
  
  if (any(data$total < 0) || any(data$total == 0)) {
    stop("County total votes must be positive.")
  }
  
  if (n_simulations < 1 ||
      n_simulations != as.integer(n_simulations)) {
    stop("n_simulations must be a positive integer.")
  }
  
  # Actual final statewide margin
  true_margin <- unique(data$state_margin)[1]
  
  # Assume the final statewide total is known
  total_final_votes <- sum(data$total)
  
  # Previous statewide presidential margin
  P_S <- mean(data$previous_statewide_presidential_margin)
  
  n_counties <- nrow(data)
  z <- qnorm(0.975)
  
  forecasts <- lapply(seq_len(n_simulations), function(s) {
    
    # Random order in which counties report
    reporting_order <- sample(seq_len(n_counties))
    
    dplyr::bind_rows(lapply(seq_len(n_counties), function(j) {
      
      # All votes from the first j counties have reported
      observed <- data[reporting_order[seq_len(j)], ]
      
      # Update the Bayesian posterior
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
      
      # Original unconstrained forecast
      original_forecast <- posterior$mean
      original_lower <- posterior$lower_95
      original_upper <- posterior$upper_95
      
      # ------------------------------
      # Calculate feasible margin bounds
      # ------------------------------
      
      # Cumulative statewide votes from fully reported counties
      counted_votes <- sum(observed$total)
      counted_diff <- sum(observed$diff)
      
      # Remaining votes are assumed to be known
      remaining_votes <- total_final_votes - counted_votes
      
      # Feasible range for final R-D margin
      lower_bound <- 100 * (counted_diff - remaining_votes) / total_final_votes
      
      upper_bound <- 100 * (counted_diff + remaining_votes) / total_final_votes
      
      # ------------------------------
      # Truncate the posterior
      # ------------------------------
      
      # If all counties have reported, the final result is known
      if (remaining_votes == 0) {
        
        adjusted_forecast_margin <- 100 * counted_diff / total_final_votes
        adjusted_lower <- adjusted_forecast_margin
        adjusted_upper <- adjusted_forecast_margin
        
      } else {
        
        
        a <- (lower_bound - posterior$mean) / posterior$sd
        b <- (upper_bound - posterior$mean) / posterior$sd
        
        prob_in_bounds <- pnorm(b) - pnorm(a)
        
        if (prob_in_bounds < 1e-12) {
          
          # Numerical fallback when posterior probability inside
          # the feasible interval is effectively zero
          adjusted_forecast <- min(
            max(posterior$mean, lower_bound),
            upper_bound
          )
          
          adjusted_lower <- lower_bound
          adjusted_upper <- upper_bound
          
        } else {
          
          # Mean of the truncated normal posterior
          adjusted_forecast <- posterior$mean +
            posterior$sd *
            (dnorm(a) - dnorm(b)) / prob_in_bounds
          
          # Central 95% credible interval of truncated posterior
          adjusted_lower <- qnorm(
            pnorm(a) + 0.025 * prob_in_bounds,
            mean = posterior$mean,
            sd = posterior$sd
          )
          
          adjusted_upper <- qnorm(
            pnorm(a) + 0.975 * prob_in_bounds,
            mean = posterior$mean,
            sd = posterior$sd
          )
        }
      }
      
      data.frame(
        simulation = s,
        counties_reported = j,
        fraction_counties_reported = j / n_counties,
        fraction_votes_reported = counted_votes / total_final_votes,
        
        counted_votes = counted_votes,
        remaining_votes = remaining_votes,
        counted_diff = counted_diff,
        
        lower_bound = lower_bound,
        upper_bound = upper_bound,
        
        forecast_margin = original_forecast,
        posterior_lower = original_lower,
        posterior_upper = original_upper,
        
        adjusted_forecast_margin = adjusted_forecast,
        adjusted_lower = adjusted_lower,
        adjusted_upper = adjusted_upper,
        
        true_margin = true_margin,
        
        forecast_error = original_forecast - true_margin,
        adjusted_error = adjusted_forecast - true_margin,
        
        absolute_error = abs(original_forecast - true_margin),
        adjusted_absolute_error = abs(adjusted_forecast - true_margin)
      )
    }))
  })
  
  forecast_results <- dplyr::bind_rows(forecasts)
  
  # Summarize across simulated reporting orders
  forecast_summary <- forecast_results |>
    dplyr::group_by(
      counties_reported,
      fraction_counties_reported,
      fraction_votes_reported
    ) |>
    dplyr::summarise(
      original_forecast = mean(forecast_margin),
      original_lower = mean(posterior_lower),
      original_upper = mean(posterior_upper),
      
      adjusted_forecast = mean(adjusted_forecast_margin),
      adjusted_lower = mean(adjusted_lower),
      adjusted_upper = mean(adjusted_upper),
      
      original_MAE = mean(absolute_error),
      adjusted_MAE = mean(adjusted_absolute_error),
      
      original_RMSE = sqrt(mean(forecast_error^2)),
      adjusted_RMSE = sqrt(mean(adjusted_error^2)),
      
      true_margin = dplyr::first(true_margin),
      lower_bound = mean(lower_bound),
      upper_bound = mean(upper_bound),
      
      .groups = "drop"
    )
  
  # Plot original and constrained forecasts
  forecast_plot <- ggplot2::ggplot(
    forecast_summary,
    ggplot2::aes(x = fraction_votes_reported)
  ) +
    ggplot2::geom_ribbon(
      ggplot2::aes(
        ymin = adjusted_lower,
        ymax = adjusted_upper
      ),
      alpha = 0.2
    ) +
    ggplot2::geom_line(
      ggplot2::aes(y = original_forecast, color = "Original"),
      linewidth = 0.8,
      linetype = "dashed"
    ) +
    ggplot2::geom_line(
      ggplot2::aes(y = adjusted_forecast, color = "Constrained"),
      linewidth = 1
    ) +
    ggplot2::geom_line(
      ggplot2::aes(y = true_margin, color = "Actual"),
      linewidth = 0.8
    ) +
    ggplot2::labs(
      title = "Statewide Election Forecast as Counties Report",
      subtitle = paste(state_name, year, office),
      x = "Fraction of statewide votes reported",
      y = "Republican minus Democratic margin",
      color = "Forecast"
    ) +
    ggplot2::theme_minimal()
  
  print(forecast_plot)
  
  invisible(list(
    forecasts = forecast_results,
    summary = forecast_summary,
    forecast_plot = forecast_plot
  ))
}

