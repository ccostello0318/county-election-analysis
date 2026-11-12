
update_state_posterior <- function(
    M_i,
    P_i,
    P_S,
    D_i,
    w_i = NULL,
    weighted = FALSE,
    parameters = list(
      alpha = 0.8265446,
      beta = 0.9667728,
      gamma = 0.8137602,
      delta = 0.1564428,
      sigma = 5.9938532
    ),
    priors = list(
      mu_p = 0,
      tau_p = 5
    )
) {
  alpha <- parameters$alpha
  beta  <- parameters$beta
  gamma <- parameters$gamma
  delta <- parameters$delta
  sigma <- parameters$sigma
  
  mu_p  <- priors$mu_p
  tau_p <- priors$tau_p
  
  j <- length(M_i)
  
  stopifnot(
    j > 0,
    length(P_i) == j,
    length(D_i) == j,
    length(P_S) == 1,
    is.numeric(M_i),
    is.numeric(P_i),
    is.numeric(D_i),
    all(is.finite(M_i)),
    all(is.finite(P_i)),
    all(is.finite(D_i)),
    is.finite(P_S),
    is.finite(alpha),
    is.finite(beta),
    is.finite(gamma),
    is.finite(delta),
    is.finite(sigma), sigma > 0,
    is.finite(mu_p),
    is.finite(tau_p), tau_p > 0
  )
  
  # County-specific intercept and slope for unknown
  # statewide margin S.
  a_i <- alpha + beta * P_i +
    gamma * (-P_S) +
    delta * D_i
  
  b_i <- rep(gamma, j)
  
  # Set county weights.
  if (weighted) {
    if (is.null(w_i)) {
      stop("w_i must be provided when weighted = TRUE.")
    }
    
    stopifnot(
      is.numeric(w_i),
      length(w_i) == j,
      all(is.finite(w_i)),
      all(w_i > 0)
    )
    
    # Normalize weights to sum to the number of
    # reporting counties.
    w_i <- w_i * j / sum(w_i)
  } else {
    w_i <- rep(1, j)
  }
  
  # Posterior precision and variance.
  posterior_precision <- 1 / tau_p^2 +
    sum(w_i * b_i^2) / sigma^2
  
  posterior_variance <- 1 / posterior_precision
  
  # Posterior mean.
  posterior_mean <- posterior_variance * (
    mu_p / tau_p^2 +
      sum(w_i * b_i * (M_i - a_i)) / sigma^2
  )
  
  posterior_sd <- sqrt(posterior_variance)
  
  list(
    mean = as.numeric(posterior_mean),
    variance = as.numeric(posterior_variance),
    sd = as.numeric(posterior_sd),
    lower_95 = as.numeric(
      posterior_mean - qnorm(0.975) * posterior_sd
    ),
    upper_95 = as.numeric(
      posterior_mean + qnorm(0.975) * posterior_sd
    ),
    n_reporting = j
  )
}


simulate_election_forecasts <- function(
    county_data,
    state_name,
    year,
    office,
    weighted = FALSE,
    n_simulations = 1000,
    parameters = list(
      alpha = 0.8265446,
      beta = 0.9667728,
      gamma = 0.8137602,
      delta = 0.1564428,
      sigma = 5.9938532
    ),
    priors = list(
      mu_p = 0,
      tau_p = 5
    )
) {
  
  # Filter county observations.
  required_columns <- c(
    "margin",
    "diff",
    "total",
    "previous_presidential_margin",
    "previous_statewide_presidential_margin",
    "previous_cycle_relative_state_shift"
  )
  
  if (weighted) {
    required_columns <- c(
      required_columns,
      "previous_presidential_county_weight"
    )
  }
  
  data <- county_data |>
    dplyr::filter(
      .data$state_name == .env$state_name,
      .data$year == .env$year,
      toupper(.data$office) == toupper(.env$office)
    ) |>
    dplyr::filter(
      dplyr::if_all(
        dplyr::all_of(required_columns),
        ~ !is.na(.x) & is.finite(.x)
      )
    )
  
  if (nrow(data) == 0) {
    stop("No matching county observations found.")
  }
  
  if (dplyr::n_distinct(data$state_margin) != 1) {
    stop("Expected exactly one distinct statewide margin.")
  }
  
  if (any(data$total <= 0) ||
      any(!is.finite(data$diff))) {
    stop("County totals must be positive and vote differences finite.")
  }
  
  if (
    length(n_simulations) != 1 ||
    !is.numeric(n_simulations) ||
    !is.finite(n_simulations) ||
    n_simulations < 1 ||
    n_simulations != floor(n_simulations)
  ) {
    stop("n_simulations must be a positive integer.")
  }
  
  if (weighted &&
      any(data$previous_presidential_county_weight <= 0)) {
    stop("County weights must be positive.")
  }
  
  # Actual final statewide margin, in percentage points.
  true_margin <- unique(data$state_margin)[1]
  
  # Known final statewide total votes.
  total_final_votes <- sum(data$total)
  
  # Previous statewide presidential margin.
  P_S <- unique(data$previous_statewide_presidential_margin)
  
  if (length(P_S) != 1) {
    stop("Expected exactly one previous statewide presidential margin.")
  }
  
  n_counties <- nrow(data)
  
  forecasts <- lapply(seq_len(n_simulations), function(s) {
    
    # Randomize county reporting order.
    reporting_order <- sample(seq_len(n_counties))
    
    dplyr::bind_rows(lapply(seq_len(n_counties), function(j) {
      
      # All votes from the first j counties have reported.
      observed <- data[reporting_order[seq_len(j)], ]
      
      # County weights for posterior update.
      w_i <- if (weighted) {
        observed$previous_presidential_county_weight
      } else {
        NULL
      }
      
      # Update statewide margin posterior.
      posterior <- update_state_posterior(
        M_i = observed$margin,
        P_i = observed$previous_presidential_margin,
        P_S = P_S,
        D_i = observed$previous_cycle_relative_state_shift,
        w_i = w_i,
        weighted = weighted,
        parameters = parameters,
        priors = priors
      )
      
      original_forecast <- posterior$mean
      original_lower <- posterior$lower_95
      original_upper <- posterior$upper_95
      
      # Cumulative votes and R-D vote difference.
      counted_votes <- sum(observed$total)
      counted_diff <- sum(observed$diff)
      
      remaining_votes <- total_final_votes - counted_votes
      
      # Feasible final statewide margin bounds,
      # in percentage points.
      lower_bound <- 100 *
        (counted_diff - remaining_votes) / total_final_votes
      
      upper_bound <- 100 *
        (counted_diff + remaining_votes) / total_final_votes
      
      # Adjust posterior to feasible statewide margins.
      if (remaining_votes == 0) {
        
        # Exact final result.
        adjusted_forecast_margin <-
          100 * counted_diff / total_final_votes
        
        adjusted_lower <- adjusted_forecast_margin
        adjusted_upper <- adjusted_forecast_margin
        
      } else {
        
        a <- (lower_bound - posterior$mean) / posterior$sd
        b <- (upper_bound - posterior$mean) / posterior$sd
        
        prob_in_bounds <- pnorm(b) - pnorm(a)
        
        if (prob_in_bounds < 1e-12) {
          
          # Numerical fallback.
          adjusted_forecast_margin <- min(
            max(posterior$mean, lower_bound),
            upper_bound
          )
          
          adjusted_lower <- lower_bound
          adjusted_upper <- upper_bound
          
        } else {
          
          # Mean of the truncated normal posterior.
          adjusted_forecast_margin <- posterior$mean +
            posterior$sd *
            (dnorm(a) - dnorm(b)) / prob_in_bounds
          
          # Central 95% credible interval.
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
        adjusted_forecast_margin = adjusted_forecast_margin,
        adjusted_lower = adjusted_lower,
        adjusted_upper = adjusted_upper,
        true_margin = true_margin,
        forecast_error = original_forecast - true_margin,
        adjusted_error = adjusted_forecast_margin - true_margin,
        absolute_error = abs(original_forecast - true_margin),
        adjusted_absolute_error = abs(
          adjusted_forecast_margin - true_margin
        )
      )
    }))
  })
  
  forecast_results <- dplyr::bind_rows(forecasts)
  
  # Summarize across reporting-order simulations.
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
  
  # Plot forecasts.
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
      ggplot2::aes(
        y = original_forecast,
        color = "Original"
      ),
      linewidth = 0.8,
      linetype = "dashed"
    ) +
    ggplot2::geom_line(
      ggplot2::aes(
        y = adjusted_forecast,
        color = "Constrained"
      ),
      linewidth = 1,
      alpha = 0.5
    ) +
    ggplot2::geom_line(
      ggplot2::aes(
        y = true_margin,
        color = "Actual"
      ),
      linewidth = 0.8
    ) +
    ggplot2::labs(
      title = "Statewide Election Forecast as Counties Report",
      subtitle = paste(state_name, year, office),
      x = "Fraction of statewide votes reported",
      y = "Republican minus Democratic margin (percentage points)",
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

truncate_election_posterior <- function(
    posterior_mean,
    posterior_variance,
    percent_remaining,
    current_total,
    current_dem,
    current_rep
) {
  
  # Convert percentage remaining to a proportion
  p_remaining <- percent_remaining / 100
  
  # Validate inputs
  if (
    p_remaining < 0 ||
    p_remaining >= 1 ||
    current_total <= 0 ||
    current_dem < 0 ||
    current_rep < 0 ||
    current_dem + current_rep > current_total ||
    posterior_variance <= 0
  ) {
    stop("Invalid inputs.")
  }
  
  # Estimate remaining votes
  remaining_votes <- current_total *
    p_remaining / (1 - p_remaining)
  
  # Estimate final total votes
  final_total <- current_total + remaining_votes
  
  # Calculate possible statewide margin bounds
  lower_bound <- 100 * (
    current_rep - current_dem - remaining_votes
  ) / final_total
  
  upper_bound <- 100 * (
    current_rep - current_dem + remaining_votes
  ) / final_total
  
  # Convert variance to standard deviation
  posterior_sd <- sqrt(posterior_variance)
  
  # Calculate truncated normal moments
  a <- (lower_bound - posterior_mean) / posterior_sd
  b <- (upper_bound - posterior_mean) / posterior_sd
  
  Z <- pnorm(b) - pnorm(a)
  
  # Handle numerical edge cases
  if (!is.finite(Z) || Z < 1e-12) {
    stop("Posterior has negligible probability within feasible bounds.")
  }
  
  phi_a <- dnorm(a)
  phi_b <- dnorm(b)
  
  # Truncated posterior mean
  truncated_mean <- posterior_mean +
    posterior_sd * (phi_a - phi_b) / Z
  
  # Truncated posterior variance
  truncated_variance <- posterior_variance * (
    1 +
      (a * phi_a - b * phi_b) / Z -
      ((phi_a - phi_b) / Z)^2
  )
  
  list(
    mean = truncated_mean,
    variance = truncated_variance,
    sd = sqrt(truncated_variance),
    lower_bound = lower_bound,
    upper_bound = upper_bound,
    remaining_votes = remaining_votes,
    final_total = final_total
  )
}


map_single_county_posteriors <- function(
    county_data,
    county_map,
    weighted = FALSE,
    parameters = list(
      alpha = 0.8265446,
      beta = 0.9667728,
      gamma = 0.8137602,
      delta = 0.1564428,
      sigma = 5.9938532
    ),
    priors = list(
      mu_p = 0,
      tau_p = 5
    )
) {
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(sf)
  
  # Ensure only one statewide previous margin is used.
  state_margins <- unique(
    na.omit(county_data$previous_statewide_presidential_margin)
  )
  
  if (length(state_margins) != 1) {
    stop("Expected exactly one previous statewide margin.")
  }
  
  P_S <- state_margins[[1]]
  
  # Calculate the posterior using each county individually.
  posterior_results <- county_data |>
    rowwise() |>
    mutate(
      posterior = list(
        update_state_posterior(
          M_i = margin,
          P_i = previous_presidential_margin,
          P_S = P_S,
          D_i = previous_cycle_relative_state_shift,
          w_i = previous_presidential_county_weight,
          weighted = weighted,
          parameters = parameters,
          priors = priors
        )
      )
    ) |>
    ungroup() |>
    unnest_wider(posterior)
  
  # Join results to county geometries.
  map_data <- county_map |>
    left_join(
      posterior_results,
      by = c("state_name", "county_name")
    )
  
  # Posterior mean map.
  mean_map <- ggplot(map_data) +
    geom_sf(
      aes(fill = mean),
      color = "white",
      linewidth = 0.3
    ) +
    scale_fill_gradient2(
      low = "blue",
      mid = "white",
      high = "red",
      midpoint = 0,
      name = "Posterior mean"
    ) +
    labs(
      title = "Posterior Mean from One Reporting County",
      subtitle = "Each county is evaluated independently",
      x = NULL,
      y = NULL
    ) +
    theme_void()
  
  # Posterior standard deviation map.
  sd_map <- ggplot(map_data) +
    geom_sf(
      aes(fill = sd),
      color = "white",
      linewidth = 0.3
    ) +
    scale_fill_viridis_c(
      option = "C",
      name = "Posterior SD"
    ) +
    labs(
      title = "Posterior Standard Deviation from One Reporting County",
      subtitle = "Smaller values indicate greater posterior precision",
      x = NULL,
      y = NULL
    ) +
    theme_void()
  
  list(
    results = posterior_results,
    mean_map = mean_map,
    sd_map = sd_map
  )
}

