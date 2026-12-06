library(tidyverse)
library(urbnmapr)
library(patchwork)
library(car)

# County/State swing is measured in percentage points.
transform_swing <- function(swing) {
  if (
    !is.numeric(swing) ||
    any(!is.finite(swing)) ||
    any(swing <= -200 | swing >= 200)
  ) {
    stop("Swing must contain finite values strictly between -200 and 200.")
  }
  
  qlogis((swing + 200) / 400)
}

# This function only exists as a proxy to avoid issues after renaming.
transform_county_swing <- function(county_swing) {
  result <- transform_swing(county_swing)
  
  return(result)
}

inv_transform_swing <- function(transformed_swing) {
  if (
    !is.numeric(transformed_swing) ||
    any(!is.finite(transformed_swing))
  ) {
    stop("Transformed swing must contain finite values.")
  }
  
  400 * plogis(transformed_swing) - 200
}

# Coefficients must be re-estimated using the transformed response.
validate_model_parameters <- function(parameters) {
  required <- c("alpha", "beta", "gamma", "sigma")
  if (is.null(parameters) || !is.list(parameters) || !all(required %in% names(parameters))) {
    stop("Supply re-estimated alpha, beta, gamma, and sigma from the logit-transformed response model.")
  }
  values <- unlist(parameters[required], use.names = FALSE)
  if (
    !is.numeric(values) ||
    length(values) != length(required) ||
    any(!is.finite(values)) ||
    length(parameters$sigma) != 1 ||
    parameters$sigma <= 0
  ) {
    stop("Model parameters must be finite scalars, and sigma must be positive.")
  }
  parameters[required]
}

update_state_posterior <- function(
    county_margin,
    previous_presidential_margin,
    previous_statewide_presidential_margin,
    previous_cycle_relative_state_shift,
    county_weight = NULL,
    weighted = FALSE,
    parameters = NULL,
    priors = list(
      mu_p = 0,
      tau_p = 5
    )
) {
  parameters <- validate_model_parameters(parameters)
  
  alpha <- parameters$alpha
  beta <- parameters$beta
  gamma <- parameters$gamma
  sigma <- parameters$sigma
  
  mu_p <- priors$mu_p
  tau_p <- priors$tau_p
  
  n <- length(county_margin)
  
  stopifnot(
    n > 0,
    is.numeric(county_margin),
    is.numeric(previous_presidential_margin),
    is.numeric(previous_cycle_relative_state_shift),
    length(previous_presidential_margin) == n,
    length(previous_cycle_relative_state_shift) == n,
    length(previous_statewide_presidential_margin) == 1,
    all(is.finite(county_margin)),
    all(is.finite(previous_presidential_margin)),
    all(is.finite(previous_cycle_relative_state_shift)),
    is.finite(previous_statewide_presidential_margin),
    is.finite(alpha),
    is.finite(beta),
    is.finite(gamma),
    is.finite(sigma), sigma > 0,
    is.finite(mu_p),
    is.finite(tau_p), tau_p > 0
  )
  
  previous_state_margin <- previous_statewide_presidential_margin
  
  # County swing is the response.
  county_swing <- county_margin - previous_presidential_margin
  county_response <- transform_county_swing(county_swing)
  
  # County-specific predictor excluding the unknown statewide swing.
  county_intercept <- alpha +
    gamma * previous_cycle_relative_state_shift
  
  # Preserve the original statewide-relative county weights.
  if (weighted) {
    if (is.null(county_weight)) {
      stop("county_weight must be provided when weighted = TRUE.")
    }
    
    stopifnot(
      is.numeric(county_weight),
      length(county_weight) == n,
      all(is.finite(county_weight)),
      all(county_weight > 0)
    )
  } else {
    county_weight <- rep(1, n)
  }
  
  # Posterior for statewide swing.
  posterior_precision <- 1 / tau_p^2 +
    beta^2 * sum(county_weight) / sigma^2
  
  posterior_variance <- 1 / posterior_precision
  
  posterior_swing_mean <- posterior_variance * (
    mu_p / tau_p^2 +
      beta * sum(
        county_weight * (county_response - county_intercept)
      ) / sigma^2
  )
  
  posterior_sd <- sqrt(posterior_variance)
  
  # Convert posterior from statewide swing to statewide margin.
  posterior_mean <- posterior_swing_mean + previous_state_margin
  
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
    n_reporting = n
  )
}

update_state_posterior_t <- function(
    county_margin,
    previous_presidential_margin,
    previous_statewide_presidential_margin,
    previous_cycle_relative_state_shift,
    county_weight = NULL,
    weighted = FALSE,
    parameters = NULL,
    priors = list(
      mu_p = 0,
      tau_p = 5
    ),
    degrees_freedom = 6,
    grid_size = 5001
) {
  parameters <- validate_model_parameters(parameters)
  
  alpha <- parameters$alpha
  beta <- parameters$beta
  gamma <- parameters$gamma
  sigma <- parameters$sigma
  
  mu_p <- priors$mu_p
  tau_p <- priors$tau_p
  
  n <- length(county_margin)
  
  stopifnot(
    n > 0,
    is.numeric(county_margin),
    is.numeric(previous_presidential_margin),
    is.numeric(previous_cycle_relative_state_shift),
    length(previous_presidential_margin) == n,
    length(previous_cycle_relative_state_shift) == n,
    length(previous_statewide_presidential_margin) == 1,
    all(is.finite(county_margin)),
    all(is.finite(previous_presidential_margin)),
    all(is.finite(previous_cycle_relative_state_shift)),
    is.finite(previous_statewide_presidential_margin),
    is.finite(alpha),
    is.finite(beta),
    is.finite(gamma),
    is.finite(sigma), sigma > 0,
    is.finite(mu_p),
    is.finite(tau_p), tau_p > 0,
    is.numeric(degrees_freedom),
    length(degrees_freedom) == 1,
    is.finite(degrees_freedom),
    degrees_freedom > 0,
    is.numeric(grid_size),
    length(grid_size) == 1,
    is.finite(grid_size),
    grid_size >= 1001,
    grid_size == floor(grid_size)
  )
  
  previous_state_margin <- previous_statewide_presidential_margin
  
  county_swing <- county_margin - previous_presidential_margin
  county_response <- transform_county_swing(county_swing)
  
  county_intercept <- alpha +
    gamma * previous_cycle_relative_state_shift
  
  if (weighted) {
    if (is.null(county_weight)) {
      stop("county_weight must be provided when weighted = TRUE.")
    }
    
    stopifnot(
      is.numeric(county_weight),
      length(county_weight) == n,
      all(is.finite(county_weight)),
      all(county_weight > 0)
    )
  } else {
    county_weight <- rep(1, n)
  }
  
  county_scale <- sigma / sqrt(county_weight)
  
  # Construct a grid for statewide swing.
  if (abs(beta) > 1e-10) {
    county_implied_swing <- (
      county_response - county_intercept
    ) / beta
    
    grid_lower <- min(
      mu_p - 10 * tau_p,
      min(county_implied_swing) -
        10 * max(county_scale) / abs(beta)
    )
    
    grid_upper <- max(
      mu_p + 10 * tau_p,
      max(county_implied_swing) +
        10 * max(county_scale) / abs(beta)
    )
  } else {
    grid_lower <- mu_p - 10 * tau_p
    grid_upper <- mu_p + 10 * tau_p
  }
  
  swing_grid <- seq(
    grid_lower,
    grid_upper,
    length.out = grid_size
  )
  
  # Vectorized likelihood calculation.
  expected_swing <- outer(
    swing_grid,
    rep(beta, n)
  )
  
  expected_swing <- sweep(
    expected_swing,
    2,
    county_intercept,
    FUN = "+"
  )
  
  residual_matrix <- sweep(
    expected_swing,
    2,
    county_response,
    FUN = function(expected, observed) observed - expected
  )
  
  residual_matrix <- sweep(
    residual_matrix,
    2,
    county_scale,
    FUN = "/"
  )
  
  log_likelihood <- rowSums(
    matrix(
      dt(
        as.vector(residual_matrix),
        df = degrees_freedom,
        log = TRUE
      ),
      nrow = length(swing_grid)
    )
  ) - sum(log(county_scale))
  
  log_posterior <- log_likelihood +
    dnorm(
      swing_grid,
      mean = mu_p,
      sd = tau_p,
      log = TRUE
    )
  
  if (!all(is.finite(log_posterior))) {
    stop("The log posterior contains non-finite values.")
  }
  
  posterior_density <- exp(
    log_posterior - max(log_posterior)
  )
  
  posterior_density <- posterior_density /
    sum(posterior_density)
  
  posterior_swing_mean <- sum(
    swing_grid * posterior_density
  )
  
  posterior_variance <- sum(
    (swing_grid - posterior_swing_mean)^2 *
      posterior_density
  )
  
  posterior_sd <- sqrt(posterior_variance)
  
  cumulative <- cumsum(posterior_density)
  
  quantiles <- approx(
    x = cumulative,
    y = swing_grid,
    xout = c(0.025, 0.975),
    ties = "ordered"
  )$y
  
  # Convert the posterior and grid to statewide margins.
  posterior_mean <- posterior_swing_mean +
    previous_state_margin
  
  state_margin_grid <- swing_grid +
    previous_state_margin
  
  list(
    mean = as.numeric(posterior_mean),
    variance = as.numeric(posterior_variance),
    sd = as.numeric(posterior_sd),
    lower_95 = as.numeric(
      quantiles[1] + previous_state_margin
    ),
    upper_95 = as.numeric(
      quantiles[2] + previous_state_margin
    ),
    n_reporting = n,
    grid = data.frame(
      state_margin = state_margin_grid,
      posterior = posterior_density
    )
  )
}


truncate_posterior_to_bounds <- function(
    posterior,
    lower_bound,
    upper_bound
) {
  if (
    length(lower_bound) != 1 ||
    length(upper_bound) != 1 ||
    !is.finite(lower_bound) ||
    !is.finite(upper_bound) ||
    lower_bound > upper_bound
  ) {
    stop("The statewide margin bounds are invalid.")
  }
  
  if (lower_bound == upper_bound) {
    return(list(
      mean = lower_bound,
      variance = 0,
      sd = 0,
      lower_95 = lower_bound,
      upper_95 = upper_bound
    ))
  }
  
  if (
    !is.finite(posterior$mean) ||
    !is.finite(posterior$variance) ||
    posterior$variance < 0
  ) {
    stop("The posterior contains invalid moments.")
  }
  
  if (posterior$variance == 0) {
    if (
      posterior$mean < lower_bound ||
      posterior$mean > upper_bound
    ) {
      stop("The point-mass posterior lies outside the feasible interval.")
    }
    
    return(list(
      mean = posterior$mean,
      variance = 0,
      sd = 0,
      lower_95 = posterior$mean,
      upper_95 = posterior$mean
    ))
  }
  
  # Student's t posterior: numerical integration.
  if (!is.null(posterior$grid)) {
    posterior_grid <- posterior$grid
    
    if (
      !all(c("state_margin", "posterior") %in%
           names(posterior_grid)) ||
      nrow(posterior_grid) < 2
    ) {
      stop("The t posterior grid is invalid.")
    }
    
    integration_lower <- max(
      lower_bound,
      min(posterior_grid$state_margin)
    )
    
    integration_upper <- min(
      upper_bound,
      max(posterior_grid$state_margin)
    )
    
    if (integration_lower >= integration_upper) {
      stop(
        "The feasible interval does not overlap the t posterior grid. ",
        "Expand the posterior grid."
      )
    }
    
    interior_grid <- posterior_grid$state_margin[
      posterior_grid$state_margin > integration_lower &
        posterior_grid$state_margin < integration_upper
    ]
    
    integration_grid <- c(
      integration_lower,
      interior_grid,
      integration_upper
    )
    
    integration_density <- approx(
      x = posterior_grid$state_margin,
      y = posterior_grid$posterior,
      xout = integration_grid
    )$y
    
    x0 <- integration_grid[-length(integration_grid)]
    x1 <- integration_grid[-1]
    y0 <- integration_density[-length(integration_density)]
    y1 <- integration_density[-1]
    
    interval_widths <- x1 - x0
    
    interval_masses <- interval_widths * (y0 + y1) / 2
    
    total_probability <- sum(interval_masses)
    
    if (
      !is.finite(total_probability) ||
      total_probability <= 0
    ) {
      stop("The feasible interval has negligible t posterior probability.")
    }
    
    first_moment <- sum(
      interval_widths *
        (x0 * y0 + x1 * y1) / 2
    ) / total_probability
    
    second_moment <- sum(
      interval_widths *
        (x0^2 * y0 + x1^2 * y1) / 2
    ) / total_probability
    
    posterior_mean <- first_moment
    
    posterior_variance <- max(
      0,
      second_moment - posterior_mean^2
    )
    
    cumulative_mass <- c(
      0,
      cumsum(interval_masses)
    ) / total_probability
    
    posterior_quantiles <- approx(
      x = cumulative_mass,
      y = integration_grid,
      xout = c(0.025, 0.975),
      ties = "ordered"
    )$y
    
    return(list(
      mean = as.numeric(posterior_mean),
      variance = as.numeric(posterior_variance),
      sd = as.numeric(sqrt(posterior_variance)),
      lower_95 = as.numeric(posterior_quantiles[1]),
      upper_95 = as.numeric(posterior_quantiles[2])
    ))
  }
  
  # Normal posterior: exact truncated-normal calculations.
  posterior_sd <- sqrt(posterior$variance)
  
  a <- (lower_bound - posterior$mean) / posterior_sd
  b <- (upper_bound - posterior$mean) / posterior_sd
  
  probability_in_bounds <- pnorm(b) - pnorm(a)
  
  if (
    !is.finite(probability_in_bounds) ||
    probability_in_bounds < 1e-12
  ) {
    stop("The feasible interval has negligible normal posterior probability.")
  }
  
  density_a <- dnorm(a)
  density_b <- dnorm(b)
  
  density_difference <- (
    density_a - density_b
  ) / probability_in_bounds
  
  truncated_mean <- posterior$mean +
    posterior_sd * density_difference
  
  truncated_variance <- posterior$variance * (
    1 +
      (a * density_a - b * density_b) /
      probability_in_bounds -
      density_difference^2
  )
  
  truncated_variance <- max(0, truncated_variance)
  
  truncated_lower <- qnorm(
    pnorm(a) + 0.025 * probability_in_bounds,
    mean = posterior$mean,
    sd = posterior_sd
  )
  
  truncated_upper <- qnorm(
    pnorm(a) + 0.975 * probability_in_bounds,
    mean = posterior$mean,
    sd = posterior_sd
  )
  
  list(
    mean = as.numeric(truncated_mean),
    variance = as.numeric(truncated_variance),
    sd = as.numeric(sqrt(truncated_variance)),
    lower_95 = as.numeric(truncated_lower),
    upper_95 = as.numeric(truncated_upper)
  )
}



update_state_posterior <- function(
    county_margin,
    previous_presidential_margin,
    previous_statewide_presidential_margin,
    previous_cycle_relative_state_shift,
    county_weight = NULL,
    weighted = FALSE,
    parameters = NULL,
    priors = list(
      mu_p = 0,
      tau_p = 5
    )
) {
  parameters <- validate_model_parameters(parameters)
  
  alpha <- parameters$alpha
  beta <- parameters$beta
  gamma <- parameters$gamma
  sigma <- parameters$sigma
  
  mu_p <- priors$mu_p
  tau_p <- priors$tau_p
  
  n <- length(county_margin)
  
  stopifnot(
    n > 0,
    is.numeric(county_margin),
    is.numeric(previous_presidential_margin),
    is.numeric(previous_cycle_relative_state_shift),
    length(previous_presidential_margin) == n,
    length(previous_cycle_relative_state_shift) == n,
    length(previous_statewide_presidential_margin) == 1,
    all(is.finite(county_margin)),
    all(is.finite(previous_presidential_margin)),
    all(is.finite(previous_cycle_relative_state_shift)),
    is.finite(previous_statewide_presidential_margin),
    is.finite(alpha),
    is.finite(beta),
    is.finite(gamma),
    is.finite(sigma), sigma > 0,
    is.finite(mu_p),
    is.finite(tau_p), tau_p > 0
  )
  
  previous_state_margin <- previous_statewide_presidential_margin
  
  county_swing <- county_margin - previous_presidential_margin
  county_response <- transform_county_swing(county_swing)
  
  county_intercept <- alpha +
    gamma * previous_cycle_relative_state_shift
  
  if (weighted) {
    if (is.null(county_weight)) {
      stop("county_weight must be provided when weighted = TRUE.")
    }
    
    stopifnot(
      is.numeric(county_weight),
      length(county_weight) == n,
      all(is.finite(county_weight)),
      all(county_weight > 0)
    )
  } else {
    county_weight <- rep(1, n)
  }
  
  posterior_precision <- 1 / tau_p^2 +
    beta^2 * sum(county_weight) / sigma^2
  
  posterior_variance <- 1 / posterior_precision
  
  posterior_swing_mean <- posterior_variance * (
    mu_p / tau_p^2 +
      beta * sum(
        county_weight * (county_response - county_intercept)
      ) / sigma^2
  )
  
  posterior_sd <- sqrt(posterior_variance)
  
  posterior_mean <- posterior_swing_mean + previous_state_margin
  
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
    n_reporting = n
  )
}

update_state_posterior_t <- function(
    county_margin,
    previous_presidential_margin,
    previous_statewide_presidential_margin,
    previous_cycle_relative_state_shift,
    county_weight = NULL,
    weighted = FALSE,
    parameters = NULL,
    priors = list(
      mu_p = 0,
      tau_p = 5
    ),
    degrees_freedom = 6,
    grid_size = 5001
) {
  parameters <- validate_model_parameters(parameters)
  
  alpha <- parameters$alpha
  beta <- parameters$beta
  gamma <- parameters$gamma
  sigma <- parameters$sigma
  
  mu_p <- priors$mu_p
  tau_p <- priors$tau_p
  
  n <- length(county_margin)
  
  stopifnot(
    n > 0,
    is.numeric(county_margin),
    is.numeric(previous_presidential_margin),
    is.numeric(previous_cycle_relative_state_shift),
    length(previous_presidential_margin) == n,
    length(previous_cycle_relative_state_shift) == n,
    length(previous_statewide_presidential_margin) == 1,
    all(is.finite(county_margin)),
    all(is.finite(previous_presidential_margin)),
    all(is.finite(previous_cycle_relative_state_shift)),
    is.finite(previous_statewide_presidential_margin),
    is.finite(alpha),
    is.finite(beta),
    is.finite(gamma),
    is.finite(sigma), sigma > 0,
    is.finite(mu_p),
    is.finite(tau_p), tau_p > 0,
    is.numeric(degrees_freedom),
    length(degrees_freedom) == 1,
    is.finite(degrees_freedom),
    degrees_freedom > 0,
    is.numeric(grid_size),
    length(grid_size) == 1,
    is.finite(grid_size),
    grid_size >= 1001,
    grid_size == floor(grid_size)
  )
  
  previous_state_margin <- previous_statewide_presidential_margin
  
  county_swing <- county_margin - previous_presidential_margin
  county_response <- transform_county_swing(county_swing)
  
  county_intercept <- alpha +
    gamma * previous_cycle_relative_state_shift
  
  if (weighted) {
    if (is.null(county_weight)) {
      stop("county_weight must be provided when weighted = TRUE.")
    }
    
    stopifnot(
      is.numeric(county_weight),
      length(county_weight) == n,
      all(is.finite(county_weight)),
      all(county_weight > 0)
    )
  } else {
    county_weight <- rep(1, n)
  }
  
  county_scale <- sigma / sqrt(county_weight)
  
  if (abs(beta) > 1e-10) {
    county_implied_swing <- (
      county_response - county_intercept
    ) / beta
    
    grid_lower <- min(
      mu_p - 10 * tau_p,
      min(county_implied_swing) -
        10 * max(county_scale) / abs(beta)
    )
    
    grid_upper <- max(
      mu_p + 10 * tau_p,
      max(county_implied_swing) +
        10 * max(county_scale) / abs(beta)
    )
  } else {
    grid_lower <- mu_p - 10 * tau_p
    grid_upper <- mu_p + 10 * tau_p
  }
  
  swing_grid <- seq(
    grid_lower,
    grid_upper,
    length.out = grid_size
  )
  
  expected_swing <- outer(
    swing_grid,
    rep(beta, n)
  )
  
  expected_swing <- sweep(
    expected_swing,
    2,
    county_intercept,
    FUN = "+"
  )
  
  residual_matrix <- sweep(
    expected_swing,
    2,
    county_response,
    FUN = function(expected, observed) observed - expected
  )
  
  residual_matrix <- sweep(
    residual_matrix,
    2,
    county_scale,
    FUN = "/"
  )
  
  log_likelihood <- rowSums(
    matrix(
      dt(
        as.vector(residual_matrix),
        df = degrees_freedom,
        log = TRUE
      ),
      nrow = length(swing_grid)
    )
  ) - sum(log(county_scale))
  
  log_posterior <- log_likelihood +
    dnorm(
      swing_grid,
      mean = mu_p,
      sd = tau_p,
      log = TRUE
    )
  
  if (!all(is.finite(log_posterior))) {
    stop("The log posterior contains non-finite values.")
  }
  
  posterior_density <- exp(
    log_posterior - max(log_posterior)
  )
  
  posterior_density <- posterior_density /
    sum(posterior_density)
  
  posterior_swing_mean <- sum(
    swing_grid * posterior_density
  )
  
  posterior_variance <- sum(
    (swing_grid - posterior_swing_mean)^2 *
      posterior_density
  )
  
  posterior_sd <- sqrt(posterior_variance)
  
  cumulative <- cumsum(posterior_density)
  
  quantiles <- approx(
    x = cumulative,
    y = swing_grid,
    xout = c(0.025, 0.975),
    ties = "ordered"
  )$y
  
  posterior_mean <- posterior_swing_mean +
    previous_state_margin
  
  state_margin_grid <- swing_grid +
    previous_state_margin
  
  list(
    mean = as.numeric(posterior_mean),
    variance = as.numeric(posterior_variance),
    sd = as.numeric(posterior_sd),
    lower_95 = as.numeric(
      quantiles[1] + previous_state_margin
    ),
    upper_95 = as.numeric(
      quantiles[2] + previous_state_margin
    ),
    n_reporting = n,
    grid = data.frame(
      state_margin = state_margin_grid,
      posterior = posterior_density
    )
  )
}

truncate_posterior_to_bounds <- function(
    posterior,
    lower_bound,
    upper_bound
) {
  if (
    length(lower_bound) != 1 ||
    length(upper_bound) != 1 ||
    !is.finite(lower_bound) ||
    !is.finite(upper_bound) ||
    lower_bound > upper_bound
  ) {
    stop("The statewide margin bounds are invalid.")
  }
  
  if (lower_bound == upper_bound) {
    return(list(
      mean = lower_bound,
      variance = 0,
      sd = 0,
      lower_95 = lower_bound,
      upper_95 = upper_bound
    ))
  }
  
  if (
    !is.finite(posterior$mean) ||
    !is.finite(posterior$variance) ||
    posterior$variance < 0
  ) {
    stop("The posterior contains invalid moments.")
  }
  
  if (posterior$variance == 0) {
    if (
      posterior$mean < lower_bound ||
      posterior$mean > upper_bound
    ) {
      stop("The point-mass posterior lies outside the feasible interval.")
    }
    
    return(list(
      mean = posterior$mean,
      variance = 0,
      sd = 0,
      lower_95 = posterior$mean,
      upper_95 = posterior$mean
    ))
  }
  
  if (!is.null(posterior$grid)) {
    posterior_grid <- posterior$grid
    
    if (
      !all(c("state_margin", "posterior") %in%
           names(posterior_grid)) ||
      nrow(posterior_grid) < 2
    ) {
      stop("The t posterior grid is invalid.")
    }
    
    integration_lower <- max(
      lower_bound,
      min(posterior_grid$state_margin)
    )
    
    integration_upper <- min(
      upper_bound,
      max(posterior_grid$state_margin)
    )
    
    if (integration_lower >= integration_upper) {
      stop(
        "The feasible interval does not overlap the t posterior grid. ",
        "Expand the posterior grid."
      )
    }
    
    interior_grid <- posterior_grid$state_margin[
      posterior_grid$state_margin > integration_lower &
        posterior_grid$state_margin < integration_upper
    ]
    
    integration_grid <- c(
      integration_lower,
      interior_grid,
      integration_upper
    )
    
    integration_density <- approx(
      x = posterior_grid$state_margin,
      y = posterior_grid$posterior,
      xout = integration_grid
    )$y
    
    x0 <- integration_grid[-length(integration_grid)]
    x1 <- integration_grid[-1]
    y0 <- integration_density[-length(integration_density)]
    y1 <- integration_density[-1]
    
    interval_widths <- x1 - x0
    
    interval_masses <- interval_widths * (y0 + y1) / 2
    
    total_probability <- sum(interval_masses)
    
    if (
      !is.finite(total_probability) ||
      total_probability <= 0
    ) {
      stop("The feasible interval has negligible t posterior probability.")
    }
    
    first_moment <- sum(
      interval_widths *
        (x0 * y0 + x1 * y1) / 2
    ) / total_probability
    
    second_moment <- sum(
      interval_widths *
        (x0^2 * y0 + x1^2 * y1) / 2
    ) / total_probability
    
    posterior_mean <- first_moment
    
    posterior_variance <- max(
      0,
      second_moment - posterior_mean^2
    )
    
    cumulative_mass <- c(
      0,
      cumsum(interval_masses)
    ) / total_probability
    
    posterior_quantiles <- approx(
      x = cumulative_mass,
      y = integration_grid,
      xout = c(0.025, 0.975),
      ties = "ordered"
    )$y
    
    return(list(
      mean = as.numeric(posterior_mean),
      variance = as.numeric(posterior_variance),
      sd = as.numeric(sqrt(posterior_variance)),
      lower_95 = as.numeric(posterior_quantiles[1]),
      upper_95 = as.numeric(posterior_quantiles[2])
    ))
  }
  
  posterior_sd <- sqrt(posterior$variance)
  
  a <- (lower_bound - posterior$mean) / posterior_sd
  b <- (upper_bound - posterior$mean) / posterior_sd
  
  probability_in_bounds <- pnorm(b) - pnorm(a)
  
  if (
    !is.finite(probability_in_bounds) ||
    probability_in_bounds < 1e-12
  ) {
    stop("The feasible interval has negligible normal posterior probability.")
  }
  
  density_a <- dnorm(a)
  density_b <- dnorm(b)
  
  density_difference <- (
    density_a - density_b
  ) / probability_in_bounds
  
  truncated_mean <- posterior$mean +
    posterior_sd * density_difference
  
  truncated_variance <- posterior$variance * (
    1 +
      (a * density_a - b * density_b) /
      probability_in_bounds -
      density_difference^2
  )
  
  truncated_variance <- max(0, truncated_variance)
  
  truncated_lower <- qnorm(
    pnorm(a) + 0.025 * probability_in_bounds,
    mean = posterior$mean,
    sd = posterior_sd
  )
  
  truncated_upper <- qnorm(
    pnorm(a) + 0.975 * probability_in_bounds,
    mean = posterior$mean,
    sd = posterior_sd
  )
  
  list(
    mean = as.numeric(truncated_mean),
    variance = as.numeric(truncated_variance),
    sd = as.numeric(sqrt(truncated_variance)),
    lower_95 = as.numeric(truncated_lower),
    upper_95 = as.numeric(truncated_upper)
  )
}

simulate_election_forecasts <- function(
    county_data,
    state_name,
    year,
    office,
    weighted = FALSE,
    n_simulations = 1000,
    parameters = NULL,
    priors = list(
      mu_p = 0,
      tau_p = 5
    ),
    t_distr = FALSE,
    degrees_freedom = 6,
    grid_size = 2001
) {
  parameters <- validate_model_parameters(parameters)
  
  
  required <- c(
    "state_name",
    "county_name",
    "year",
    "office",
    "margin",
    "diff",
    "total",
    "state_margin",
    "previous_presidential_margin",
    "previous_statewide_presidential_margin",
    "previous_cycle_relative_state_shift"
  )
  
  if (weighted) {
    required <- c(
      required,
      "previous_presidential_county_weight"
    )
  }
  
  missing_columns <- setdiff(required, names(county_data))
  
  if (length(missing_columns) > 0) {
    stop(
      "Missing columns: ",
      paste(missing_columns, collapse = ", ")
    )
  }
  
  data <- county_data |>
    mutate(
      state_name = trimws(as.character(state_name)),
      office = toupper(trimws(as.character(office))),
      year = as.integer(as.character(year))
    ) |>
    filter(
      .data$state_name == .env$state_name,
      .data$year == .env$year,
      .data$office == toupper(trimws(.env$office))
    )
  
  if (nrow(data) == 0) {
    stop(
      "No matching election observations found. Check state_name, year, and office."
    )
  }
  
  numeric_required <- c(
    "year",
    "margin",
    "diff",
    "total",
    "state_margin",
    "previous_presidential_margin",
    "previous_statewide_presidential_margin",
    "previous_cycle_relative_state_shift"
  )
  
  if (weighted) {
    numeric_required <- c(
      numeric_required,
      "previous_presidential_county_weight"
    )
  }
  
  if (
    any(!vapply(data[numeric_required], is.numeric, logical(1)))
  ) {
    stop("Required numeric columns must be numeric.")
  }
  
  data <- data |>
    filter(
      if_all(
        all_of(numeric_required),
        ~ !is.na(.x) & is.finite(.x)
      )
    )
  
  if (nrow(data) == 0) {
    stop("No complete county observations remain after removing missing or non-finite numeric values.")
  }
  
  if (anyDuplicated(data$county_name)) {
    stop("Expected exactly one observation per county.")
  }
  
  if (n_distinct(data$state_margin) != 1) {
    stop("Expected exactly one distinct statewide margin.")
  }
  
  if (
    n_distinct(data$previous_statewide_presidential_margin) != 1
  ) {
    stop("Expected exactly one previous statewide presidential margin.")
  }
  
  if (any(data$total <= 0)) {
    stop("County vote totals must be positive.")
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
  
  if (
    length(t_distr) != 1 ||
    !is.logical(t_distr) ||
    is.na(t_distr)
  ) {
    stop("t_distr must be TRUE or FALSE.")
  }
  
  if (
    weighted &&
    any(data$previous_presidential_county_weight <= 0)
  ) {
    stop("County weights must be positive.")
  }
  
  if (
    !is.numeric(data$diff) ||
    !is.numeric(data$total) ||
    any(!is.finite(data$diff)) ||
    any(!is.finite(data$total))
  ) {
    stop("County vote differences and totals must be finite numeric values.")
  }
  
  true_margin <- data$state_margin[[1]]
  
  previous_state_margin <-
    data$previous_statewide_presidential_margin[[1]]
  
  total_votes <- sum(data$total)
  n <- nrow(data)
  
  alpha <- parameters$alpha
  beta <- parameters$beta
  gamma <- parameters$gamma
  sigma <- parameters$sigma
  
  mu_p <- priors$mu_p
  tau_p <- priors$tau_p
  
  if (
    !all(is.finite(c(alpha, beta, gamma, sigma))) ||
    sigma <= 0 ||
    !all(is.finite(c(mu_p, tau_p))) ||
    tau_p <= 0
  ) {
    stop("Invalid model parameters or prior values.")
  }
  
  county_swing <- data$margin -
    data$previous_presidential_margin
  
  county_response <- transform_county_swing(county_swing)
  
  county_intercept <- alpha +
    gamma * data$previous_cycle_relative_state_shift
  
  county_residual <- county_response - county_intercept
  
  base_weights <- if (weighted) {
    data$previous_presidential_county_weight
  } else {
    rep(1, n)
  }
  
  one_simulation <- function(simulation_number) {
    order <- sample.int(n)
    
    residual <- county_residual[order]
    weights <- base_weights[order]
    votes <- data$total[order]
    vote_differences <- data$diff[order]
    
    counted_votes <- cumsum(votes)
    counted_diff <- cumsum(vote_differences)
    
    remaining_votes <- total_votes - counted_votes
    
    lower_bound <- 100 * (
      counted_diff - remaining_votes
    ) / total_votes
    
    upper_bound <- 100 * (
      counted_diff + remaining_votes
    ) / total_votes
    
    if (!t_distr) {
      k <- seq_len(n)
      
      cumulative_weight <- cumsum(weights)
      
      weighted_residual_sum <- cumsum(
        weights * residual
      )
      
      posterior_variance <- 1 / (
        1 / tau_p^2 +
          beta^2 * cumulative_weight / sigma^2
      )
      
      posterior_swing_mean <- posterior_variance * (
        mu_p / tau_p^2 +
          beta * weighted_residual_sum / sigma^2
      )
      
      posterior_sd <- sqrt(posterior_variance)
      
      posterior_mean <- posterior_swing_mean +
        previous_state_margin
      
      original_lower <- posterior_mean -
        qnorm(0.975) * posterior_sd
      
      original_upper <- posterior_mean +
        qnorm(0.975) * posterior_sd
      
      a <- (lower_bound - posterior_mean) / posterior_sd
      b <- (upper_bound - posterior_mean) / posterior_sd
      
      probability <- pnorm(b) - pnorm(a)
      
      if (any(!is.finite(probability) | probability < 1e-12)) {
        stop(
          "The feasible interval has negligible normal posterior probability."
        )
      }
      
      density_a <- dnorm(a)
      density_b <- dnorm(b)
      
      ratio <- (density_a - density_b) / probability
      
      adjusted_mean <- posterior_mean +
        posterior_sd * ratio
      
      adjusted_variance <- posterior_variance * (
        1 +
          (a * density_a - b * density_b) / probability -
          ratio^2
      )
      
      adjusted_variance <- pmax(0, adjusted_variance)
      
      adjusted_lower <- qnorm(
        pnorm(a) + 0.025 * probability,
        mean = posterior_mean,
        sd = posterior_sd
      )
      
      adjusted_upper <- qnorm(
        pnorm(a) + 0.975 * probability,
        mean = posterior_mean,
        sd = posterior_sd
      )
      
      # At 100% reporting, the statewide margin is known exactly.
      final_margin <- 100 * counted_diff[n] / total_votes
      
      posterior_mean[n] <- final_margin
      original_lower[n] <- final_margin
      original_upper[n] <- final_margin
      
      adjusted_mean[n] <- final_margin
      adjusted_lower[n] <- final_margin
      adjusted_upper[n] <- final_margin
      
    } else {
      posterior_mean <- numeric(n)
      original_lower <- numeric(n)
      original_upper <- numeric(n)
      adjusted_mean <- numeric(n)
      adjusted_lower <- numeric(n)
      adjusted_upper <- numeric(n)
      
      for (k in seq_len(n)) {
        observed_indices <- order[seq_len(k)]
        
        observed_weights <- if (weighted) {
          data$previous_presidential_county_weight[
            observed_indices
          ]
        } else {
          NULL
        }
        
        posterior <- update_state_posterior_t(
          county_margin = data$margin[observed_indices],
          previous_presidential_margin =
            data$previous_presidential_margin[observed_indices],
          previous_statewide_presidential_margin =
            previous_state_margin,
          previous_cycle_relative_state_shift =
            data$previous_cycle_relative_state_shift[
              observed_indices
            ],
          county_weight = observed_weights,
          weighted = weighted,
          parameters = parameters,
          priors = priors,
          degrees_freedom = degrees_freedom,
          grid_size = grid_size
        )
        
        posterior_mean[k] <- posterior$mean
        original_lower[k] <- posterior$lower_95
        original_upper[k] <- posterior$upper_95
        
        if (k == n) {
          adjusted_mean[k] <- 100 * counted_diff[k] / total_votes
          adjusted_lower[k] <- adjusted_mean[k]
          adjusted_upper[k] <- adjusted_mean[k]
        } else {
          adjusted <- truncate_posterior_to_bounds(
            posterior = posterior,
            lower_bound = lower_bound[k],
            upper_bound = upper_bound[k]
          )
          
          adjusted_mean[k] <- adjusted$mean
          adjusted_lower[k] <- adjusted$lower_95
          adjusted_upper[k] <- adjusted$upper_95
        }
      }
    }
    
    data.frame(
      simulation = simulation_number,
      counties_reported = seq_len(n),
      fraction_counties_reported = seq_len(n) / n,
      fraction_votes_reported = counted_votes / total_votes,
      counted_votes = counted_votes,
      remaining_votes = remaining_votes,
      counted_diff = counted_diff,
      lower_bound = lower_bound,
      upper_bound = upper_bound,
      forecast_margin = posterior_mean,
      posterior_lower = original_lower,
      posterior_upper = original_upper,
      adjusted_forecast_margin = adjusted_mean,
      adjusted_lower = adjusted_lower,
      adjusted_upper = adjusted_upper,
      true_margin = true_margin,
      forecast_error = posterior_mean - true_margin,
      adjusted_error = adjusted_mean - true_margin,
      absolute_error = abs(posterior_mean - true_margin),
      adjusted_absolute_error = abs(adjusted_mean - true_margin)
    )
  }
  
  forecast_results <- bind_rows(
    lapply(seq_len(n_simulations), one_simulation)
  )
  
  forecast_summary <- forecast_results |>
    group_by(
      counties_reported,
      fraction_counties_reported,
      fraction_votes_reported
    ) |>
    summarise(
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
      true_margin = first(true_margin),
      lower_bound = mean(lower_bound),
      upper_bound = mean(upper_bound),
      .groups = "drop"
    )
  
  forecast_plot <- ggplot(
    forecast_summary,
    aes(x = fraction_votes_reported)
  ) +
    geom_ribbon(
      aes(ymin = adjusted_lower, ymax = adjusted_upper),
      alpha = 0.2
    ) +
    geom_line(
      aes(y = original_forecast, color = "Original"),
      linewidth = 0.8,
      linetype = "dashed"
    ) +
    geom_line(
      aes(y = adjusted_forecast, color = "Constrained"),
      linewidth = 1,
      alpha = 0.5
    ) +
    geom_line(
      aes(y = true_margin, color = "Actual"),
      linewidth = 0.8
    ) +
    labs(
      title = "Statewide Election Forecast as Counties Report",
      subtitle = paste(state_name, year, office),
      x = "Fraction of statewide votes reported",
      y = "Republican minus Democratic margin (percentage points)",
      color = "Forecast"
    ) +
    theme_minimal()
  
  print(forecast_plot)
  
  invisible(list(
    forecasts = forecast_results,
    summary = forecast_summary,
    forecast_plot = forecast_plot
  ))
}

map_single_county_posteriors <- function(
    county_data,
    state_name,
    year,
    office,
    weighted = FALSE,
    parameters = NULL,
    priors = list(
      mu_p = 0,
      tau_p = 5
    ),
    t_distr = FALSE,
    degrees_freedom = 6,
    grid_size = 2001,
    make_plots = TRUE
) {
  parameters <- validate_model_parameters(parameters)
  
  
  required_columns <- c(
    "state_name",
    "county_name",
    "year",
    "office",
    "margin",
    "state_margin",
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
  
  missing_columns <- setdiff(
    required_columns,
    names(county_data)
  )
  
  if (length(missing_columns) > 0) {
    stop(
      "Missing columns: ",
      paste(missing_columns, collapse = ", ")
    )
  }
  
  data <- county_data |>
    filter(
      .data$state_name == .env$state_name,
      .data$year == .env$year,
      toupper(.data$office) == toupper(.env$office)
    )
  
  if (nrow(data) == 0) {
    stop("No matching county observations found.")
  }
  
  numeric_columns <- c(
    "margin",
    "state_margin",
    "previous_presidential_margin",
    "previous_statewide_presidential_margin",
    "previous_cycle_relative_state_shift"
  )
  
  if (weighted) {
    numeric_columns <- c(
      numeric_columns,
      "previous_presidential_county_weight"
    )
  }
  
  if (
    any(!vapply(data[numeric_columns], is.numeric, logical(1))) ||
    any(!is.finite(as.matrix(data[numeric_columns])))
  ) {
    stop("Required numeric columns must contain finite values.")
  }
  
  if (anyDuplicated(data$county_name)) {
    stop("Expected exactly one observation per county.")
  }
  
  if (n_distinct(data$state_margin) != 1) {
    stop("Expected exactly one distinct statewide margin.")
  }
  
  if (
    n_distinct(data$previous_statewide_presidential_margin) != 1
  ) {
    stop("Expected exactly one previous statewide presidential margin.")
  }
  
  if (
    length(t_distr) != 1 ||
    !is.logical(t_distr) ||
    is.na(t_distr)
  ) {
    stop("t_distr must be TRUE or FALSE.")
  }
  
  if (
    length(make_plots) != 1 ||
    !is.logical(make_plots) ||
    is.na(make_plots)
  ) {
    stop("make_plots must be TRUE or FALSE.")
  }
  
  if (
    weighted &&
    any(data$previous_presidential_county_weight <= 0)
  ) {
    stop("County weights must be positive.")
  }
  
  true_margin <- data$state_margin[[1]]
  
  county_weights <- if (weighted) {
    data$previous_presidential_county_weight
  } else {
    rep(1, nrow(data))
  }
  
  posterior_results <- lapply(
    seq_len(nrow(data)),
    function(i) {
      observed_weight <- if (weighted) {
        county_weights[i]
      } else {
        NULL
      }
      
      posterior_arguments <- list(
        county_margin = data$margin[i],
        previous_presidential_margin =
          data$previous_presidential_margin[i],
        previous_statewide_presidential_margin =
          data$previous_statewide_presidential_margin[i],
        previous_cycle_relative_state_shift =
          data$previous_cycle_relative_state_shift[i],
        county_weight = observed_weight,
        weighted = weighted,
        parameters = parameters,
        priors = priors
      )
      
      posterior <- if (t_distr) {
        update_state_posterior_t(
          county_margin = posterior_arguments$county_margin,
          previous_presidential_margin =
            posterior_arguments$previous_presidential_margin,
          previous_statewide_presidential_margin =
            posterior_arguments$previous_statewide_presidential_margin,
          previous_cycle_relative_state_shift =
            posterior_arguments$previous_cycle_relative_state_shift,
          county_weight = posterior_arguments$county_weight,
          weighted = posterior_arguments$weighted,
          parameters = posterior_arguments$parameters,
          priors = posterior_arguments$priors,
          degrees_freedom = degrees_freedom,
          grid_size = grid_size
        )
      } else {
        update_state_posterior(
          county_margin = posterior_arguments$county_margin,
          previous_presidential_margin =
            posterior_arguments$previous_presidential_margin,
          previous_statewide_presidential_margin =
            posterior_arguments$previous_statewide_presidential_margin,
          previous_cycle_relative_state_shift =
            posterior_arguments$previous_cycle_relative_state_shift,
          county_weight = posterior_arguments$county_weight,
          weighted = posterior_arguments$weighted,
          parameters = posterior_arguments$parameters,
          priors = posterior_arguments$priors
        )
      }
      
      data.frame(
        mean = posterior$mean,
        variance = posterior$variance,
        sd = posterior$sd,
        lower_95 = posterior$lower_95,
        upper_95 = posterior$upper_95
      )
    }
  )
  
  posterior_results <- bind_cols(
    data,
    bind_rows(posterior_results)
  ) |>
    mutate(
      county_weight = .env$county_weights,
      error = mean - .env$true_margin,
      absolute_error = abs(error),
      squared_error = error^2
    )
  
  forecast_metrics <- posterior_results |>
    summarise(
      n_counties = n(),
      true_margin = first(state_margin),
      mean_absolute_error = mean(absolute_error),
      root_mean_squared_error = sqrt(mean(squared_error)),
      minimum_error = error[which.min(absolute_error)],
      maximum_error = error[which.max(absolute_error)],
      absolute_median_error = median(absolute_error),
      win_accuracy = mean(
        sign(mean) == sign(state_margin)
      ) * 100
    )
  
  print(forecast_metrics)
  
  if (!make_plots) {
    return(invisible(list(
      results = posterior_results,
      metrics = forecast_metrics
    )))
  }
  
  county_map <- get_urbn_map(
    map = "counties",
    sf = TRUE
  )
  
  map_data <- county_map |>
    left_join(
      posterior_results,
      by = c("state_name", "county_name")
    ) |>
    filter(.data$state_name == .env$state_name)
  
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
      title = "Posterior Mean",
      subtitle = "Estimated statewide margin from each county",
      x = NULL,
      y = NULL
    ) +
    theme_void() +
    theme(
      plot.title = element_text(
        size = 12,
        margin = margin(b = 6)
      ),
      plot.subtitle = element_text(
        size = 9,
        margin = margin(b = 8),
        lineheight = 1.1
      )
    )
  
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
      title = "Posterior Standard Deviation",
      subtitle = "Smaller values indicate greater precision",
      x = NULL,
      y = NULL
    ) +
    theme_void() +
    theme(
      plot.title = element_text(
        size = 12,
        margin = margin(b = 6)
      ),
      plot.subtitle = element_text(
        size = 9,
        margin = margin(b = 8),
        lineheight = 1.1
      )
    )
  
  error_map <- ggplot(map_data) +
    geom_sf(
      aes(fill = absolute_error),
      color = "white",
      linewidth = 0.3
    ) +
    scale_fill_viridis_c(
      option = "C",
      name = "Absolute error"
    ) +
    labs(
      title = "Absolute Forecast Error",
      subtitle = "Distance between posterior mean and actual result",
      x = NULL,
      y = NULL
    ) +
    theme_void() +
    theme(
      plot.title = element_text(
        size = 12,
        margin = margin(b = 6)
      ),
      plot.subtitle = element_text(
        size = 9,
        margin = margin(b = 8),
        lineheight = 1.1
      )
    )
  
  weight_map <- ggplot(map_data) +
    geom_sf(
      aes(fill = county_weight),
      color = "white",
      linewidth = 0.3
    ) +
    scale_fill_viridis_c(
      option = "C",
      name = "County weight"
    ) +
    labs(
      title = "County Weight",
      subtitle = if (weighted) {
        "Previous presidential vote share within the state"
      } else {
        "Equal weight assigned to every county"
      },
      x = NULL,
      y = NULL
    ) +
    theme_void() +
    theme(
      plot.title = element_text(
        size = 12,
        margin = margin(b = 6)
      ),
      plot.subtitle = element_text(
        size = 9,
        margin = margin(b = 8),
        lineheight = 1.1
      )
    )
  
  combined_map <- (
    (mean_map | sd_map) /
      (error_map | weight_map)
  ) +
    plot_annotation(
      title = paste(
        state_name,
        year,
        office,
        "- County Posterior Analysis"
      ),
      subtitle = paste(
        if (t_distr) "Student's t model" else "Normal model",
        "| MAE:",
        round(forecast_metrics$mean_absolute_error, 3),
        "| RMSE:",
        round(forecast_metrics$root_mean_squared_error, 3)
      )
    )
  
  print(combined_map)
  
  invisible(list(
    results = posterior_results,
    metrics = forecast_metrics,
    map_data = map_data,
    mean_map = mean_map,
    sd_map = sd_map,
    error_map = error_map,
    weight_map = weight_map,
    combined_map = combined_map
  ))
}

evaluate_election_posteriors <- function(
    county_data,
    start_year,
    end_year,
    weighted = TRUE,
    parameters = NULL,
    priors = list(
      mu_p = 0,
      tau_p = 5
    ),
    t_distr = TRUE,
    degrees_freedom = 10,
    grid_size = 2001
) {
  parameters <- validate_model_parameters(parameters)
  
  
  data <- county_data |>
    filter(
      .data$year >= .env$start_year,
      .data$year <= .env$end_year
    )
  
  elections <- data |>
    distinct(state_name, office, year) |>
    arrange(year, office, state_name)
  
  evaluation_results <- vector("list", nrow(elections))
  
  for (i in seq_len(nrow(elections))) {
    current_state <- elections$state_name[i]
    current_office <- elections$office[i]
    current_year <- elections$year[i]
    
    cat(
      "\nElection", i, "of", nrow(elections),
      "|", current_state,
      "|", current_office,
      "|", current_year, "\n"
    )
    
    election_data <- data |>
      filter(
        .data$state_name == .env$current_state,
        .data$office == .env$current_office,
        .data$year == .env$current_year
      )
    
    result <- tryCatch(
      map_single_county_posteriors(
        county_data = election_data,
        state_name = current_state,
        year = current_year,
        office = current_office,
        weighted = weighted,
        parameters = parameters,
        priors = priors,
        t_distr = t_distr,
        degrees_freedom = degrees_freedom,
        grid_size = grid_size,
        make_plots = FALSE
      ),
      error = function(e) {
        message("Failed: ", conditionMessage(e))
        NULL
      }
    )
    
    if (!is.null(result)) {
      evaluation_results[[i]] <- result$metrics |>
        mutate(
          state_name = current_state,
          office = current_office,
          year = current_year
        ) |>
        select(
          state_name,
          office,
          year,
          n_counties,
          true_margin,
          absolute_median_error,
          mean_absolute_error,
          root_mean_squared_error,
          minimum_error,
          maximum_error,
          win_accuracy
        )
    }
  }
  
  bind_rows(evaluation_results) |>
    arrange(year, office, state_name)
}

evaluate_combined_election_posteriors <- function(
    county_data,
    start_year,
    end_year,
    weighted = TRUE,
    parameters = NULL,
    priors = list(
      mu_p = 0,
      tau_p = 5
    ),
    t_distr = TRUE,
    degrees_freedom = 10,
    grid_size = 2001
) {
  parameters <- validate_model_parameters(parameters)
  
  
  data <- county_data |>
    filter(
      .data$year >= .env$start_year,
      .data$year <= .env$end_year
    )
  
  elections <- data |>
    distinct(state_name, office, year) |>
    arrange(year, office, state_name)
  
  evaluation_results <- vector("list", nrow(elections))
  
  for (i in seq_len(nrow(elections))) {
    current_state <- elections$state_name[i]
    current_office <- elections$office[i]
    current_year <- elections$year[i]
    
    cat(
      "\nElection", i, "of", nrow(elections),
      "|", current_state,
      "|", current_office,
      "|", current_year, "\n"
    )
    
    election_data <- data |>
      filter(
        .data$state_name == .env$current_state,
        .data$office == .env$current_office,
        .data$year == .env$current_year
      )
    
    result <- tryCatch({
      
      required_columns <- c(
        "margin",
        "state_margin",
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
      
      missing_columns <- setdiff(
        required_columns,
        names(election_data)
      )
      
      if (length(missing_columns) > 0) {
        stop(
          "Missing columns: ",
          paste(missing_columns, collapse = ", ")
        )
      }
      
      if (
        any(!complete.cases(election_data[, required_columns]))
      ) {
        stop("Missing values in required county predictors.")
      }
      
      if (
        any(!vapply(
          election_data[required_columns],
          is.numeric,
          logical(1)
        )) ||
        any(!is.finite(as.matrix(election_data[required_columns])))
      ) {
        stop("Required predictors must be finite numeric values.")
      }
      
      true_margin <- unique(election_data$state_margin)
      
      if (length(true_margin) != 1) {
        stop("Expected exactly one actual statewide margin.")
      }
      
      previous_state_margin <- unique(
        election_data$previous_statewide_presidential_margin
      )
      
      if (length(previous_state_margin) != 1) {
        stop("Expected exactly one previous statewide presidential margin.")
      }
      
      if (weighted) {
        county_weights <-
          election_data$previous_presidential_county_weight
        
        if (any(county_weights <= 0)) {
          stop("County weights must be positive.")
        }
      } else {
        county_weights <- NULL
      }
      
      final_posterior <- if (t_distr) {
        update_state_posterior_t(
          county_margin = election_data$margin,
          previous_presidential_margin =
            election_data$previous_presidential_margin,
          previous_statewide_presidential_margin =
            previous_state_margin,
          previous_cycle_relative_state_shift =
            election_data$previous_cycle_relative_state_shift,
          county_weight = county_weights,
          weighted = weighted,
          parameters = parameters,
          priors = priors,
          degrees_freedom = degrees_freedom,
          grid_size = grid_size
        )
      } else {
        update_state_posterior(
          county_margin = election_data$margin,
          previous_presidential_margin =
            election_data$previous_presidential_margin,
          previous_statewide_presidential_margin =
            previous_state_margin,
          previous_cycle_relative_state_shift =
            election_data$previous_cycle_relative_state_shift,
          county_weight = county_weights,
          weighted = weighted,
          parameters = parameters,
          priors = priors
        )
      }
      
      forecast_error <- final_posterior$mean - true_margin
      
      win_correct <- sign(final_posterior$mean) ==
        sign(true_margin)
      
      tibble(
        state_name = current_state,
        office = current_office,
        year = current_year,
        n_counties = nrow(election_data),
        true_margin = true_margin,
        posterior_mean = final_posterior$mean,
        posterior_sd = final_posterior$sd,
        lower_95 = final_posterior$lower_95,
        upper_95 = final_posterior$upper_95,
        forecast_error = forecast_error,
        absolute_error = abs(forecast_error),
        squared_error = forecast_error^2,
        win_correct = win_correct,
        win_accuracy = as.numeric(win_correct) * 100
      )
      
    }, error = function(e) {
      message(
        "Failed: ",
        current_state, " | ",
        current_office, " | ",
        current_year, ": ",
        conditionMessage(e)
      )
      
      NULL
    })
    
    evaluation_results[[i]] <- result
  }
  
  bind_rows(evaluation_results) |>
    arrange(year, office, state_name)
}



map_single_county_posteriors <- function(
    county_data,
    state_name,
    year,
    office,
    weighted = FALSE,
    parameters = NULL,
    priors = list(
      mu_p = 0,
      tau_p = 5
    ),
    t_distr = FALSE,
    degrees_freedom = 6,
    grid_size = 2001,
    make_plots = TRUE
) {
  parameters <- validate_model_parameters(parameters)
  
  
  required_columns <- c(
    "state_name",
    "county_name",
    "year",
    "office",
    "margin",
    "state_margin",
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
  
  missing_columns <- setdiff(
    required_columns,
    names(county_data)
  )
  
  if (length(missing_columns) > 0) {
    stop(
      "Missing columns: ",
      paste(missing_columns, collapse = ", ")
    )
  }
  
  data <- county_data |>
    filter(
      .data$state_name == .env$state_name,
      .data$year == .env$year,
      toupper(.data$office) == toupper(.env$office)
    )
  
  if (nrow(data) == 0) {
    stop("No matching county observations found.")
  }
  
  numeric_columns <- c(
    "margin",
    "state_margin",
    "previous_presidential_margin",
    "previous_statewide_presidential_margin",
    "previous_cycle_relative_state_shift"
  )
  
  if (weighted) {
    numeric_columns <- c(
      numeric_columns,
      "previous_presidential_county_weight"
    )
  }
  
  if (
    any(!vapply(data[numeric_columns], is.numeric, logical(1))) ||
    any(!is.finite(as.matrix(data[numeric_columns])))
  ) {
    stop("Required numeric columns must contain finite values.")
  }
  
  if (anyDuplicated(data$county_name)) {
    stop("Expected exactly one observation per county.")
  }
  
  if (n_distinct(data$state_margin) != 1) {
    stop("Expected exactly one distinct statewide margin.")
  }
  
  if (
    n_distinct(data$previous_statewide_presidential_margin) != 1
  ) {
    stop("Expected exactly one previous statewide presidential margin.")
  }
  
  if (
    length(t_distr) != 1 ||
    !is.logical(t_distr) ||
    is.na(t_distr)
  ) {
    stop("t_distr must be TRUE or FALSE.")
  }
  
  if (
    length(make_plots) != 1 ||
    !is.logical(make_plots) ||
    is.na(make_plots)
  ) {
    stop("make_plots must be TRUE or FALSE.")
  }
  
  if (
    weighted &&
    any(data$previous_presidential_county_weight <= 0)
  ) {
    stop("County weights must be positive.")
  }
  
  true_margin <- data$state_margin[[1]]
  
  county_weights <- if (weighted) {
    data$previous_presidential_county_weight
  } else {
    rep(1, nrow(data))
  }
  
  posterior_results <- lapply(
    seq_len(nrow(data)),
    function(i) {
      observed_weight <- if (weighted) {
        county_weights[i]
      } else {
        NULL
      }
      
      posterior_arguments <- list(
        county_margin = data$margin[i],
        previous_presidential_margin =
          data$previous_presidential_margin[i],
        previous_statewide_presidential_margin =
          data$previous_statewide_presidential_margin[i],
        previous_cycle_relative_state_shift =
          data$previous_cycle_relative_state_shift[i],
        county_weight = observed_weight,
        weighted = weighted,
        parameters = parameters,
        priors = priors
      )
      
      posterior <- if (t_distr) {
        update_state_posterior_t(
          county_margin = posterior_arguments$county_margin,
          previous_presidential_margin =
            posterior_arguments$previous_presidential_margin,
          previous_statewide_presidential_margin =
            posterior_arguments$previous_statewide_presidential_margin,
          previous_cycle_relative_state_shift =
            posterior_arguments$previous_cycle_relative_state_shift,
          county_weight = posterior_arguments$county_weight,
          weighted = posterior_arguments$weighted,
          parameters = posterior_arguments$parameters,
          priors = posterior_arguments$priors,
          degrees_freedom = degrees_freedom,
          grid_size = grid_size
        )
      } else {
        update_state_posterior(
          county_margin = posterior_arguments$county_margin,
          previous_presidential_margin =
            posterior_arguments$previous_presidential_margin,
          previous_statewide_presidential_margin =
            posterior_arguments$previous_statewide_presidential_margin,
          previous_cycle_relative_state_shift =
            posterior_arguments$previous_cycle_relative_state_shift,
          county_weight = posterior_arguments$county_weight,
          weighted = posterior_arguments$weighted,
          parameters = posterior_arguments$parameters,
          priors = posterior_arguments$priors
        )
      }
      
      data.frame(
        mean = posterior$mean,
        variance = posterior$variance,
        sd = posterior$sd,
        lower_95 = posterior$lower_95,
        upper_95 = posterior$upper_95
      )
    }
  )
  
  posterior_results <- bind_cols(
    data,
    bind_rows(posterior_results)
  ) |>
    mutate(
      county_weight = .env$county_weights,
      error = mean - .env$true_margin,
      absolute_error = abs(error),
      squared_error = error^2
    )
  
  forecast_metrics <- posterior_results |>
    summarise(
      n_counties = n(),
      true_margin = first(state_margin),
      mean_absolute_error = mean(absolute_error),
      root_mean_squared_error = sqrt(mean(squared_error)),
      minimum_error = error[which.min(absolute_error)],
      maximum_error = error[which.max(absolute_error)],
      absolute_median_error = median(absolute_error),
      win_accuracy = mean(
        sign(mean) == sign(state_margin)
      ) * 100
    )
  
  print(forecast_metrics)
  
  if (!make_plots) {
    return(invisible(list(
      results = posterior_results,
      metrics = forecast_metrics
    )))
  }
  
  county_map <- get_urbn_map(
    map = "counties",
    sf = TRUE
  )
  
  map_data <- county_map |>
    left_join(
      posterior_results,
      by = c("state_name", "county_name")
    ) |>
    filter(.data$state_name == .env$state_name)
  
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
      title = "Posterior Mean",
      subtitle = "Estimated statewide margin from each county",
      x = NULL,
      y = NULL
    ) +
    theme_void()
  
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
      title = "Posterior Standard Deviation",
      subtitle = "Smaller values indicate greater precision",
      x = NULL,
      y = NULL
    ) +
    theme_void()
  
  error_map <- ggplot(map_data) +
    geom_sf(
      aes(fill = absolute_error),
      color = "white",
      linewidth = 0.3
    ) +
    scale_fill_viridis_c(
      option = "C",
      name = "Absolute error"
    ) +
    labs(
      title = "Absolute Forecast Error",
      subtitle = "Distance between posterior mean and actual result",
      x = NULL,
      y = NULL
    ) +
    theme_void()
  
  weight_map <- ggplot(map_data) +
    geom_sf(
      aes(fill = county_weight),
      color = "white",
      linewidth = 0.3
    ) +
    scale_fill_viridis_c(
      option = "C",
      name = "County weight"
    ) +
    labs(
      title = "County Weight",
      subtitle = if (weighted) {
        "Previous presidential vote share within the state"
      } else {
        "Equal weight assigned to every county"
      },
      x = NULL,
      y = NULL
    ) +
    theme_void()
  
  combined_map <- (
    (mean_map | sd_map) /
      (error_map | weight_map)
  ) +
    plot_annotation(
      title = paste(
        state_name,
        year,
        office,
        "- County Posterior Analysis"
      ),
      subtitle = paste(
        if (t_distr) "Student's t model" else "Normal model",
        "| MAE:",
        round(forecast_metrics$mean_absolute_error, 3),
        "| RMSE:",
        round(forecast_metrics$root_mean_squared_error, 3)
      )
    )
  
  print(combined_map)
  
  invisible(list(
    results = posterior_results,
    metrics = forecast_metrics,
    map_data = map_data,
    mean_map = mean_map,
    sd_map = sd_map,
    error_map = error_map,
    weight_map = weight_map,
    combined_map = combined_map
  ))
}

evaluate_election_posteriors <- function(
    county_data,
    start_year,
    end_year,
    weighted = TRUE,
    parameters = NULL,
    priors = list(
      mu_p = 0,
      tau_p = 5
    ),
    t_distr = TRUE,
    degrees_freedom = 10,
    grid_size = 2001
) {
  parameters <- validate_model_parameters(parameters)
  
  
  data <- county_data |>
    filter(
      .data$year >= .env$start_year,
      .data$year <= .env$end_year
    )
  
  elections <- data |>
    distinct(state_name, office, year) |>
    arrange(year, office, state_name)
  
  evaluation_results <- vector("list", nrow(elections))
  
  for (i in seq_len(nrow(elections))) {
    current_state <- elections$state_name[i]
    current_office <- elections$office[i]
    current_year <- elections$year[i]
    
    cat(
      "\nElection", i, "of", nrow(elections),
      "|", current_state,
      "|", current_office,
      "|", current_year, "\n"
    )
    
    election_data <- data |>
      filter(
        .data$state_name == .env$current_state,
        .data$office == .env$current_office,
        .data$year == .env$current_year
      )
    
    result <- tryCatch(
      map_single_county_posteriors(
        county_data = election_data,
        state_name = current_state,
        year = current_year,
        office = current_office,
        weighted = weighted,
        parameters = parameters,
        priors = priors,
        t_distr = t_distr,
        degrees_freedom = degrees_freedom,
        grid_size = grid_size,
        make_plots = FALSE
      ),
      error = function(e) {
        message("Failed: ", conditionMessage(e))
        NULL
      }
    )
    
    if (!is.null(result)) {
      evaluation_results[[i]] <- result$metrics |>
        mutate(
          state_name = current_state,
          office = current_office,
          year = current_year
        ) |>
        select(
          state_name,
          office,
          year,
          n_counties,
          true_margin,
          absolute_median_error,
          mean_absolute_error,
          root_mean_squared_error,
          minimum_error,
          maximum_error,
          win_accuracy
        )
    }
  }
  
  bind_rows(evaluation_results) |>
    arrange(year, office, state_name)
}

evaluate_combined_election_posteriors <- function(
    county_data,
    start_year,
    end_year,
    weighted = TRUE,
    parameters = NULL,
    priors = list(
      mu_p = 0,
      tau_p = 5
    ),
    t_distr = TRUE,
    degrees_freedom = 10,
    grid_size = 2001
) {
  parameters <- validate_model_parameters(parameters)
  
  
  data <- county_data |>
    filter(
      .data$year >= .env$start_year,
      .data$year <= .env$end_year
    )
  
  elections <- data |>
    distinct(state_name, office, year) |>
    arrange(year, office, state_name)
  
  evaluation_results <- vector("list", nrow(elections))
  
  for (i in seq_len(nrow(elections))) {
    current_state <- elections$state_name[i]
    current_office <- elections$office[i]
    current_year <- elections$year[i]
    
    cat(
      "\nElection", i, "of", nrow(elections),
      "|", current_state,
      "|", current_office,
      "|", current_year, "\n"
    )
    
    election_data <- data |>
      filter(
        .data$state_name == .env$current_state,
        .data$office == .env$current_office,
        .data$year == .env$current_year
      )
    
    result <- tryCatch({
      
      required_columns <- c(
        "margin",
        "state_margin",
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
      
      missing_columns <- setdiff(
        required_columns,
        names(election_data)
      )
      
      if (length(missing_columns) > 0) {
        stop(
          "Missing columns: ",
          paste(missing_columns, collapse = ", ")
        )
      }
      
      if (
        any(!complete.cases(election_data[, required_columns]))
      ) {
        stop("Missing values in required county predictors.")
      }
      
      if (
        any(!vapply(
          election_data[required_columns],
          is.numeric,
          logical(1)
        )) ||
        any(!is.finite(as.matrix(election_data[required_columns])))
      ) {
        stop("Required predictors must be finite numeric values.")
      }
      
      true_margin <- unique(election_data$state_margin)
      
      if (length(true_margin) != 1) {
        stop("Expected exactly one actual statewide margin.")
      }
      
      previous_state_margin <- unique(
        election_data$previous_statewide_presidential_margin
      )
      
      if (length(previous_state_margin) != 1) {
        stop("Expected exactly one previous statewide presidential margin.")
      }
      
      if (weighted) {
        county_weights <-
          election_data$previous_presidential_county_weight
        
        if (any(county_weights <= 0)) {
          stop("County weights must be positive.")
        }
      } else {
        county_weights <- NULL
      }
      
      final_posterior <- if (t_distr) {
        update_state_posterior_t(
          county_margin = election_data$margin,
          previous_presidential_margin =
            election_data$previous_presidential_margin,
          previous_statewide_presidential_margin =
            previous_state_margin,
          previous_cycle_relative_state_shift =
            election_data$previous_cycle_relative_state_shift,
          county_weight = county_weights,
          weighted = weighted,
          parameters = parameters,
          priors = priors,
          degrees_freedom = degrees_freedom,
          grid_size = grid_size
        )
      } else {
        update_state_posterior(
          county_margin = election_data$margin,
          previous_presidential_margin =
            election_data$previous_presidential_margin,
          previous_statewide_presidential_margin =
            previous_state_margin,
          previous_cycle_relative_state_shift =
            election_data$previous_cycle_relative_state_shift,
          county_weight = county_weights,
          weighted = weighted,
          parameters = parameters,
          priors = priors
        )
      }
      
      forecast_error <- final_posterior$mean - true_margin
      
      win_correct <- sign(final_posterior$mean) ==
        sign(true_margin)
      
      tibble(
        state_name = current_state,
        office = current_office,
        year = current_year,
        n_counties = nrow(election_data),
        true_margin = true_margin,
        posterior_mean = final_posterior$mean,
        posterior_sd = final_posterior$sd,
        lower_95 = final_posterior$lower_95,
        upper_95 = final_posterior$upper_95,
        forecast_error = forecast_error,
        absolute_error = abs(forecast_error),
        squared_error = forecast_error^2,
        win_correct = win_correct,
        win_accuracy = as.numeric(win_correct) * 100
      )
      
    }, error = function(e) {
      message(
        "Failed: ",
        current_state, " | ",
        current_office, " | ",
        current_year, ": ",
        conditionMessage(e)
      )
      
      NULL
    })
    
    evaluation_results[[i]] <- result
  }
  
  bind_rows(evaluation_results) |>
    arrange(year, office, state_name)
}