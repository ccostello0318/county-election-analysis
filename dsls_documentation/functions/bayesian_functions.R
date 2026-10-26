update_state_posterior <- function(
    M_i,
    P_i,
    P_S,
    X_i = NULL,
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
  
  # Validate inputs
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
  
  # Posterior variance
  tau_post_sq <- 1 / (
    1 / tau_p^2 +
      j * gamma^2 / sigma^2
  )
  
  # Posterior mean: aggregate evidence across all counties
  mu_post <- tau_post_sq * (
    mu_p / tau_p^2 +
      gamma * sum(M_i - a_i) / sigma^2
  )
  
  # Posterior standard deviation and 95% credible interval
  sd_post <- sqrt(tau_post_sq)
  
  list(
    mean = as.numeric(mu_post),
    variance = as.numeric(tau_post_sq),
    sd = as.numeric(sd_post),
    lower_95 = as.numeric(mu_post - 1.96 * sd_post),
    upper_95 = as.numeric(mu_post + 1.96 * sd_post),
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

