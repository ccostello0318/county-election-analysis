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
  
  # All inputs should correspond to the same j reporting counties.
  stopifnot(
    length(M_i) == length(P_i),
    length(M_i) > 0
  )
  
  # County-specific intercepts
  a_i <- alpha + P_i * beta - P_S * gamma
  
  # Include additional county-level predictors if supplied.
  if (!is.null(X_i)) {
    a_i <- a_i + X_i
  }
  
  # Posterior variance
  tau_post_sq <- 1 / (
    1 / tau_p^2 +
      length(M_i) * gamma^2 / sigma^2
  )
  
  # Posterior mean
  mu_post <- tau_post_sq * (
    mu_p / tau_p^2 +
      gamma * sum(M_i - a_i) / sigma^2
  )
  
  list(
    mean = mu_post,
    variance = tau_post_sq,
    sd = sqrt(tau_post_sq),
    lower_95 = mu_post - 1.96 * sqrt(tau_post_sq),
    upper_95 = mu_post + 1.96 * sqrt(tau_post_sq),
    n_reporting = length(M_i)
  )
}