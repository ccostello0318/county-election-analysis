update_state_posterior <- function(
    M_i,
    P_i,
    P_S,
    alpha,
    beta,
    gamma,
    sigma,
    mu_p,
    tau_p
) {
  # County-specific intercept
  a_i <- alpha + P_i * beta - P_S * gamma
  
  # Posterior variance
  tau_post_sq <- 1 / (
    1 / tau_p^2 + gamma^2 / sigma^2
  )
  
  # Posterior mean
  mu_post <- tau_post_sq * (
    mu_p / tau_p^2 +
      gamma * (M_i - a_i) / sigma^2
  )
  
  list(
    mean = mu_post,
    variance = tau_post_sq,
    sd = sqrt(tau_post_sq),
    lower_95 = mu_post - 1.96 * sqrt(tau_post_sq),
    upper_95 = mu_post + 1.96 * sqrt(tau_post_sq)
  )
}
