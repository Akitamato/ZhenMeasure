# Local-linear Gaussian state (weight in kg and daily gain in kg/day).
# R01 model fitted to 54 pigs: SHA256 of frozen shared_parameters.json
# e238b1734e927a8c7ae4dd7f3940bac02eea34a5e0b8304128e6d01bc21797cd.
.shared_weight_smooth <- function(weight_g, elapsed_days) {
  level_noise <- 0.72043690506034508
  slope_noise <- 0.00032936838368858705
  observation_noise <- 0.5620252265409279
  count <- length(weight_g)
  state <- c(70, 0.8)
  covariance <- diag(c(10000, 100))
  prior <- filtered <- matrix(0, 2L, count)
  prior_cov <- filtered_cov <- array(0, c(2L, 2L, count))
  transition <- function(days) matrix(c(1, 0, days, 1), 2L)
  for (i in seq_len(count)) {
    if (i > 1L) {
      days <- elapsed_days[i] - elapsed_days[i - 1L]
      step <- transition(days)
      # Sum the one-day process covariance across the elapsed calendar days.
      cross <- slope_noise * days * (days - 1) / 2
      spread <- slope_noise * days * (days - 1) * (2 * days - 1) / 6
      noise <- matrix(c(days * level_noise + spread, cross, cross, days * slope_noise), 2L)
      state <- drop(step %*% state)
      covariance <- step %*% covariance %*% t(step) + noise
    }
    prior[, i] <- state
    prior_cov[, , i] <- covariance
    if (is.finite(weight_g[i])) {
      variance <- covariance[1L, 1L] + observation_noise
      gain <- covariance[, 1L] / variance
      state <- state + gain * (weight_g[i] / 1000 - state[1L])
      covariance <- covariance - tcrossprod(gain, covariance[, 1L])
    }
    filtered[, i] <- state
    filtered_cov[, , i] <- covariance
  }
  for (i in rev(seq_len(count - 1L))) {
    step <- transition(elapsed_days[i + 1L] - elapsed_days[i])
    gain <- filtered_cov[, , i] %*% t(step) %*% solve(prior_cov[, , i + 1L])
    filtered[, i] <- filtered[, i] + drop(gain %*% (filtered[, i + 1L] - prior[, i + 1L]))
  }
  filtered[1L, ] * 1000
}
