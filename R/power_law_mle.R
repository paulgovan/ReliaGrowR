# Internal maximum-likelihood fit of the power law N(t) = lambda * t^beta,
# shared by rga(method = "MLE") and nhpp(method = "MLE").
#
# Two likelihoods are supported:
#   * "grouped": events[i] failures occurred somewhere in the interval
#     (cum_time[i - 1], cum_time[i]], with cum_time[0] = 0 (Crow 1975, grouped
#     data). Used for interval counts.
#   * "exact": events[i] failures occurred exactly at cum_time[i], and
#     observation ended at the last time. beta then has the closed form
#     beta = N / sum(events * log(T / cum_time)).
#
# lambda is profiled out (lambda_hat = N / T^beta), and the fit works with
# times scaled by T, so the estimate does not depend on the time units. The
# observed information is computed analytically on (beta, log(lambda)). The
# returned vcov is on the original (beta, lambda) scale.
#
# Arguments:
#   cum_time   : strictly increasing, positive cumulative times
#   events     : positive event counts, one per time
#   conf_level : numeric scalar in (0, 1)
#   likelihood : "grouped" or "exact"
# Returns a named list of estimates, SEs, fitted values, CIs and GOF stats.
.power_law_mle <- function(cum_time, events, conf_level,
                           likelihood = c("grouped", "exact")) {
  likelihood <- match.arg(likelihood)
  N <- sum(events)
  n_obs <- length(events)
  log_t <- log(cum_time)
  L <- log(max(cum_time))

  if (likelihood == "exact") {
    S <- sum(events * (L - log_t))
    if (S <= 0) {
      stop("At least two distinct event times are needed to fit the Power Law by maximum likelihood.")
    }
    beta_hat <- N / S
    eta_hat <- log(N) - beta_hat * L
    loglik <- N * eta_hat + N * log(beta_hat) +
      (beta_hat - 1) * sum(events * log_t) - N
    info <- N * matrix(c(1 / beta_hat^2 + L^2, L, L, 1), 2, 2)
  } else {
    if (n_obs < 2) {
      stop("At least two intervals are needed to fit the Power Law by maximum likelihood.")
    }
    # log(t_prev / t); -Inf for the first interval, which starts at 0
    log_ratio <- c(-Inf, log_t[-n_obs] - log_t[-1])
    # log(t_prev), with 0 in place of -Inf (it is always multiplied by r = 0)
    log_prev <- c(0, log_t[-n_obs])
    # log(t^beta - t_prev^beta) = beta * log(t) + log(1 - r), r = (t_prev / t)^beta
    log1mr <- function(beta) log(-expm1(beta * log_ratio))

    # Profile log-likelihood in log(beta), up to a constant
    profile <- function(log_beta) {
      beta <- exp(log_beta)
      sum(events * (beta * (log_t - L) + log1mr(beta)))
    }
    opt <- stats::optimize(profile, interval = log(c(1e-4, 1e4)),
                           maximum = TRUE, tol = 1e-10)
    beta_hat <- exp(opt$maximum)
    eta_hat <- log(N) - beta_hat * L

    r <- exp(beta_hat * log_ratio)
    loglik <- N * eta_hat + sum(events * (beta_hat * log_t + log(1 - r))) - N

    # g(beta) = log(t^beta - t_prev^beta): first and second derivatives
    g1 <- (log_t - r * log_prev) / (1 - r)
    g2 <- (log_t^2 - r * log_prev^2) / (1 - r) - g1^2
    info <- matrix(c(-sum(events * g2) + N * L^2, N * L, N * L, N), 2, 2)
  }

  lambda_hat <- exp(eta_hat)
  vcov_eta <- tryCatch(solve(info), error = function(e) matrix(NA_real_, 2, 2))
  jac <- diag(c(1, lambda_hat))
  vcov_mat <- jac %*% vcov_eta %*% jac
  beta_se <- if (!anyNA(vcov_eta)) sqrt(max(vcov_eta[1, 1], 0)) else NA_real_

  # Delta method on log N(t) = log(lambda) + beta * log(t)
  log_fit <- eta_hat + beta_hat * log_t
  grad_mat <- cbind(log_t, 1)
  var_lf <- rowSums((grad_mat %*% vcov_eta) * grad_mat)
  z_val <- stats::qnorm(1 - (1 - conf_level) / 2)
  hw <- z_val * sqrt(pmax(var_lf, 0))
  fitted_values <- exp(log_fit)

  list(
    beta          = beta_hat,
    lambda        = lambda_hat,
    beta_se       = beta_se,
    vcov          = vcov_mat,
    fitted_values = fitted_values,
    lower_bounds  = exp(log_fit - hw),
    upper_bounds  = exp(log_fit + hw),
    loglik        = loglik,
    residuals     = cumsum(events) - fitted_values,
    aic           = -2 * loglik + 4,
    bic           = -2 * loglik + 2 * log(n_obs)
  )
}
