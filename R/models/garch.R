# Gaussian zero-mean GARCH(1,1) on daily close-to-close log returns.
fit_garch <- function(log_returns, initial = NULL) {
  squared_returns <- log_returns^2
  first_variance <- mean(squared_returns)

  # The optimizer works with omega in percent-squared units. p[2] is total
  # persistence (alpha + beta), and p[3] is the share assigned to the squared return.
  # Bounding p[2] below one makes the effect of a shock decay over time.
  coefficients <- function(p) {
    c(omega = p[1L] / 10000, alpha = p[2L] * p[3L], beta = p[2L] * (1 - p[3L]))
  }
  variance_path <- function(p) {
    coef <- coefficients(p)
    # For the next session's variance, add the baseline (omega), today's squared
    # return weighted by alpha, and today's variance weighted by beta.
    updates <- stats::filter(coef[["omega"]] + coef[["alpha"]] * squared_returns,
                             filter = coef[["beta"]], method = "recursive", init = first_variance)
    c(first_variance, as.numeric(updates))
  }
  gaussian_nll <- function(p) {
    # Pair each return with its own session's variance. The last update is
    # the next session's forecast and has no observed return in this window.
    variance <- variance_path(p)[seq_along(squared_returns)]
    0.5 * sum(log(2 * pi * variance) + squared_returns / variance)
  }
  fresh <- c(0.05 * first_variance * 10000, 0.95, 0.05 / 0.95)
  starts <- if (is.null(initial)) list(fresh, c(first_variance * 1000, 0.80, 0.25)) else
    list(initial, fresh)
  fits <- lapply(starts, function(start) {
    stats::nlminb(start, gaussian_nll, lower = c(1e-10, 0, 0), upper = c(Inf, 1 - 1e-8, 1),
                  control = list(rel.tol = 1e-10))
  })
  converged <- Filter(function(fit) fit$convergence == 0L, fits)
  if (!length(converged)) stop("Gaussian GARCH optimizer did not converge.")
  best <- converged[[which.min(vapply(converged, function(fit) fit$objective, numeric(1)))]]
  list(start = best$par, coefficients = coefficients(best$par),
       next_variance = tail(variance_path(best$par), 1L))
}

predict_garch <- function(fit) {
  sqrt(fit$next_variance)
}
