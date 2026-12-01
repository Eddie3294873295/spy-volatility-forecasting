# Each residual compares a model price with a closing bid-ask midpoint.
# Vega measures price sensitivity to implied volatility, so dividing by vega
# expresses the price discrepancy as an approximate implied-volatility error.
prepare_rh_residuals <- function(days) {
  pricer_at <- prepare_rh_pricer(days)
  markets <- lapply(days, function(day) day$market_price)
  vegas <- lapply(days, function(day) day$vega)
  function(parameters) {
    price_day <- pricer_at(parameters)
    function(i, variance) (price_day(i, variance) - markets[[i]]) / vegas[[i]]
  }
}

# Pull SPX spot volatility toward the same day's annualized SPY realized
# volatility. If the original SPY session is incomplete, fit to options alone.
rh_spot_penalty <- function(variance, realized_vol) {
  ifelse(is.na(realized_vol), 0, 0.2 * (sqrt(variance) - realized_vol)^2)
}

rh_fit_spot_variance <- function(residual, i, realized_vol) {
  daily_loss <- function(v) mean(residual(i, v)^2) + rh_spot_penalty(v, realized_vol)
  optimize(daily_loss, interval = c(0.001, 1.5), tol = 1e-7)$minimum
}

# Infer annualized spot volatility at one close with fixed shared parameters.
estimate_rh_spot <- function(day_quotes, parameters) {
  residual <- prepare_rh_residuals(list(day_quotes))(parameters)
  sqrt(rh_fit_spot_variance(residual, 1L, day_quotes$realized_volatility[1L]))
}

# Find starting values for the quarterly fit by adjusting the five shared
# parameters and all daily volatilities together. Each quote depends on its
# own day's volatility, so the daily derivatives can be grouped by quote date.
rh_warm_start <- function(residuals_at, parameters, realized, quote_counts,
                          lower, upper, max_iter = 40L) {
  n_quotes <- sum(quote_counts)
  day_id <- rep(seq_along(quote_counts), quote_counts)
  sum_by_day <- function(x) rowsum(x, day_id, reorder = FALSE)
  # Multiplying the penalty by the day's quote count keeps its weight relative
  # to that day's mean squared pricing error the same as in rh_fit_spot_variance().
  penalty_weights <- ifelse(is.na(realized), 0, 0.2) * quote_counts
  initial_residual <- residuals_at(parameters)
  spot <- sqrt(vapply(seq_along(quote_counts), function(i) {
    rh_fit_spot_variance(initial_residual, i, realized[i])
  }, numeric(1)))
  realized[is.na(realized)] <- 0
  all_errors <- function(residual, vol) {
    unlist(lapply(seq_along(quote_counts), function(i) residual(i, vol[i]^2)), use.names = FALSE)
  }
  loss_at <- function(errors, vol) {
    (sum(errors^2) + sum(penalty_weights * (vol - realized)^2)) / n_quotes
  }
  damping <- 0.01

  for (iteration in seq_len(max_iter)) {
    residual <- residuals_at(parameters)
    errors <- all_errors(residual, spot)
    loss <- loss_at(errors, spot)
    # Small changes in each volatility and parameter estimate how sensitive the
    # pricing errors are to each input. Reverse the step near an upper bound.
    step_size <- ifelse(spot + 1e-5 > sqrt(1.5), -1e-5, 1e-5)
    spot_derivative <- (all_errors(residual, spot + step_size) - errors) /
      rep(step_size, quote_counts)
    jacobian <- vapply(seq_along(parameters), function(j) {
      h <- 1e-5 * max(1, abs(parameters[j]))
      if (parameters[j] + h > upper[j]) h <- -h
      trial <- parameters
      trial[j] <- trial[j] + h
      (all_errors(residuals_at(trial), spot) - errors) / h
    }, numeric(n_quotes))

    parameter_block <- crossprod(jacobian) / n_quotes
    parameter_gradient <- as.vector(crossprod(jacobian, errors)) / n_quotes
    cross_block <- sum_by_day(jacobian * spot_derivative) / n_quotes
    spot_block <- as.vector(sum_by_day(spot_derivative^2) + penalty_weights) / n_quotes
    spot_gradient <- as.vector(sum_by_day(spot_derivative * errors) +
                                 penalty_weights * (spot - realized)) / n_quotes
    accepted <- FALSE
    for (attempt in seq_len(12L)) {
      curvature <- parameter_block + diag(damping * diag(parameter_block))
      spot_curvature <- spot_block * (1 + damping)
      # Conditional on a structural step, the best step in each daily volatility
      # is available in closed form, including the allowed bounds.
      spot_step <- function(step) {
        unconstrained <- -(spot_gradient + as.vector(cross_block %*% step)) / spot_curvature
        pmin(sqrt(1.5) - spot, pmax(sqrt(0.001) - spot, unconstrained))
      }
      quadratic <- function(step) {
        daily_step <- spot_step(step)
        sum(step * (parameter_gradient + 0.5 * as.vector(curvature %*% step))) +
          sum(daily_step * (spot_gradient + as.vector(cross_block %*% step) +
                              0.5 * spot_curvature * daily_step))
      }
      gradient <- function(step) {
        parameter_gradient + as.vector(curvature %*% step + crossprod(cross_block, spot_step(step)))
      }
      step <- optim(numeric(5), quadratic, gradient, method = "L-BFGS-B",
                    lower = lower - parameters, upper = upper - parameters,
                    control = list(factr = 1e3, pgtol = 1e-10, parscale = 1 / sqrt(diag(curvature))))$par
      trial_parameters <- parameters + step
      trial_spot <- spot + spot_step(step)
      trial_loss <- loss_at(all_errors(residuals_at(trial_parameters), trial_spot), trial_spot)
      # Check the proposed step by repricing the options. If the actual loss
      # fails to improve, greater damping shrinks the next proposed adjustment.
      if (is.finite(trial_loss) && trial_loss < loss) {
        parameters <- trial_parameters
        spot <- trial_spot
        damping <- max(1e-8, damping / 3)
        accepted <- TRUE
        break
      }
      damping <- 10 * damping
    }
    if (!accepted || abs(loss - trial_loss) < 1e-7 * loss) break
  }
  parameters
}

# Estimate one shared parameter vector and one spot variance per quote date.
# The runner supplies the exact calendar window and, for subsequent quarters,
# can pass the preceding fit's parameters as the optimizer's starting point.
fit_rh_window <- function(panel, initial = NULL, tol = 1e-4, max_iter = 50L) {
  days <- split(panel, panel$date)
  quote_counts <- vapply(days, nrow, integer(1))
  total_quotes <- sum(quote_counts)
  realized_vol <- vapply(days, function(day) day$realized_volatility[1L], numeric(1))
  residuals_at <- prepare_rh_residuals(days)
  # kappa controls reversion speed toward long-run variance theta. nu scales
  # variance shocks, rho links them to return shocks, and H controls roughness.
  lower <- c(kappa = 0.05, theta = 0.001, nu = 0.001, rho = -0.999, H = 0.02)
  upper <- c(kappa = 10, theta = 1.5, nu = 3, rho = 0.999, H = 0.30)
  if (is.null(initial)) initial <- c(kappa = 1.5, theta = 0.04, nu = 0.4, rho = -0.65, H = 0.1)
  params <- rh_warm_start(residuals_at, initial, realized_vol, quote_counts, lower, upper)
  previous <- Inf

  fit_daily <- function(residual) {
    vapply(seq_along(days), function(i) {
      rh_fit_spot_variance(residual, i, realized_vol[i])
    }, numeric(1))
  }
  for (iter in seq_len(max_iter)) {
    # Step 1. With parameters fixed, fit a separate variance to each day's quotes.
    variance <- fit_daily(residuals_at(params))

    # Step 2. Hold daily variances fixed, so the realized-volatility penalty
    # is constant. Fit the five shared parameters with equal weight per quote.
    option_loss <- function(p) {
      residual <- residuals_at(p)
      squared_error_by_day <- vapply(seq_along(days), function(i) {
        sum(residual(i, variance[i])^2)
      }, numeric(1))
      sum(squared_error_by_day) / total_quotes
    }
    fit <- nlminb(params, option_loss, lower = lower, upper = upper)
    params <- fit$par
    # Monitor the pooled option loss plus the quote-count-weighted daily penalty.
    # Stop after a successful structural fit when the relative loss change is within tol.
    loss <- fit$objective + weighted.mean(rh_spot_penalty(variance, realized_vol), quote_counts)
    converged <- abs(previous - loss) <= tol * loss && fit$convergence == 0L
    if (converged) break
    previous <- loss
  }
  if (!converged) {
    stop("Rough Heston calibration did not converge for the window ending ", max(panel$date))
  }
  # Report each daily state conditional on the final structural parameters.
  residual <- residuals_at(params)
  variance <- fit_daily(residual)
  daily_loss <- vapply(seq_along(days), function(i) mean(residual(i, variance[i])^2), numeric(1))
  loss <- weighted.mean(daily_loss + rh_spot_penalty(variance, realized_vol), quote_counts)
  daily <- data.frame(date = as.Date(names(days)), spot_variance = variance,
                      spot_volatility = sqrt(variance))
  list(parameters = params, daily = daily, loss = loss, iterations = iter,
       converged = converged, n_quotes = total_quotes)
}
