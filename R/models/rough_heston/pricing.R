# Fourier pricing of European SPX options under the lifted rough Heston model.
# Times are in years, the forward and strike are in index points, and spot
# variance is annualized. The roughness parameter H controls how past shocks
# enter current variance. Approximate their influence at lag t by summing
# c[j] * exp(-x[j] * t) over 32 decay rates. At H = 0.5 the kernel is constant.
rh_lifted_kernel <- function(H, n_factors = 32L, r_n = 2.5) {
  if (H == 0.5) return(list(c = 1, x = 0, n_factors = 1L))
  alpha <- H + 0.5
  beta <- 1 - alpha
  lower <- r_n^(seq_len(n_factors) - 1 - n_factors / 2)
  width <- expm1(beta * log(r_n))
  weights <- lower^beta * width / (gamma(alpha) * gamma(1 + beta))
  rates <- lower * beta / (1 + beta) * expm1((1 + beta) * log(r_n)) / width
  list(c = weights, x = rates, n_factors = n_factors)
}

# The characteristic function phi encodes the distribution of log returns for
# Fourier pricing. Each row is a frequency and each column a time to expiry.
# log(phi) = V0 * spot + kappa * theta * level, so trial values of today's
# variance V0 can reuse both coefficient matrices during calibration.
rh_cf_coefficients <- function(u, maturities, params, kernel, steps = 48L) {
  p <- as.list(params)
  z <- 1i * u
  a <- (z^2 - z) / 2
  b <- p$rho * p$nu * z - p$kappa
  d <- p$nu^2 / 2
  weight <- 1 - 1 / sqrt(2)

  # For each frequency the solver tracks y_j' = -x_j*y_j + R(A), where
  # A = sum_j c_j*y_j and R(A) = a + b*A + d*A^2. An implicit stage solves
  # the quadratic for A before updating all factors. Its two slopes, R(A)
  # and A, are integrated to produce the spot and level coefficients.
  stage <- function(rhs) {
    constant <- colSums(scaled_weights * rhs) + weighted_delta * a
    aggregate <- 2 * constant / (linear + sqrt(linear^2 - 4 * weighted_delta * d * constant))
    riccati <- a + b * aggregate + d * aggregate^2
    list(factors = (rhs + rep(delta * riccati, each = kernel$n_factors)) / decay,
         spot = riccati, level = aggregate)
  }

  # Integrate forward in time to expiry and save each requested maturity along
  # the way. Geometric breakpoints keep early steps short across wide gaps.
  times <- sort(unique(c(0, maturities)))
  if (length(times) > 2L) {
    doublings <- seq.int(0L, floor(log2(max(times) / times[2L])))
    times <- sort(unique(c(times, times[2L] * 2^doublings)))
  }
  intervals <- diff(times)
  spot <- level <- matrix(0i, length(u), length(times))
  factors <- matrix(0i, nrow = kernel$n_factors, ncol = length(u))
  spot_sum <- level_sum <- complex(length(u))
  for (i in seq_along(intervals)) {
    n <- ceiling(steps * (intervals[i] / times[i + 1L]))
    dt <- intervals[i] / n
    delta <- weight * dt
    decay <- 1 + delta * kernel$x
    scaled_weights <- kernel$c / decay
    weighted_delta <- delta * sum(scaled_weights)
    linear <- 1 - weighted_delta * b
    for (step in seq_len(n)) {
      first <- stage(factors)
      second <- stage(factors + (1 - weight) / weight * (first$factors - factors))
      factors <- second$factors
      spot_sum <- spot_sum + dt * ((1 - weight) * first$spot + weight * second$spot)
      level_sum <- level_sum + dt * ((1 - weight) * first$level + weight * second$level)
    }
    spot[, i + 1L] <- spot_sum
    level[, i + 1L] <- level_sum
  }
  cols <- match(maturities, times)
  list(spot = spot[, cols, drop = FALSE], level = level[, cols, drop = FALSE])
}

# Prepare the contract-specific terms once per window. The resulting function
# takes shared parameters and returns a pricer for each date and trial variance.
prepare_rh_pricer <- function(days) {
  times <- sort(unique(unlist(lapply(days, "[[", "maturity_years"), use.names = FALSE)))
  du <- 0.625
  u <- (0:1536) * du
  n_fft <- 4096L
  knots <- expm1(seq(0, log1p(max(u)), length.out = 129L))
  weights <- du / (pi * (u^2 + 0.25))
  weights[c(1L, length(u))] <- weights[c(1L, length(u))] / 2
  reference <- exp(-0.02 * outer(u^2 + 0.25, times))

  # Start each quote at its Black price with 20% annual volatility. The Fourier
  # integral computes the price correction from Black to rough Heston.
  # Four grid points interpolate it at the quote's log(forward / strike).
  slices <- lapply(days, function(quotes) {
    maturities <- unique(quotes$maturity_years)
    x <- log(quotes$forward / quotes$strike)
    sd <- 0.2 * sqrt(quotes$maturity_years)
    d1 <- x / sd + sd / 2
    sign <- ifelse(quotes$option_type == "C", 1, -1)
    black <- quotes$discount_factor * sign * (quotes$forward * pnorm(sign * d1) -
                                                quotes$strike * pnorm(sign * (d1 - sd)))
    position <- x * n_fft * du / (2 * pi)
    s <- position - floor(position)
    index <- outer(floor(position), -1:2, "+") %% n_fft + 1L
    index <- index + (match(quotes$maturity_years, maturities) - 1L) * n_fft
    cubic <- cbind(-s * (s - 1) * (s - 2), 3 * (s + 1) * (s - 1) * (s - 2),
                   -3 * (s + 1) * s * (s - 2), (s + 1) * s * (s - 1)) / 6
    list(tenor = match(maturities, times), index = index, cubic = cubic,
         base = black,
         scale = quotes$discount_factor * sqrt(quotes$forward * quotes$strike))
  })

  # Solve the Riccati equations on sparse frequency knots. Interpolate real
  # and imaginary parts separately onto the evenly spaced Fourier grid.
  interpolate <- function(z) {
    vapply(seq_len(ncol(z)), function(j) {
      spline(knots, Re(z[, j]), xout = u)$y + 1i * spline(knots, Im(z[, j]), xout = u)$y
    }, complex(length(u)))
  }
  # The outer call fixes the structural parameters and prepares all maturities.
  function(params) {
    kernel <- rh_lifted_kernel(params[["H"]])
    cf <- rh_cf_coefficients(knots - 0.5i, times, params, kernel)
    spot <- interpolate(cf$spot)
    level <- params[["kappa"]] * params[["theta"]] * interpolate(cf$level)
    # The inner call reprices one day at a trial variance. The inverse FFT
    # computes corrections across strikes for every maturity on that day.
    function(i, variance) {
      day <- slices[[i]]
      columns <- day$tenor
      phi <- exp(variance * spot[, columns, drop = FALSE] + level[, columns, drop = FALSE])
      integrand <- matrix(0i, n_fft, length(columns))
      integrand[seq_along(u), ] <- weights * (reference[, columns, drop = FALSE] - phi)
      correction <- Re(mvfft(integrand, inverse = TRUE))
      day$base + day$scale * rowSums(day$cubic * correction[day$index])
    }
  }
}

# Price a single closing surface at a specified annualized spot variance.
price_rh_options <- function(contracts, parameters, spot_variance) {
  price_day <- prepare_rh_pricer(list(contracts))(parameters)
  price_day(1L, spot_variance)
}
