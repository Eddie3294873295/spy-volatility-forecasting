# One row per forecast origin. feature_start dates the oldest of the 22
# observations, so the runner can keep all predictors inside its training year.
build_har_features <- function(spy) {
  rv <- spy$realized_volatility
  trailing_mean <- function(days) {
    # Average daily volatilities through the origin close, then take logs below.
    as.numeric(stats::filter(rv, rep(1 / days, days), sides = 1))
  }
  # The next row is the next trading session, including across weekends and holidays.
  data.frame(origin_date = spy$date,
             target_date = data.table::shift(spy$date, type = "lead"),
             feature_start = data.table::shift(spy$date, 21L),
             log_next_volatility = log(data.table::shift(rv, type = "lead")),
             log_rv_1d = log(rv), log_rv_5d = log(trailing_mean(5L)),
             log_rv_22d = log(trailing_mean(22L)))
}

fit_har <- function(training, extra_terms = character()) {
  predictors <- c("log_rv_1d", "log_rv_5d", "log_rv_22d", extra_terms)
  stats::lm(stats::reformulate(predictors, response = "log_next_volatility"), data = training)
}

predict_har <- function(fit, predictors) {
  unname(stats::predict(fit, newdata = predictors))
}
