# GARCH is already on the daily volatility scale. HAR forecasts are in logs.
forecast_volatilities <- function(forecasts) {
  data.frame(GARCH = forecasts$garch_volatility,
             HAR = exp(forecasts$har_log_volatility),
             `HAR + rough Heston` = exp(forecasts$har_rh_log_volatility),
             check.names = FALSE)
}

volatility_losses <- function(actual, predicted) {
  error <- predicted - actual
  # RMSE and MAE use daily volatility (0.01 is 1%). QLIKE compares variances,
  # so we square the volatility ratio. Equal variances give zero QLIKE loss.
  variance_ratio <- (actual / predicted)^2
  c(RMSE = sqrt(mean(error^2)), MAE = mean(abs(error)),
    QLIKE = mean(variance_ratio - log(variance_ratio) - 1))
}

# Use the same losses for the entire test period and for each target month.
score_forecasts <- function(forecasts) {
  actual <- forecasts$realized_volatility
  predictions <- forecast_volatilities(forecasts)
  scores <- lapply(names(predictions), function(model) {
    losses <- volatility_losses(actual, predictions[[model]])
    data.frame(model, n_forecasts = length(actual), as.list(losses))
  })
  do.call(rbind, scores)
}

# Group by the month the volatility was realized. A positive percentage means
# adding the rough Heston spot signal reduced that month's loss relative to HAR.
monthly_har_improvements <- function(forecasts) {
  by_month <- split(forecasts, format(as.Date(forecasts$target_date), "%Y-%m"))
  comparisons <- lapply(names(by_month), function(month) {
    days <- by_month[[month]]
    har <- volatility_losses(days$realized_volatility, exp(days$har_log_volatility))
    har_rh <- volatility_losses(days$realized_volatility, exp(days$har_rh_log_volatility))
    data.frame(month, as.list(100 * (1 - har_rh / har)))
  })
  do.call(rbind, comparisons)
}

# Score a saved backtest independently with Rscript R/evaluate.R.
evaluate_forecasts <- function(output_dir = "output") {
  forecasts <- read.csv(file.path(output_dir, "forecasts.csv"))
  scores <- score_forecasts(forecasts)
  write.csv(scores, file.path(output_dir, "model_scores.csv"), row.names = FALSE)
  invisible(scores)
}

if (sys.nframe() == 0L) print(evaluate_forecasts(), row.names = FALSE)
