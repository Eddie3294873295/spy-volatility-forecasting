# Keep the three SPY history predictors from plain HAR and add the log of
# annualized SPX spot volatility at the forecast close. The regression fits
# all coefficients again and predicts next-session SPY log volatility.
fit_har_rh <- function(training) {
  fit_har(training, extra_terms = "log(spot_volatility)")
}

predict_har_rh <- function(fit, predictors) {
  predict_har(fit, predictors)
}
