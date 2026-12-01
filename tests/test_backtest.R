# Run after R/run_backtest.R and R/evaluate.R from the project root.
source("R/evaluate.R")
source("R/run_backtest.R")

# A raw GARCH level and two equal HAR log forecasts imply identical losses.
# Realized volatility is twice the forecast, so the variance ratio is 4 and QLIKE is 4 - log(4) - 1.
scratch <- tempfile("volatility-scores-")
dir.create(scratch)
fixture <- data.frame(realized_volatility = 0.02, garch_volatility = 0.01,
                      har_log_volatility = log(0.01), har_rh_log_volatility = log(0.01))
write.csv(fixture, file.path(scratch, "forecasts.csv"), row.names = FALSE)
example <- evaluate_forecasts(scratch)
stopifnot(all(abs(example$RMSE - 0.01) < 1e-12),
          all(abs(example$MAE - 0.01) < 1e-12),
          all(abs(example$QLIKE - (3 - log(4))) < 1e-12))
fixture$realized_volatility <- 0.01
write.csv(fixture, file.path(scratch, "forecasts.csv"), row.names = FALSE)
stopifnot(max(abs(as.matrix(evaluate_forecasts(scratch)[c("RMSE", "MAE", "QLIKE")]))) < 1e-12)

# A perfect day and a HAR-equivalent day halve monthly MAE and QLIKE.
# RMSE takes its square root after averaging. The next target starts a new month.
monthly_fixture <- data.frame(
  origin_date = c("2023-01-27", "2023-01-30", "2023-01-31"),
  target_date = c("2023-01-30", "2023-01-31", "2023-02-01"),
  realized_volatility = 0.02,
  har_log_volatility = log(0.01), har_rh_log_volatility = log(c(0.02, 0.01, 0.005))
)
spot <- monthly_har_improvements(monthly_fixture)
stopifnot(identical(names(spot), c("month", "RMSE", "MAE", "QLIKE")),
          identical(spot$month, c("2023-01", "2023-02")),
          abs(spot$RMSE[1] - 100 * (1 - sqrt(0.5))) < 1e-10,
          max(abs(spot$MAE - c(50, -50))) < 1e-10,
          abs(spot$QLIKE[1] - 50) < 1e-10, spot$QLIKE[2] < 0)

f <- read.csv("output/forecasts.csv")
scores <- read.csv("output/model_scores.csv")
dates <- c("origin_date", "target_date", "train_start", "train_end", "rh_refit_date")
f[dates] <- lapply(f[dates], as.Date)
spy <- read_spy_daily()
targets <- which(spy$date > as.Date("2023-03-01") & spy$date <= as.Date("2025-08-31"))
# Match each scheduled quarter start to the first available trading date, including after a weekend.
anchors <- seq(as.Date("2023-03-01"), as.Date("2025-06-01"), by = "3 months")
refits <- as.Date(vapply(anchors, function(anchor) min(spy$date[spy$date >= anchor]), numeric(1)),
                  origin = "1970-01-01")
stopifnot(nrow(f) == 627L, identical(f$target_date, spy$date[targets]),
          identical(f$origin_date, spy$date[targets - 1L]),
          isTRUE(all.equal(f$realized_volatility, spy$realized_volatility[targets], tolerance = 1e-13)),
          all(f$train_end == f$origin_date), all(f$train_start == one_year_before(f$origin_date)),
          all(f$rh_refit_date == refits[findInterval(f$origin_date, refits)]),
          f$n_har_train[1L] == 230L,
          # Within each window the first 21 sessions lack a full history, and
          # the last session's next-day target is still in the future.
          all(f$n_har_train == vapply(seq_len(nrow(f)), function(i) {
            sum(spy$date >= f$train_start[i] & spy$date <= f$train_end[i]) - 22L
          }, integer(1))),
          all(is.finite(as.matrix(f[c("garch_volatility", "har_log_volatility", "har_rh_log_volatility")]))),
          all(f$garch_volatility > 0), identical(scores$model, c("GARCH", "HAR", "HAR + rough Heston")),
          all(scores$n_forecasts == 627))

# Recompute forecasts at two closes using only the information available then.
for (origin in c("2023-03-01", "2024-06-03")) {
  i <- match(as.Date(origin), f$origin_date)
  observed <- spy[spy$date >= f$train_start[i] & spy$date <= f$origin_date[i], ]
  features <- build_har_features(observed)
  training <- features[which(!is.na(features$feature_start) & !is.na(features$target_date)), ]
  stopifnot(nrow(training) == f$n_har_train[i],
            abs(predict_har(fit_har(training), tail(features, 1L)) - f$har_log_volatility[i]) < 1e-10)
}
cat("PASS: forecast units, three scores, rolling dates, quarterly vintages and HAR training labels\n")
