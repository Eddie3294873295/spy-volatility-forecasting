# Run from the project root with Rscript R/run_backtest.R.
source("R/data_parser.R", local = TRUE)
source("R/models/garch.R", local = TRUE)
source("R/models/har.R", local = TRUE)
source("R/models/rough_heston/pricing.R", local = TRUE)
source("R/models/rough_heston/calibration.R", local = TRUE)
source("R/models/rough_heston/prediction.R", local = TRUE)

one_year_before <- function(date) {
  # Calendar anniversaries roll February 29 back to February 28.
  month_day <- sub("02-29", "02-28", format(date, "%m-%d"), fixed = TRUE)
  as.Date(paste(as.integer(format(date, "%Y")) - 1L, month_day, sep = "-"))
}

quarterly_spot_history <- function(panel, origins, history_dates, fit_dir, recalibrate) {
  # The first forecast close on or after each three-month anniversary is a refit date.
  anchors <- seq(origins[1L], max(origins), by = "3 months")
  quarters <- split(seq_along(origins), findInterval(origins, anchors))
  spot <- rep(NA_real_, length(history_dates))
  refit_dates <- rep(as.Date(NA), length(origins))
  previous_parameters <- NULL
  dir.create(fit_dir, recursive = TRUE, showWarnings = FALSE)

  for (rows in quarters) {
    refit <- origins[rows[1L]]
    path <- file.path(fit_dir, paste0("fit-", refit, ".rds"))
    if (recalibrate || !file.exists(path)) {
      start <- one_year_before(refit)
      message("Calibrating rough Heston: ", start, " through ", refit)
      fit <- fit_rh_window(panel[date >= start & date <= refit], previous_parameters)
      fit$window <- c(start = start, end = refit)
      # A checkpoint becomes available only after its complete fit has been written.
      temp <- tempfile(tmpdir = fit_dir)
      saveRDS(fit, temp)
      if (!file.rename(temp, path)) stop("Could not save ", path)
    } else {
      fit <- readRDS(path)
    }
    previous_parameters <- fit$parameters
    refit_dates[rows] <- refit

    # At the first forecast close, the full calibration window supplies spot
    # estimates for HAR training. Each later refit contributes just its closing
    # estimate, so future training windows keep the spot recorded at each past close.
    states <- if (rows[1L] == 1L) fit$daily else tail(fit$daily, 1L)
    spot[match(states$date, history_dates)] <- states$spot_volatility
    message("Updating daily spot with the ", refit, " fit")
    # Between refits, estimate spot from today's panel using the quarter's fixed parameters.
    for (i in rows[-1L]) {
      day <- panel[list(origins[i]), on = "date"]
      spot[match(origins[i], history_dates)] <- estimate_rh_spot(day, fit$parameters)
    }
  }
  list(spot = spot, refit_dates = refit_dates)
}

run_backtest <- function(recalibrate = FALSE, output_dir = "output") {
  # The forecast origin is the close at which we predict SPY volatility for
  # the next trading session. The year before the first origin supplies training data.
  first_origin <- as.Date("2023-03-01")
  last_target <- as.Date("2025-08-31")
  spy <- read_spy_daily()
  spy <- spy[spy$date >= one_year_before(first_origin) & spy$date <= last_target, ]
  features <- build_har_features(spy)
  origin_rows <- which(features$origin_date >= first_origin &
                         features$target_date <= last_target)
  origins <- features$origin_date[origin_rows]
  starts <- one_year_before(origins)

  panel <- read_rh_panel(spy$date[1L], max(origins))
  data.table::setkeyv(panel, "date")
  signal <- quarterly_spot_history(panel, origins, features$origin_date,
                                  file.path(output_dir, "rh_quarterly_fits"), recalibrate)
  features$spot_volatility <- signal$spot

  predictions <- data.frame(origin_date = origins, target_date = features$target_date[origin_rows],
                            garch_volatility = NA_real_, har_log_volatility = NA_real_,
                            har_rh_log_volatility = NA_real_, train_start = starts,
                            train_end = origins, n_har_train = 0L,
                            rh_refit_date = signal$refit_dates)
  garch_start <- NULL
  for (i in seq_along(origins)) {
    returns <- spy$log_return[spy$date >= starts[i] & spy$date <= origins[i]]
    # Yesterday's parameters give the optimizer a starting point for today's fit.
    garch <- fit_garch(returns, initial = garch_start)
    garch_start <- garch$start
    predictions$garch_volatility[i] <- predict_garch(garch)

    # A training row needs 22 predictor sessions inside the window and a target
    # already observed by this close. Today's row predicts the next trading session.
    rows <- which(features$feature_start >= starts[i] & features$target_date <= origins[i])
    training <- features[rows, ]
    today <- features[origin_rows[i], c("log_rv_1d", "log_rv_5d", "log_rv_22d", "spot_volatility")]
    predictions$n_har_train[i] <- length(rows)
    predictions$har_log_volatility[i] <- predict_har(fit_har(training), today)
    predictions$har_rh_log_volatility[i] <- predict_har_rh(fit_har_rh(training), today)
  }
  predictions$realized_volatility <- spy$realized_volatility[match(predictions$target_date, spy$date)]
  predictions <- predictions[c("origin_date", "target_date", "realized_volatility",
                               "garch_volatility", "har_log_volatility", "har_rh_log_volatility",
                               "train_start", "train_end", "n_har_train", "rh_refit_date")]
  write.csv(predictions, file.path(output_dir, "forecasts.csv"), row.names = FALSE)
  invisible(predictions)
}

if (sys.nframe() == 0L) run_backtest(recalibrate = "--recalibrate" %in% commandArgs(TRUE))
