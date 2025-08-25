# Turning-point ARIMA (enumeration, diagnostics, manual candidate input), run from a single script.

source("R/turning_points_arima.R")

# ---------------- USER INPUTS ----------------
labeled_csv <- "data/1070.csv"        # CSV with Date, Close, peak, bottom, days_bwt, price_bwt
date_fmt    <- "%d/%m/%Y"             # change if your CSV uses another format
split_at    <- "2024-10-01"           # set to NULL to use 85/15 split

# Manual candidate sets (same as your original)
candidate_models_days <- list(
  c(0,0,0),
  c(0,1,2),
  c(0,1,1)
)
candidate_models_price <- list(
  c(1,0,1)
)
candidate_models_abs_price <- list(
  c(0,0,0),
  c(0,1,1)
)

use_absolute_price <- FALSE           # set TRUE to forecast abs(price_bwt)

# -------------- LOAD & SPLIT --------------
full_data <- load_labeled_tp_csv(labeled_csv, date_fmt = date_fmt)
parts <- tp_prepare(full_data, split_at = split_at, drop_first_train_tp = TRUE)
train    <- parts$train
va       <- parts$va
train_tp <- parts$train_tp
val_tp   <- parts$val_tp

# -------------- PRICE + PEAK/BOTTOM PLOT --------------
print(plot_price_with_turning_points(full_data))

# -------------- ADF + ACF/PACF (on-screen, like your original) --------------
## DAYS_BWT
days_series <- train_tp$days_bwt
y_days <- stats::na.omit(as.numeric(days_series))

adf_days <- tseries::adf.test(y_days)
print(adf_days)

par(mar = c(5, 4, 4, 2) + 0.1)
par(mfrow = c(1, 1))

acf_days <- acf(y_days, lag.max = 20, plot = FALSE)
plot(acf_days, main = "ACF of days btw peak and bottom")

n_days   <- length(y_days)
crit_days <- qnorm(0.975) / sqrt(n_days)
abline(h = c(crit_days, -crit_days), col = "red", lty = 2)

pacf_days <- pacf(y_days, lag.max = 20, plot = FALSE)
plot(pacf_days, main = "PACF of days btw peak and bottom")
abline(h = c(crit_days, -crit_days), col = "red", lty = 2)

## PRICE_BWT
price_series <- train_tp$price_bwt
y_price <- stats::na.omit(as.numeric(price_series))

adf_price <- tseries::adf.test(y_price)
print(adf_price)

par(mar = c(5, 4, 4, 2) + 0.1)
par(mfrow = c(1, 1))

acf_price <- acf(y_price, lag.max = 20, plot = FALSE)
plot(acf_price, main = "ACF of price btw peak and bottom")

n_price   <- length(y_price)
crit_price <- qnorm(0.975) / sqrt(n_price)
abline(h = c(crit_price, -crit_price), col = "red", lty = 2)

pacf_price <- pacf(y_price, lag.max = 20, plot = FALSE)
plot(pacf_price, main = "PACF of price btw peak and bottom")
abline(h = c(crit_price, -crit_price), col = "red", lty = 2)

## ABS(PRICE_BWT)
abs_price_series <- abs(train_tp$price_bwt)
y_abs <- stats::na.omit(as.numeric(abs_price_series))

adf_abs <- tseries::adf.test(y_abs)
print(adf_abs)

par(mar = c(5, 4, 4, 2) + 0.1)
par(mfrow = c(1, 1))

acf_abs <- acf(y_abs, lag.max = 20, plot = FALSE)
plot(acf_abs, main = "ACF of abs(price_bwt) btw peak and bottom")

n_abs   <- length(y_abs)
crit_abs <- qnorm(0.975) / sqrt(n_abs)
abline(h = c(crit_abs, -crit_abs), col = "red", lty = 2)

pacf_abs <- pacf(y_abs, lag.max = 20, plot = FALSE)
plot(pacf_abs, main = "PACF of abs(price_bwt) btw peak and bottom")
abline(h = c(crit_abs, -crit_abs), col = "red", lty = 2)


# -------------- ENUMERATION (prints tables exactly like before) --------------
enum_out <- enumerate_and_print(train_tp)

# -------------- VALIDATION (manual candidates, prints result tables) --------------
res <- validate_candidates_and_print(
  full_data = full_data,
  train_tp = train_tp,
  val_tp = val_tp,
  candidate_models_days = candidate_models_days,
  candidate_models_price = candidate_models_price,
  candidate_models_abs_price = candidate_models_abs_price
)

# -------------- FINAL FIT + FORECAST (combined) --------------
final <- final_forecast_and_print(
  train_tp = train_tp,
  val_tp = val_tp,
  best_days = res$best_days,
  best_price = res$best_price,
  best_abs_price = res$best_abs_price,
  use_absolute_price = use_absolute_price
)
