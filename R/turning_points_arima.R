suppressPackageStartupMessages({
  library(forecast)
  library(ggplot2)
  library(tseries)
  library(quantmod)
})

# --------- IO & Prep ---------

load_labeled_tp_csv <- function(path, date_fmt = "%d/%m/%Y") {
  df <- read.csv(path, stringsAsFactors = FALSE)
  if (!("Date" %in% names(df))) stop("CSV must have a 'Date' column.")
  df$Date <- as.Date(df$Date, format = date_fmt)
  df
}

tp_prepare <- function(full_data, split_at = NULL, drop_first_train_tp = TRUE) {
  if (!is.null(split_at)) {
    train <- full_data[full_data$Date < as.Date(split_at), ]
    va    <- full_data[full_data$Date >= as.Date(split_at), ]
  } else {
    n <- nrow(full_data); cut <- max(2, floor(0.85*n))
    train <- full_data[1:cut, ]; va <- full_data[(cut+1):n, ]
  }
  train_tp <- train[which(train$bottom == 1 | train$peak == 1), ]
  if (drop_first_train_tp && nrow(train_tp) > 0) train_tp <- train_tp[-1, ]
  val_tp   <- va[which(va$bottom == 1 | va$peak == 1), ]
  list(train = train, va = va, train_tp = train_tp, val_tp = val_tp)
}

# --------- Visuals & Diagnostics ---------

plot_price_with_turning_points <- function(full_data) {
  min_points <- full_data[full_data$bottom == 1, ]
  max_points <- full_data[full_data$peak  == 1, ]
  ggplot(full_data, aes(x = Date, y = Close)) +
    geom_line(color = "black") +
    geom_point(data = min_points, aes(x = Date, y = Close), color = "red",  shape = 16, size = 3) +
    geom_point(data = max_points, aes(x = Date, y = Close), color = "blue", shape = 17, size = 3) +
    labs(title = "Stock Price with Local Minima and Maxima",
         x = "Date", y = "Closing Price") +
    theme_minimal() + theme(axis.text.x = element_text(angle = 45, hjust = 1))
}

# --------- Original ARIMA helpers ---------

get_stock <- function(stock_symbol, start_date = "2020-01-01") {
  stock_data <- getSymbols(stock_symbol, src = "yahoo", from = start_date, to = Sys.Date(), auto.assign = FALSE)
  stock_data_df <- data.frame(Date = index(stock_data), coredata(stock_data))
  colnames(stock_data_df) <- c("Date", "Open", "High", "Low", "Close", "Volume", "Adj.Close")
  return(stock_data_df)
}

enumerate_arima <- function(y, max.p = 4, max.q = 4, d = 0) {
  iterate_results <- list()
  idx <- 1
  for (p in 0:max.p) for (q in 0:max.q) {
    model <- tryCatch({
      arima(y, order = c(p, d, q), method = "ML", optim.control = list(maxit = 2000))
    }, error = function(e) NULL)
    if (!is.null(model)) {
      aic <- AIC(model, k = 2)
      bic <- AIC(model, k = log(length(y)))
      lag_val <- floor(sqrt(length(model$residuals)))
      box_test <- Box.test(model$residuals, type = "Ljung-Box", lag = lag_val)
      box_pval <- box_test$p.value
      conv <- model$code
      iterate_results[[idx]] <- data.frame(
        p = p, d = d, q = q,
        AIC = aic, BIC = bic, BoxTestP = box_pval, ConvCode = conv,
        stringsAsFactors = FALSE
      )
      idx <- idx + 1
    }
  }
  do.call(rbind, iterate_results)
}

validate_arima_days <- function(train_data, val_data, p, d, q) {
  local_train <- train_data
  val_len <- length(val_data)
  predictions <- numeric(val_len)
  for (i in seq_len(val_len)) {
    fit <- arima(local_train, order = c(p, d, q), method = "ML", optim.control = list(maxit = 2000))
    fc <- forecast(fit, h = 1)
    predictions[i] <- round(fc$mean[1])
    print(paste("Forecast for validation step", i, ":", round(fc$mean[1], 0)))
    local_train <- c(local_train, val_data[i])
  }
  predictions
}

validate_arima_price <- function(train_data, val_data, p, d, q) {
  local_train <- train_data
  val_len <- length(val_data)
  predictions <- numeric(val_len)
  for (i in seq_len(val_len)) {
    fit <- arima(local_train, order=c(p, d, q), method="ML", optim.control=list(maxit=2000))
    fc <- forecast(fit, h=1)
    predictions[i] <- fc$mean[1]
    print(paste("Forecast for validation step", i, ":", fc$mean[1]))
    local_train <- c(local_train, val_data[i])
  }
  predictions
}

compute_time_loss <- function(actual_vec, pred_vec, C) {
  abs(actual_vec - pred_vec) / C
}
compute_price_loss <- function(actual_vec, pred_vec, I, D) {
  scale_factor <- (I - D) / 2
  abs(actual_vec - pred_vec) / scale_factor
}

# --------- Steps that print exactly like your script ---------

enumerate_and_print <- function(train_tp) {
  cat("\n=== Enumerating ARIMA for days_bwt (d=0 & d=1) ===\n")
  y <- train_tp$days_bwt
  results_d0 <- enumerate_arima(y, max.p = 4, max.q = 4, d = 0); cat("Results for d=0:\n"); print(results_d0)
  results_d1 <- enumerate_arima(y, max.p = 2, max.q = 2, d = 1); cat("Results for d=1:\n"); print(results_d1)
  if (nrow(results_d0) > 0) {
    best_model_d0_AIC <- results_d0[order(results_d0$AIC), ][1, ]; cat("\nBest model with d=0 for days between by AIC:\n"); print(best_model_d0_AIC)
    best_model_d0_BIC <- results_d0[order(results_d0$BIC), ][1, ]; cat("\nBest model with d=0 for days between by BIC:\n"); print(best_model_d0_BIC)
  }
  if (nrow(results_d1) > 0) {
    best_model_d1_AIC <- results_d1[order(results_d1$AIC), ][1, ]; cat("\nBest model with d=1 for days between by AIC:\n"); print(best_model_d1_AIC)
    best_model_d1_BIC <- results_d1[order(results_d1$BIC), ][1, ]; cat("\nBest model with d=1 for days between by BIC:\n"); print(best_model_d1_BIC)
  }
  
  cat("\n=== Enumerating ARIMA for price_bwt (d=0 & d=1) ===\n")
  y <- train_tp$price_bwt
  results_price_d0 <- enumerate_arima(y, max.p = 4, max.q = 4, d = 0); cat("Results for d=0:\n"); print(results_price_d0)
  y_abs <- abs(train_tp$price_bwt)
  results_abs_d0 <- enumerate_arima(y_abs, max.p = 2, max.q = 2, d = 0); cat("Results for d=0:\n"); print(results_abs_d0)
  results_abs_d1 <- enumerate_arima(y_abs, max.p = 2, max.q = 2, d = 1); cat("Results for d=1:\n"); print(results_abs_d1)
  
  if (nrow(results_price_d0) > 0) {
    best_model_d0_AIC <- results_price_d0[order(results_price_d0$AIC), ][1, ]; cat("\nBest model with d=0 for price between by AIC:\n"); print(best_model_d0_AIC)
    best_model_d0_BIC <- results_price_d0[order(results_price_d0$BIC), ][1, ]; cat("\nBest model with d=0 for price between by BIC:\n"); print(best_model_d0_BIC)
  }
  if (nrow(results_abs_d0) > 0) {
    best_model_d0_abs_AIC <- results_abs_d0[order(results_abs_d0$AIC), ][1, ]; cat("\nBest model with d=0 for abs price between by AIC:\n"); print(best_model_d0_abs_AIC)
    best_model_d0_abs_BIC <- results_abs_d0[order(results_abs_d0$BIC), ][1, ]; cat("\nBest model with d=0 for abs price between by BIC:\n"); print(best_model_d0_abs_BIC)
  }
  if (nrow(results_abs_d1) > 0) {
    best_model_d1_abs_AIC <- results_abs_d1[order(results_abs_d1$AIC), ][1, ]; cat("\nBest model with d=1 for abs price between by AIC:\n"); print(best_model_d1_abs_AIC)
    best_model_d1_abs_BIC <- results_abs_d1[order(results_abs_d1$BIC), ][1, ]; cat("\nBest model with d=1 for abs price between by BIC:\n"); print(best_model_d1_abs_BIC)
  }
  
  invisible(list(
    days_d0 = results_d0, days_d1 = results_d1,
    price_d0 = results_price_d0, abs_d0 = results_abs_d0, abs_d1 = results_abs_d1
  ))
}

validate_candidates_and_print <- function(full_data, train_tp, val_tp,
                                          candidate_models_days,
                                          candidate_models_price,
                                          candidate_models_abs_price) {
  train_days   <- train_tp$days_bwt
  val_days     <- val_tp$days_bwt
  train_price  <- train_tp$price_bwt
  val_price    <- val_tp$price_bwt
  train_abs_price <- abs(train_tp$price_bwt)
  val_abs_price   <- abs(val_tp$price_bwt)
  
  tp_data  <- full_data[which(full_data$bottom == 1 | full_data$peak == 1), ]
  C <- median(tp_data$days_bwt[-1])
  increase <- tp_data[which(tp_data$price_bwt > 0), ]; I <- median(increase$price_bwt)
  decrease <- tp_data[which(tp_data$price_bwt < 0), ]; D <- median(decrease$price_bwt)
  
  results_days <- data.frame(p=integer(), d=integer(), q=integer(),
                             sum_time_loss=numeric(), mean_time_loss=numeric(),
                             stringsAsFactors=FALSE)
  for (params in candidate_models_days) {
    p <- params[1]; d <- params[2]; q <- params[3]
    predictions_days <- validate_arima_days(train_days, val_days, p, d, q)
    time_losses <- compute_time_loss(val_days, predictions_days, C)
    results_days <- rbind(results_days, data.frame(
      p=p, d=d, q=q,
      sum_time_loss=sum(time_losses),
      mean_time_loss=mean(time_losses),
      stringsAsFactors=FALSE))
  }
  
  results_price <- data.frame(p=integer(), d=integer(), q=integer(),
                              sum_price_loss=numeric(), mean_price_loss=numeric(),
                              stringsAsFactors=FALSE)
  for (params in candidate_models_price) {
    p <- params[1]; d <- params[2]; q <- params[3]
    predictions_price <- validate_arima_price(train_price, val_price, p, d, q)
    price_losses <- compute_price_loss(val_price, predictions_price, I, D)
    results_price <- rbind(results_price, data.frame(
      p=p, d=d, q=q,
      sum_price_loss=sum(price_losses),
      mean_price_loss=mean(price_losses),
      stringsAsFactors=FALSE))
  }
  
  results_abs_price <- data.frame(p=integer(), d=integer(), q=integer(),
                                  sum_price_loss=numeric(), mean_price_loss=numeric(),
                                  stringsAsFactors=FALSE)
  for (params in candidate_models_abs_price) {
    p <- params[1]; d <- params[2]; q <- params[3]
    predictions_abs_price <- validate_arima_price(train_abs_price, val_abs_price, p, d, q)
    price_abs_losses <- compute_price_loss(val_abs_price, predictions_abs_price, I, D)
    results_abs_price <- rbind(results_abs_price, data.frame(
      p=p, d=d, q=q,
      sum_price_loss=sum(price_abs_losses),
      mean_price_loss=mean(price_abs_losses),
      stringsAsFactors=FALSE))
  }
  
  results_days <- results_days[order(results_days$mean_time_loss), ]
  cat("\n=== Results for Days_BWT models ===\n"); print(results_days)
  results_price <- results_price[order(results_price$mean_price_loss), ]
  cat("\n=== Results for Price_BWT models ===\n"); print(results_price)
  results_abs_price <- results_abs_price[order(results_abs_price$mean_price_loss), ]
  cat("\n=== Results for Price_BWT models ===\n"); print(results_abs_price)
  
  best_days <- if (nrow(results_days)>0) results_days[1, ] else NULL
  best_price <- if (nrow(results_price)>0) results_price[1, ] else NULL
  best_abs_price <- if (nrow(results_abs_price)>0) results_abs_price[1, ] else NULL
  
  if (!is.null(best_days))      { cat("\nBest ARIMA for days between turning points:\n"); print(best_days) }
  if (!is.null(best_price))     { cat("\nBest ARIMA for price difference:\n"); print(best_price) }
  if (!is.null(best_abs_price)) { cat("\nBest ARIMA for abs price difference:\n"); print(best_abs_price) }
  
  invisible(list(
    results_days = results_days,
    results_price = results_price,
    results_abs_price = results_abs_price,
    best_days = best_days,
    best_price = best_price,
    best_abs_price = best_abs_price
  ))
}

final_forecast_and_print <- function(train_tp, val_tp, best_days, best_price, best_abs_price, use_absolute_price = FALSE) {
  train_days <- train_tp$days_bwt
  val_days   <- val_tp$days_bwt
  
  combined_days <- c(train_days, val_days)
  fit_days <- arima(combined_days,
                    order=c(best_days$p, best_days$d, best_days$q),
                    method="ML")
  cat("\nFinal ARIMA for days_bwt with combined data:\n"); print(summary(fit_days))
  forecast_days <- forecast(fit_days, h = 3); print(forecast_days)
  
  train_price  <- train_tp$price_bwt
  val_price    <- val_tp$price_bwt
  train_abs_price  <- abs(train_tp$price_bwt)
  val_abs_price    <- abs(val_tp$price_bwt)
  
  if (isTRUE(use_absolute_price)) {
    combined_price <- c(train_abs_price, val_abs_price)
    fit_price <- arima(combined_price,
                       order=c(best_abs_price$p, best_abs_price$d, best_abs_price$q),
                       method="ML")
    cat("\nFinal ARIMA for abs price_bwt with combined data:\n"); print(summary(fit_price))
    forecast_price <- forecast(fit_price, h = 3); print(forecast_price)
  } else {
    combined_price <- c(train_price, val_price)
    fit_price <- arima(combined_price,
                       order=c(best_price$p, best_price$d, best_price$q),
                       method="ML")
    cat("\nFinal ARIMA for price_bwt with combined data:\n"); print(summary(fit_price))
    forecast_price <- forecast(fit_price, h = 3); print(forecast_price)
  }
  
  invisible(list(fit_days=fit_days, forecast_days=forecast_days))
}
