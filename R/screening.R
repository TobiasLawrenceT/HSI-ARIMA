# ============================================================
# Workflow (exactly what happens):
#   1) Fetch OHLCV from Yahoo Finance for each ticker (~2y lookback)
#   2) Technical score (point-based):
#        +0.5  if MA20 > MA50
#        +0.5  if Price > MA200
#        +1.0  if HighBull stack: Price > MA5 > MA20 > MA60 > MA200
#        +1.0  if MACD line > signal line
#        +RAW  Volume Spike Ratio = mean(volume last 5d) / mean(volume prev ~22d)
#      => TECHNICAL_SCORE = sum of the above
#   3) Volatility score (2020-01-01 to 2024-12-31, monthly buckets):
#        monthly_vol = (High − Low) / Open
#        mean_vol, var_vol over months
#        VOL_SCORE = z(mean_vol) − z(var_vol)
#   4) Concentration score (2020-01-01 to 2024-12-31, daily return buckets 3–4%, 4–5%, ≥5%):
#        For each bucket:
#          TradingValue = Volume * ((High + Low)/2)
#          TIR  = mean(TradingValue in bucket) / approx_mcap
#          SwingRatio = (max TradingValue − min TradingValue) / min TradingValue
#        Take averages across the three buckets:
#          avg_TIR, avg_Swing
#        Standardize each: z_TIR, z_Swing
#        raw_conc = (− z_TIR) + ( + z_Swing)
#        CONC_SCORE = min-max scaled(raw_conc) to [0,1]
#   5) Final ranking:
#        TOTAL_SCORE = TECHNICAL_SCORE + VOL_SCORE + CONC_SCORE
#
# Edit this most often:
#   - run_screening("data/initial_list.csv")
#   - Lookback dates for screening / volatility / concentration windows
# ============================================================

# R/screening.R — HKEX/HSI Stock Screening (functions only)
# Call from scripts/01_make_screening_table.R:
#   results <- run_screening("data/initial_list.csv")

suppressPackageStartupMessages({
  library(quantmod)
  library(TTR)
  library(zoo)
})

# -------- helpers ------------------------------------------------------------

.clean_symbols <- function(screener_df) {
  # Prefer common header names; fallback to the first non-index column
  cn <- names(screener_df)
  if ("Symbols" %in% cn) {
    syms <- screener_df[["Symbols"]]
  } else if ("Ticker" %in% cn) {
    syms <- screener_df[["Ticker"]]
  } else if ("Symbol" %in% cn) {
    syms <- screener_df[["Symbol"]]
  } else {
    candidates <- which(vapply(screener_df, function(col)
      !all(grepl("^\\s*\\d+\\s*$", as.character(col))), logical(1)))
    if (length(candidates) == 0) candidates <- 1
    syms <- screener_df[[ candidates[1] ]]
  }
  syms <- trimws(as.character(syms))
  syms <- syms[nzchar(syms)]
  # If a pure number like "5", normalize to HK format "0005.HK"
  syms <- vapply(syms, function(s) {
    if (grepl("^\\d{1,5}$", s)) sprintf("%04d.HK", as.integer(s)) else s
  }, character(1))
  unique(syms)
}

# Monthly volatility helper: (High−Low)/Open per calendar month
.monthly_vol_table <- function(x) {
  months <- unique(as.yearmon(index(x)))
  vals <- c()
  for (m in months) {
    idx_str <- format(as.Date(index(x)), "%Y-%m")
    m_str   <- format(as.yearmon(m), "%Y-%m")
    month_x <- x[idx_str == m_str]
    if (nrow(month_x) > 0) {
      high_val <- max(Hi(month_x), na.rm = TRUE)
      low_val  <- min(Lo(month_x), na.rm = TRUE)
      open_val <- as.numeric(first(Op(month_x)))
      vals <- c(vals, (high_val - low_val) / open_val)
    }
  }
  if (length(vals) == 0) return(c(mean_vol = NA_real_, var_vol = NA_real_))
  c(mean_vol = mean(vals, na.rm = TRUE), var_vol = var(vals, na.rm = TRUE))
}

# Concentration helpers (exactly your original logic)
.calcRatios <- function(data, lower_thr, upper_thr = Inf, mcap) {
  cp <- Cl(data)
  lag_cp <- lag(cp, 1)
  daily_ret <- (cp - lag_cp) / lag_cp
  idx <- which(daily_ret >= lower_thr & daily_ret < upper_thr)
  if (length(idx) == 0) return(list(ratio1 = NA_real_, ratio2 = NA_real_))
  sub_data <- data[idx, ]
  avg_price <- (Lo(sub_data) + Hi(sub_data)) / 2
  tv <- Vo(sub_data) * avg_price
  mean_tv <- mean(tv, na.rm = TRUE)
  max_tv  <- suppressWarnings(max(tv, na.rm = TRUE))
  min_tv  <- suppressWarnings(min(tv, na.rm = TRUE))
  ratio1 <- if (!is.na(mcap) && mcap > 0) mean_tv / mcap else NA_real_
  ratio2 <- if (!is.na(min_tv) && is.finite(min_tv) && min_tv > 0) (max_tv - min_tv) / min_tv else NA_real_
  list(ratio1 = ratio1, ratio2 = ratio2)
}

# -------- main entry ---------------------------------------------------------

run_screening <- function(input_csv = "data/initial_list.csv",
                          from = "2023-07-01", to = "2025-03-28",
                          vol_from = "2020-01-01", vol_to = "2024-12-31") {
  
  # 1) Read tickers robustly (no setwd, no rm)
  screener_data <- read.csv(input_csv, header = TRUE, stringsAsFactors = FALSE, check.names = FALSE)
  initial_list <- screener_data$Symbols
  if (length(initial_list) == 0) stop("No symbols found in input CSV.")
  
  results <- data.frame()
  
  # 2) Technical Indicator Score (exact logic)
  for (symbol in initial_list) {
    if (!nzchar(symbol) || grepl("^\\d+$", symbol)) next
    
    stock_data <- tryCatch({
      getSymbols(symbol, src = "yahoo", from = from, to = to, auto.assign = FALSE)
    }, error = function(e) {
      message("Failed to download data for ", symbol, ": ", e$message)
      return(NULL)
    })
    if (is.null(stock_data)) next
    
    close_prices <- Cl(stock_data)
    total_rows <- NROW(stock_data)
    na_count <- sum(is.na(close_prices))
    
    # Need 200 rows for MA200 and fewer than 4 NAs
    if (total_rows < 200 || na_count > 3) {
      message("Skipping ", symbol, " due to ", na_count, " NAs or insufficient rows (", total_rows, ").")
      next
    } else {
      stock_data <- na.locf(stock_data, fromLast = FALSE)
    }
    
    close_prices <- Cl(stock_data)
    volume <- Vo(stock_data)
    
    # Guard: need at least 27 rows to compute prev_month (22) + last5
    N <- NROW(stock_data)
    if (N < 27) {
      message("Skipping ", symbol, " — not enough rows (need >= 27 for volume windows).")
      next
    }
    
    # MACD
    macd_data <- MACD(close_prices, nFast = 12, nSlow = 26, nSig = 9)
    macd_line <- macd_data[, "macd"]
    signal_line <- macd_data[, "signal"]
    
    # SMAs
    ma5   <- SMA(close_prices, n = 5)
    ma20  <- SMA(close_prices, n = 20)
    ma50  <- SMA(close_prices, n = 50)
    ma60  <- SMA(close_prices, n = 60)
    ma200 <- SMA(close_prices, n = 200)
    
    # Latest
    last_macd    <- as.numeric(last(macd_line))
    last_signal  <- as.numeric(last(signal_line))
    last_ma5     <- as.numeric(last(ma5))
    last_ma20    <- as.numeric(last(ma20))
    last_ma50    <- as.numeric(last(ma50))
    last_ma60    <- as.numeric(last(ma60))
    last_ma200   <- as.numeric(last(ma200))
    price_current<- as.numeric(last(close_prices))
    
    # A) MACD crossing
    macd_cross_signal <- if (!is.na(last_macd) && !is.na(last_signal) && last_macd > last_signal) 1 else 0
    
    # Volume spike ratio
    last5_avg <- mean(as.numeric(tail(volume, 5)), na.rm = TRUE)
    prev_month_avg <- mean(as.numeric(volume[(N - 22):(N - 5)]), na.rm = TRUE)
    volume_spike_ratio <- last5_avg / prev_month_avg
    
    # B) MA signals
    ma_signal     <- ifelse(last_ma20 > last_ma50, 0.5, 0)
    ma200_signal  <- ifelse(price_current > last_ma200, 0.5, 0)
    HighBull_signal <- ifelse(
      price_current > last_ma5 &&
        last_ma5 > last_ma20 &&
        last_ma20 > last_ma60 &&
        last_ma60 > last_ma200, 1, 0
    )
    
    # C) One-month return (22 trading days)
    if (NROW(close_prices) > 22) {
      one_month_return <- (as.numeric(last(close_prices)) /
                             as.numeric(lag(close_prices, 22)[NROW(close_prices)-22])) - 1
    } else {
      one_month_return <- NA_real_
    }
    
    # D) Initial score (add raw volume spike ratio exactly as before)
    score <- ma_signal + ma200_signal + HighBull_signal + macd_cross_signal + volume_spike_ratio
    
    results <- rbind(results, data.frame(
      Ticker              = symbol,
      MACD_Line           = round(last_macd, 4),
      Signal_Line         = round(last_signal, 4),
      MA5                 = round(last_ma5, 2),
      MA20                = round(last_ma20, 2),
      MA50                = round(last_ma50, 2),
      MA60                = round(last_ma60, 2),
      MA200               = round(last_ma200, 2),
      Price               = round(price_current, 2),
      MA_Signal           = ma_signal,
      MA200_Signal        = ma200_signal,
      HighBull            = HighBull_signal,
      MACD_Cross          = macd_cross_signal,
      Volume_Spike_Ratio  = round(volume_spike_ratio, 3),
      OneMonthReturn      = round(one_month_return, 3),
      ScreenScore         = score,
      stringsAsFactors    = FALSE
    ))
  }
  
  if (!nrow(results)) stop("No symbols passed initial screening.")
  
  # Sort after initial score
  results <- results[order(-results$ScreenScore), ]
  rownames(results) <- NULL
  
  # 3) Volatility Score (2020-01-01 to 2024-12-31)
  start_date_vol <- vol_from
  end_date_vol   <- vol_to
  
  monthly_volatility <- data.frame(
    Ticker             = character(),
    MeanVolatility     = numeric(),
    VarianceVolatility = numeric(),
    stringsAsFactors   = FALSE
  )
  
  for (symbol in results$Ticker) {
    stock_data <- tryCatch(
      getSymbols(symbol, src = "yahoo",
                 from = start_date_vol, to = end_date_vol,
                 auto.assign = FALSE),
      error = function(e) { message("Vol fail: ", symbol, " — ", e$message); return(NULL) }
    )
    if (is.null(stock_data)) next
    mv <- .monthly_vol_table(stock_data)
    monthly_volatility <- rbind(monthly_volatility, data.frame(
      Ticker = symbol,
      MeanVolatility = mv["mean_vol"],
      VarianceVolatility = mv["var_vol"],
      stringsAsFactors = FALSE
    ))
  }
  
  # Merge and compute VOL score = z(mean) - z(variance)
  if (nrow(monthly_volatility)) {
    results <- merge(results, monthly_volatility, by = "Ticker", all.x = TRUE)
    vol_score <- as.numeric(scale(results$MeanVolatility)) - as.numeric(scale(results$VarianceVolatility))
    results$Volatility_Score <- vol_score
    results$ScreenScore <- results$ScreenScore + ifelse(is.finite(results$Volatility_Score),
                                                        results$Volatility_Score, 0)
  }
  
  # 4) Concentration Score (TIR & Swing ratio by buckets)
  concentration_metrics <- data.frame(
    Ticker = character(),
    Avg_TIR = numeric(),
    Avg_Swing_Ratio = numeric(),
    stringsAsFactors = FALSE
  )
  
  for (symbol in results$Ticker) {
    ref_data <- tryCatch({
      getSymbols(symbol, src = "yahoo", from = "2020-01-01", to = "2024-12-31", auto.assign = FALSE)
    }, error = function(e) NULL)
    if (is.null(ref_data)) next
    
    ref_close <- Cl(ref_data)
    ref_vol   <- Vo(ref_data)
    approx_mcap <- as.numeric(last(ref_close)) * as.numeric(last(ref_vol))
    
    r3_4  <- .calcRatios(ref_data, 0.03, 0.04, approx_mcap)
    r4_5  <- .calcRatios(ref_data, 0.04, 0.05, approx_mcap)
    r5p   <- .calcRatios(ref_data, 0.05, Inf,   approx_mcap)
    
    avg_TIR <- mean(c(r3_4$ratio1, r4_5$ratio1, r5p$ratio1), na.rm = TRUE)
    avg_Swing_Ratio <- mean(c(r3_4$ratio2, r4_5$ratio2, r5p$ratio2), na.rm = TRUE)
    
    if (is.na(avg_TIR)) avg_TIR <- 0
    if (is.na(avg_Swing_Ratio)) avg_Swing_Ratio <- 0
    
    concentration_metrics <- rbind(concentration_metrics, data.frame(
      Ticker = symbol,
      Avg_TIR = avg_TIR,
      Avg_Swing_Ratio = avg_Swing_Ratio,
      stringsAsFactors = FALSE
    ))
  }
  
  if (nrow(concentration_metrics)) {
    # Standardize separately
    concentration_metrics$Standardized_TIR <- as.numeric(scale(concentration_metrics$Avg_TIR))
    concentration_metrics$Standardized_Swing_Ratio <- as.numeric(scale(concentration_metrics$Avg_Swing_Ratio))
    # Raw concentration score
    concentration_metrics$Raw_Concentration_Score <-
      (-1 * concentration_metrics$Standardized_TIR) + (1 * concentration_metrics$Standardized_Swing_Ratio)
    # Min–max scale to [0,1]
    rcs <- concentration_metrics$Raw_Concentration_Score
    rng <- range(rcs, na.rm = TRUE)
    if (is.finite(rng[1]) && is.finite(rng[2]) && (rng[2] - rng[1]) > 0) {
      concentration_metrics$Scaled_Concentration_Score <- (rcs - rng[1]) / (rng[2] - rng[1])
    } else {
      concentration_metrics$Scaled_Concentration_Score <- 0
    }
    
    # Merge and add to ScreenScore
    results <- merge(results, concentration_metrics[, c("Ticker", "Scaled_Concentration_Score")],
                     by = "Ticker", all.x = TRUE)
    results$ScreenScore <- results$ScreenScore +
      ifelse(is.finite(results$Scaled_Concentration_Score), results$Scaled_Concentration_Score, 0)
  }
  
  # Final sort and return table
  results <- results[order(-results$ScreenScore), ]
  rownames(results) <- NULL
  results
}