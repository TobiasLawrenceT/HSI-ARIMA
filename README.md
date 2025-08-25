```text
# HSI-ARIMA: Turning Point Forecasting for Hong Kong Stocks

This repository contains a full R workflow for screening and forecasting Hong Kong-listed stocks using a combination of technical filters, volatility & concentration metrics, and ARIMA turning-point prediction.

It was developed as part of a research project on tactical stock selection (e.g., 1-month holding strategies), but the framework is generalizable to any equity universe.

🔑 Project Flow
1. Stock Screening
	~ Start from a broad list (e.g., data/initial_list.csv of HKEX tickers).
	~ Run scripts/01_make_screening_table.R, which:
	  - Downloads 2 years of OHLCV data via Yahoo Finance.
	  - Computes a technical score:
	    a. Moving averages alignment (short > medium > long)
	    b. MACD crossovers
	    c. Volume spikes as accumulation signals
		- Adds a volatility score: rewards consistent high mean returns, penalizes unstable variance.
	  - Adds a concentration score: based on trading intensity & swing ratios (less capital required to move price).
	~ Produces a ranked CSV of candidates (output/screening_results.csv).
 	~ We can pick the top few candidates (e.g. top 10) that are prime for a pump.

2. Ground-Truth Labels
	~ For each candidate stock:
 		- A CSV with columns (Date, Close, peak, bottom, days_bwt, price_bwt) needs to be prepared manually.
 		- days_bwt = days between consecutive peaks/bottoms.
 		- price_bwt = percentage change between peaks/bottoms.
 		- These labels allow ARIMA to model structural breaks (trend reversals) rather than raw price.

3. Turning-Point ARIMA
	~ Run scripts/02_run_tp_models.R, which:
 		a. Loads the labeled CSV (e.g., data/1070.csv).
 		b. Splits into train/validation (default 85/15, or set a calendar cut).
 		c. Performs diagnostics:
 			- Augmented Dickey–Fuller (ADF) test for stationarity.
 			- ACF / PACF plots for ARIMA order hints.
 		d. Enumerates candidate ARIMA(p,d,q) models, ranked by AIC, BIC, and Ljung-Box residual tests. (manual override is possible based on judgement)
 		e. Validates recursively: retraining sequentially with new validation points to mimic walk-forward forecasting.
 		f. Reports the best models for:
 			- days_bwt (timing between peaks/bottoms)
 			- price_bwt (signed price change)
 			- abs(price_bwt) (magnitude, when differencing would distort signs)
 		g. Fits chosen models on combined train+validation and generates 3-step ahead forecasts (next turning points).


🧠 Why Turning Points?

Instead of forecasting exact prices, the pipeline predicts when the next reversal (peak/bottom) occurs and the expected magnitude.
This is particularly useful for tactical strategies like 1-month holds, where timing entries/exits matters more than point forecasts.

📊 Example: TCL Electronics (1070.HK)
	~ Best models:
		- Days between: ARIMA(0,1,2)
		- Price between: ARIMA(1,0,1)
	~ Forecast(at 31 March 2025):
		- Last bottom: March 21, 2025 at HK$7.84
		- Next peak: April 7, 2025 with ~22% upside to HK$9.58
Expected minor correction mid-April, then sustained uptrend into May.

This illustrates how the workflow combines quantitative modeling (ARIMA validation) with market logic (support/resistance, earnings drift, sector risks).

⚙️ Repo Structure

	HSI-ARIMA/
	├── data/                # Input CSVs (initial list, labeled stocks)
	├── R/                   # Core functions (screening, ARIMA helpers)
	├── scripts/             # Entry points
	│   ├── 01_make_screening_table.R
	│   └── 02_run_tp_models.R
	├── output/              # Generated results (tables, forecasts)
	├── figs/                # Diagnostic plots (ACF, PACF, residuals)
	└── README.md

🚀 Getting Started
1. Clone repo & open in RStudio.
2. Install dependencies:
	> install.packages(c("forecast","ggplot2","tseries","quantmod"))
3. Run screening:
	> source("scripts/01_make_screening_table.R")
4. Choose a candidate (e.g., 1070.HK) and run ARIMA:
	> source("scripts/02_run_tp_models.R")

📌 Key Takeaways
~ Pipeline bridges technical signals and time-series modeling.
~ Recursive validation ensures robustness (not just in-sample fit).
~ Turning-point framing is more aligned with trading strategies than raw regression.
~ Modular design lets you swap tickers, redefine candidate sets, or extend loss functions easily.
```
