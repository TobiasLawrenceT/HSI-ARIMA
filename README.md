# HSI-ARIMA: Turning Point Forecasting for Hong Kong Stocks  

**HSI-ARIMA** is an end-to-end R workflow for **screening and forecasting Hong Kong–listed equities**.  
It combines **technical screening, volatility/concentration metrics, and ARIMA-based turning-point prediction** to support tactical trading strategies (e.g., 1-month holding periods).  

Although developed for Hong Kong stocks, the framework is **generalizable to any equity universe**.  

---

## 🔑 Workflow Overview  

### **1. Stock Screening**  
- **Start universe**: e.g. `data/initial_list.csv` (HKEX tickers).  
- **Run**: `scripts/01_make_screening_table.R`  
- **Pipeline**:  
  - Downloads 2 years of OHLCV data from Yahoo Finance.  
  - Computes **technical scores**:  
    - Moving averages alignment (`short > medium > long`).  
    - MACD crossovers.  
    - Volume spikes as accumulation signals.  
  - Adds **volatility score**: consistent mean returns rewarded, unstable variance penalized.  
  - Adds **concentration score**: based on trading intensity & swing ratios (ease of moving price).  
- **Output**: Ranked candidates (`output/screening_results.csv`).  
- **Next step**: Select top-ranked stocks (e.g. Top 10) as tactical trade candidates.  

---

### **2. Ground-Truth Labeling**  
Each candidate requires a labeled CSV with:  
- `Date, Close, peak, bottom, days_bwt, price_bwt`  
  - **days_bwt** = days between consecutive peaks/bottoms.  
  - **price_bwt** = % change between peaks/bottoms.  

These labels allow ARIMA to model **structural breaks** (reversals) instead of raw prices.  

---

### **3. Turning-Point ARIMA**  
- **Run**: `scripts/02_run_tp_models.R`  
- **Steps**:  
  1. Load labeled CSV (e.g. `data/1070.csv`).  
  2. Split train/validation (default 85/15, or calendar cut).  
  3. Run diagnostics:  
     - Augmented Dickey–Fuller (ADF) test.  
     - ACF / PACF plots for ARIMA order hints.  
  4. Enumerate candidate ARIMA(p,d,q) models, ranked by AIC, BIC, Ljung-Box.  
  5. **Recursive validation** (walk-forward) for robustness.  
  6. Report best models for:  
     - `days_bwt` (timing between peaks/bottoms).  
     - `price_bwt` (signed price change).  
     - `abs(price_bwt)` (magnitude, avoids sign distortion).  
  7. Refit chosen models on full dataset and generate **multi-step forecasts** (next 3 turning points).  

---

## 🧠 Why Turning Points?  
Instead of predicting **absolute prices**, the focus is on **when** reversals occur and **how large** the move will be.  
- Fits **tactical trading horizons** (e.g. 1-month entry/exit).  
- Captures **market logic** (support/resistance, sector drift).  
- Avoids pitfalls of raw regression on noisy price levels.  

---

## 📊 Example: TCL Electronics (1070.HK)  
- **Best models**:  
  - Days between: `ARIMA(0,1,2)`  
  - Price between: `ARIMA(1,0,1)`  
- **Forecast (31 March 2025)**:  
  - Last bottom: **21 Mar 2025** at **HK$7.84**  
  - Next peak: **7 Apr 2025** with ~**22% upside** to **HK$9.58**  
  - Outlook: Minor correction mid-April, then uptrend into May.  

---

## ⚙️ Repo Structure  

	HSI-ARIMA/
	├── data/                # Input CSVs (initial list, labeled stocks)
	├── R/                   # Core functions (screening, ARIMA helpers)
	├── scripts/             # Entry points
	│   ├── 01_make_screening_table.R
	│   └── 02_run_tp_models.R
	├── output/              # Generated results (tables, forecasts)
	├── figs/                # Diagnostic plots (ACF, PACF, residuals)
	└── README.md

## 🚀 Getting Started  
1. Clone repo & open in RStudio.
2. Install dependencies:
	> install.packages(c("forecast","ggplot2","tseries","quantmod"))
3. Run screening:
	> source("scripts/01_make_screening_table.R")
4. Choose a candidate (e.g., 1070.HK) and run ARIMA:
	> source("scripts/02_run_tp_models.R")

## 📌 Key Takeaways
- Pipeline bridges technical signals and time-series modeling.
- Recursive validation ensures robustness (not just in-sample fit).
- Turning-point framing is more aligned with trading strategies than raw regression.
- Modular design lets you swap tickers, redefine candidate sets, or extend loss functions easily.
