
# ============================================================
# Step 1: Data Fetching — IBKR Historical Market Data
# ============================================================
# In production: reqHistoricalData() from IBrokers -> compute indicators
fetch_ib_market_data <- function(n = 2500, seed = 42) {
  set.seed(seed)
  
  # Simulated technical indicators derived from IBKR OHLCV data
  RSI          <- pmin(pmax(rnorm(n, 50, 15), 0), 100)
  MACD         <- rnorm(n, 0, 2)
  ATR_Vol      <- pmin(pmax(rnorm(n, 1.5, 0.5), 0.2), 5)    # Volatility
  Volume_Chg   <- rnorm(n, 0, 50)                           # % Volume Change
  Yield_Spread <- rnorm(n, 1.5, 0.5)                        # Macro indicator
  VIX          <- pmin(pmax(rnorm(n, 18, 6), 9), 50)        # Market Fear
  
  # Hidden logic to create realistic market regimes
  score_down  <-  0.8 + 0.04 * VIX - 0.03 * RSI - 0.5 * MACD + 0.1 * ATR_Vol
  score_flat  <-  1.2 - 0.02 * VIX + 0.01 * RSI - 0.1 * MACD - 0.02 * ATR_Vol
  score_up    <-  0.9 - 0.01 * VIX + 0.04 * RSI + 0.6 * MACD - 0.05 * ATR_Vol
  
  scores     <- cbind(score_down, score_flat, score_up)
  exp_scores <- exp(scores - apply(scores, 1, max))
  probs      <- exp_scores / rowSums(exp_scores)
  
  classes <- c("Down", "Flat", "Up")
  MarketState <- apply(probs, 1, function(p) sample(classes, 1, prob = p))
  
  data.frame(RSI, MACD, ATR_Vol, Volume_Chg, Yield_Spread, VIX,
             MarketState = factor(MarketState, levels = classes))
}

# Fetch the dataset
market_df <- fetch_ib_market_data()
head(market_df)
table(market_df$MarketState)


saveRDS(market_df, "data/market_regime_ml.rds")