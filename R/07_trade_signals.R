# ============================================================
# Step 7: Practical Use — Trade Signal Generation
# ============================================================

# 7.1 A reusable prediction function for new market data
generate_trade_signal <- function(new_market_data, preproc_obj, model_obj) {
  new_market_data <- add_features(new_market_data)
  x <- predict(preproc_obj, new_market_data[, predictors_fe])
  probs <- as.data.frame(predict(model_obj, x, type = "prob"))
  
  # Determine action
  probs$PredictedState <- apply(probs, 1, function(p) names(which.max(p)))
  probs$TradeAction <- ifelse(probs$PredictedState == "Down", "SHORT", 
                              ifelse(probs$PredictedState == "Up", "LONG", "HOLD"))
  return(probs)
}

# Test it: Simulate today's market data fetched from IBKR
todays_market_snapshot <- data.frame(
  RSI = 55, MACD = 1.2, ATR_Vol = 1.4, Volume_Chg = 15, Yield_Spread = 1.6, VIX = 16
)
cat("\n--- Today's Trade Signal ---\n")
print(generate_trade_signal(todays_market_snapshot, preproc, model))

# 7.2 Export test predictions
out <- data.frame(actual = test_scaled$MarketState, predicted = pred_class, pred_prob)
write.csv(out, "market_regime_test_predictions.csv", row.names = FALSE)

# 7.3 Save model artifacts for production deployment (e.g., an automated trading bot)
saveRDS(model,   "market_regime_rf_model.rds")
saveRDS(preproc, "market_regime_preproc.rds")
saveRDS(predictors_fe, "market_regime_predictors.rds")