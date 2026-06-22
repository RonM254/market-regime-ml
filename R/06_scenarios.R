# ============================================================
# Step 6: Scenario Analysis — Investment Allocation
# ============================================================
scenarios <- data.frame(
  RSI          = c(75, 45, 25),
  MACD         = c(3.5, 0.5, -4.0),
  ATR_Vol      = c(1.2, 0.8, 3.5),
  Volume_Chg   = c(80, 10, 150),
  Yield_Spread = c(1.2, 1.5, 2.5),
  VIX          = c(12, 18, 45),
  row.names    = c("Bull Rally", "Sideways/Flat", "Bear Crash")
)

# Apply feature engineering & scaling
scenarios$Momentum_Index <- scenarios$RSI * scenarios$MACD
scenarios_scaled <- predict(preproc, scenarios[, predictors_fe])

scenario_prob <- as.data.frame(predict(model, scenarios_scaled, type = "prob"))
rownames(scenario_prob) <- rownames(scenarios)

# Map predictions to Investment Actions
action_map <- c("Down" = "SHORT / BUY PUTS", "Flat" = "HOLD CASH", "Up" = "LONG / BUY CALLS")
scenario_prob$Action <- action_map[apply(scenario_prob, 1, function(x) names(which.max(x)))]
print(scenario_prob)

# Plot scenario probabilities
scenario_prob$Scenario <- rownames(scenario_prob)
scenario_long <- pivot_longer(scenario_prob, -c(Scenario, Action), names_to = "MarketState", values_to = "Probability")
ggplot(scenario_long, aes(x = Scenario, y = Probability, fill = MarketState)) +
  geom_col(position = "dodge") +
  labs(title = "Scenario-Based Market State Probabilities")