# ============================================================
# Step 3: Feature Engineering
# ============================================================
set.seed(123)
train_idx <- createDataPartition(market_df[[target]], p = 0.7, list = FALSE)
train_df  <- market_df[ train_idx, ]
test_df   <- market_df[-train_idx, ]

# 3.1 Add engineered feature: Momentum & Volatility Adjusted Score
add_features <- function(df) {
  df$Momentum_Index <- df$RSI * df$MACD
  df
}
train_df <- add_features(train_df)
test_df  <- add_features(test_df)
predictors_fe <- c(predictors, "Momentum_Index")

# 3.2 Standardize using training distribution only
preproc <- preProcess(train_df[, predictors_fe], method = c("center", "scale"))
x_train <- predict(preproc, train_df[, predictors_fe])
x_test  <- predict(preproc, test_df[,  predictors_fe])

train_scaled <- cbind(x_train, MarketState = train_df[[target]])
test_scaled  <- cbind(x_test,  MarketState = test_df[[target]])

train_scaled$MarketState <- factor(train_scaled$MarketState, levels = levels(market_df$MarketState))
test_scaled$MarketState  <- factor(test_scaled$MarketState,  levels = levels(market_df$MarketState))