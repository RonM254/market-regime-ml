# 02_eda.R
# Exploratory data analysis placeholders

# ============================================================
# Step 2: EDA — Market Regimes & Indicator Distributions
# ============================================================
target     <- "MarketState"
predictors <- setdiff(names(market_df), target)

# 2.1 Market Regime Distribution
ggplot(market_df, aes(x = .data[[target]], fill = .data[[target]])) +
  geom_bar() +
  labs(title = "Market Regime Distribution", y = "Trading Days") +
  theme(legend.position = "none")

# 2.2 Histograms for indicators
plot_hist <- function(df, var, fill = "darkgreen") {
  ggplot(df, aes(x = .data[[var]])) +
    geom_histogram(bins = 30, fill = fill, color = "white") +
    labs(title = paste("Histogram of", var))
}
grid.arrange(grobs = lapply(predictors, plot_hist, df = market_df), ncol = 2)

# 2.3 Boxplots grouped by Market State
plot_box <- function(df, xvar, yvar) {
  ggplot(df, aes(x = .data[[xvar]], y = .data[[yvar]], fill = .data[[xvar]])) +
    geom_boxplot() +
    labs(title = paste(yvar, "by", xvar), x = xvar, y = yvar)
}
grid.arrange(grobs = lapply(predictors, function(v) plot_box(market_df, target, v)), ncol = 2)

# 2.4 Correlation Heatmap
corrplot(cor(market_df[, predictors]), method = "color", type = "upper", addCoef.col = "black")