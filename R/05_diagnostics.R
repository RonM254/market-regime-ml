# ============================================================
# Step 5: Diagnostics
# ============================================================
cm <- confusionMatrix(pred_class, test_scaled$MarketState)
cat("Accuracy:", round(cm$overall["Accuracy"], 4), "\n")

# 5.1 Confusion Heatmap
cm_df <- as.data.frame(table(Predicted = pred_class, Actual = test_scaled$MarketState))
ggplot(cm_df, aes(x = Actual, y = Predicted, fill = Freq)) +
  geom_tile(color = "white") +
  geom_text(aes(label = Freq), color = "white", size = 5, fontface = "bold") +
  scale_fill_gradient(low = "lightgreen", high = "darkgreen") +
  labs(title = paste("Confusion Matrix:", model_choice))

# 5.2 Variable Importance
var_imp <- varImp(model)
ggplot(var_imp, aes(x = reorder(Overall, Overall), y = Overall)) +
  geom_col(fill = "steelblue") + coord_flip() +
  labs(title = paste("Indicator Importance:", model_choice), x = "Feature", y = "Importance")

# 5.3 One-vs-Rest ROC curves
classes <- levels(market_df$MarketState)
roc_df <- do.call(rbind, lapply(classes, function(cl) {
  y_bin <- ifelse(test_scaled$MarketState == cl, 1, 0)
  r <- roc(y_bin, pred_prob[[cl]], quiet = TRUE)
  data.frame(fpr = 1 - r$specificities, tpr = r$sensitivities, Class = cl, AUC = as.numeric(auc(r)))
}))
ggplot(roc_df, aes(x = fpr, y = tpr, color = Class)) +
  geom_line(linewidth = 1) + geom_abline(linetype = "dashed", color = "grey50") +
  labs(title = "One-vs-Rest ROC Curves: Market State", x = "FPR", y = "TPR")
