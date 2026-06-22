# ============================================================
# Step 4: Flexible Modeling
# ============================================================
train_ctrl <- trainControl(method = "cv", number = 5, classProbs = TRUE, 
                           summaryFunction = multiClassSummary)

model_choice <- "rf" # "multinom", "xgbTree", "svmRadial"
cat("Training model:", model_choice, "...\n")

set.seed(GLOBAL_SEED)
model <- train(MarketState ~ ., data = train_scaled, 
               method = model_choice, trControl = train_ctrl, metric = "Accuracy")

pred_class <- predict(model, newdata = test_scaled)
pred_prob  <- as.data.frame(predict(model, newdata = test_scaled, type = "prob"))