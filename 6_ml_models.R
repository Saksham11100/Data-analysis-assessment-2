library(tidyverse); library(caret); library(randomForest); library(xgboost)
set.seed(123)

ml <- df %>%
  transmute(Global_active_power, Global_reactive_power, Voltage,
            Global_intensity, Sub_metering_1, Sub_metering_2, Sub_metering_3,
            hour       = hour,
            is_weekend = as.integer(day_type == "Weekend"),
            month_num  = as.integer(month))

n <- nrow(ml); cut <- floor(0.8 * n)
train <- ml[1:cut, ];  test <- ml[(cut + 1):n, ]

ctrl     <- trainControl(method = "cv", number = 5)
xgb_grid <- expand.grid(nrounds = c(50, 100), max_depth = c(2, 3),
                        eta = c(0.05, 0.1), gamma = 0,
                        colsample_bytree = 0.8, min_child_weight = 1,
                        subsample = 0.8)

lm_fit  <- train(Global_active_power ~ ., data = train, method = "lm",
                 trControl = ctrl)
rf_fit  <- train(Global_active_power ~ ., data = train, method = "rf",
                 trControl = ctrl, tuneGrid = expand.grid(mtry = c(2, 4, 6)),
                 ntree = 200, importance = TRUE)
xgb_fit <- train(Global_active_power ~ ., data = train, method = "xgbTree",
                 trControl = ctrl, tuneGrid = xgb_grid, verbosity = 0)

reg_models <- list(Linear = lm_fit, RandomForest = rf_fit, XGBoost = xgb_fit)

reg_results <- map_dfr(reg_models, function(m) {
  as.list(postResample(predict(m, test), test$Global_active_power))
}, .id = "Model")
reg_results

sqrt(mean((test$Global_active_power - mean(train$Global_active_power))^2))

cut_value <- median(train$Global_active_power)
make_class <- function(d) {
  d %>% mutate(level = factor(ifelse(Global_active_power > cut_value,
                                     "High", "Low"),
                              levels = c("Low", "High"))) %>%
    select(-Global_active_power)
}
train_c <- make_class(train);  test_c <- make_class(test)
table(train_c$level); table(test_c$level)

ctrl_c <- trainControl(method = "cv", number = 5, classProbs = TRUE)

glm_c <- train(level ~ ., data = train_c, method = "glm", family = "binomial",
               trControl = ctrl_c)
rf_c  <- train(level ~ ., data = train_c, method = "rf", trControl = ctrl_c,
               tuneGrid = expand.grid(mtry = c(2, 4, 6)), ntree = 200)
xgb_c <- train(level ~ ., data = train_c, method = "xgbTree",
               trControl = ctrl_c, tuneGrid = xgb_grid, verbosity = 0)

clf_models <- list(Logistic = glm_c, RandomForest = rf_c, XGBoost = xgb_c)

roc_auc <- function(truth, p_high) {
  th  <- sort(unique(c(0, p_high, 1)), decreasing = TRUE)
  tpr <- sapply(th, function(t) mean(p_high[truth == "High"] >= t))
  fpr <- sapply(th, function(t) mean(p_high[truth == "Low"]  >= t))
  auc <- sum(diff(fpr) * (head(tpr, -1) + tail(tpr, -1)) / 2)
  list(fpr = fpr, tpr = tpr, auc = auc)
}

clf_results <- list(); roc_curves <- list()
for (nm in names(clf_models)) {
  m    <- clf_models[[nm]]
  pred <- predict(m, test_c)
  prob <- predict(m, test_c, type = "prob")[, "High"]
  cm   <- confusionMatrix(pred, test_c$level, positive = "High")
  r    <- roc_auc(test_c$level, prob)
  clf_results[[nm]] <- tibble(Model = nm,
                              Accuracy  = cm$overall["Accuracy"],
                              Precision = cm$byClass["Pos Pred Value"],
                              Recall    = cm$byClass["Sensitivity"],
                              AUC       = r$auc)
  roc_curves[[nm]] <- tibble(Model = nm, FPR = r$fpr, TPR = r$tpr)
}
clf_results <- bind_rows(clf_results)
clf_results

roc_df <- bind_rows(roc_curves)
p_roc <- ggplot(roc_df, aes(FPR, TPR, colour = Model)) +
  geom_line(linewidth = 1) +
  geom_abline(linetype = "dashed") +
  labs(title = "ROC curves: High vs Low consumption",
       x = "False positive rate", y = "True positive rate")
ggsave("plots/06_roc_curves.png", p_roc, width = 7, height = 5)
p_roc