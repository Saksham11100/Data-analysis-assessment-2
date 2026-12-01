library(tidyverse)    
library(lubridate)
library(forecast)
library(caret)
library(randomForest)
library(xgboost)
library(car)
library(imputeTS)
library(ggplot2)

set.seed(123)
dir.create("plots", showWarnings = FALSE)


df <- read_csv("household_electricity_consumption.csv", show_col_types = FALSE)

glimpse(df)
summary(df)
colSums(is.na(df))


df <- df %>% mutate(Timestamp = dmy_hm(Timestamp))
sum(is.na(df$Timestamp))
sum(duplicated(df$Timestamp))
table(diff(df$Timestamp))          
range(df$Timestamp)

sum(df$Global_active_power < 0)
sum(df$Global_reactive_power < 0)
sum(df$Global_intensity < 0)

df <- df %>%
  mutate(across(c(Global_active_power, Global_reactive_power, Global_intensity),
                ~ ifelse(.x < 0, NA, .x)))
colSums(is.na(df))

df <- df %>%
  mutate(across(c(Global_active_power, Global_reactive_power, Global_intensity),
                ~ na_interpolation(.x)))
colSums(is.na(df))

count_outliers <- function(x) {
  q <- quantile(x, c(.25, .75)); iqr <- q[2] - q[1]
  sum(x < q[1] - 1.5 * iqr | x > q[2] + 1.5 * iqr)
}
sapply(df %>% select(-Timestamp), count_outliers)

df <- df %>%
  mutate(
    date     = as_date(Timestamp),
    hour     = hour(Timestamp),
    month    = month(Timestamp, label = TRUE),
    weekday  = wday(Timestamp, label = TRUE, week_start = 1),
    day_type = factor(ifelse(wday(Timestamp, week_start = 1) >= 6,
                             "Weekend", "Weekday")),
    season   = factor(case_when(month(Timestamp) %in% c(12, 1, 2) ~ "Winter",
                                month(Timestamp) %in% 3:5 ~ "Spring",
                                TRUE ~ "Summer"),
                      levels = c("Winter", "Spring", "Summer"))
  )

df_raw <- df    

cap_iqr <- function(x) {
  q <- quantile(x, c(.25, .75)); iqr <- diff(q)
  pmin(pmax(x, q[1] - 1.5 * iqr), q[2] + 1.5 * iqr)
}
cont_vars <- c("Global_active_power", "Global_reactive_power",
               "Voltage", "Global_intensity")
df <- df %>% mutate(across(all_of(cont_vars), cap_iqr))
sapply(df %>% select(all_of(cont_vars)), count_outliers)   

daily <- df %>%
  group_by(date) %>%
  summarise(Global_active_power   = mean(Global_active_power),
            Global_reactive_power = mean(Global_reactive_power),
            Voltage               = mean(Voltage),
            Global_intensity      = mean(Global_intensity),
            Sub_metering_1 = sum(Sub_metering_1),
            Sub_metering_2 = sum(Sub_metering_2),
            Sub_metering_3 = sum(Sub_metering_3),
            .groups = "drop")

glimpse(df)
glimpse(daily)


num_vars <- c(cont_vars, "Sub_metering_1", "Sub_metering_2", "Sub_metering_3")

desc <- df %>%
  summarise(across(all_of(num_vars),
                   list(mean = mean, sd = sd, min = min,
                        median = median, max = max))) %>%
  pivot_longer(everything(),
               names_to = c("variable", ".value"),
               names_pattern = "(.*)_(mean|sd|min|median|max)")
print(desc, width = Inf)

round(cor(df %>% select(all_of(num_vars))), 2)

png("plots/01_pairs.png", width = 1200, height = 1200, res = 150)
pairs(df %>% select(all_of(num_vars)), pch = ".", cex = 2,
      main = "Pairwise scatter plots")
dev.off()

p2 <- ggplot(df, aes(Global_active_power)) +
  geom_histogram(bins = 40, fill = "steelblue", colour = "white") +
  labs(title = "Distribution of Global Active Power",
       x = "Global Active Power (kW)", y = "Count")
ggsave("plots/02_hist_gap.png", p2, width = 7, height = 5)

p3 <- ggplot(df, aes(Voltage, Global_active_power)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "red") +
  labs(title = "Global Active Power vs Voltage",
       x = "Voltage (V)", y = "Global Active Power (kW)")
ggsave("plots/03_gap_voltage.png", p3, width = 7, height = 5)

p4 <- ggplot(df, aes(Global_intensity, Global_active_power)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "red") +
  labs(title = "Global Active Power vs Global Intensity",
       x = "Global Intensity (A)", y = "Global Active Power (kW)")
ggsave("plots/04_gap_intensity.png", p4, width = 7, height = 5)

p5 <- ggplot(df, aes(day_type, Global_active_power, fill = day_type)) +
  geom_boxplot(show.legend = FALSE) +
  labs(title = "Global Active Power: Weekday vs Weekend",
       x = NULL, y = "Global Active Power (kW)")
ggsave("plots/05_box_daytype.png", p5, width = 6, height = 5)

print(p2); print(p3); print(p4); print(p5)


m_full <- lm(Global_active_power ~ Global_reactive_power + Voltage +
               Global_intensity + Sub_metering_1 + Sub_metering_2 +
               Sub_metering_3, data = df)
summary(m_full)
vif(m_full)
Anova(m_full, type = 2)

summary(lm(Global_active_power ~ Voltage, data = df))
summary(lm(Global_active_power ~ Global_intensity, data = df))

par(mfrow = c(2, 2)); plot(m_full); par(mfrow = c(1, 1))

a_day <- aov(Global_active_power ~ day_type, data = df)
summary(a_day)
df %>% group_by(day_type) %>%
  summarise(mean = mean(Global_active_power), sd = sd(Global_active_power),
            n = n())

a_season <- aov(Global_active_power ~ season, data = df)
summary(a_season)
TukeyHSD(a_season)
df %>% group_by(season) %>%
  summarise(mean = mean(Global_active_power), sd = sd(Global_active_power),
            n = n())

ss <- summary(a_season)[[1]][["Sum Sq"]]
ss[1] / sum(ss)

summary(aov(Global_active_power ~ factor(hour), data = df))
summary(aov(Global_active_power ~ month, data = df))

leveneTest(Global_active_power ~ day_type, data = df)
leveneTest(Global_active_power ~ season, data = df)
shapiro.test(residuals(a_season))      


ts_daily <- ts(daily$Global_active_power, frequency = 7)   

n <- length(ts_daily); h <- 28                              
train <- window(ts_daily,
                end = c(floor((n - h - 1) / 7) + 1, ((n - h - 1) %% 7) + 1))
test  <- window(ts_daily, start = time(ts_daily)[n - h + 1])

autoplot(ts_daily) + labs(title = "Daily mean Global Active Power",
                          x = "Week", y = "kW")

ndiffs(train)
ggAcf(train); ggPacf(train)

fit <- auto.arima(train, seasonal = TRUE, stepwise = FALSE,
                  approximation = FALSE)
summary(fit)
checkresiduals(fit)                  

fc <- forecast(fit, h = h)
autoplot(fc) + autolayer(test, series = "Actual")

rmse <- sqrt(mean((test - fc$mean)^2))
mae  <- mean(abs(test - fc$mean))
r2   <- 1 - sum((test - fc$mean)^2) / sum((test - mean(test))^2)
c(RMSE = rmse, MAE = mae, R2 = r2)

bench <- meanf(train, h = h)
sqrt(mean((test - bench$mean)^2))

candidates <- list(
  "ARIMA(0,0,0)"           = Arima(train, order = c(0, 0, 0)),
  "ARIMA(1,0,0)"           = Arima(train, order = c(1, 0, 0)),
  "ARIMA(1,0,1)"           = Arima(train, order = c(1, 0, 1)),
  "ARIMA(0,0,0)(1,0,0)[7]" = Arima(train, order = c(0, 0, 0),
                                   seasonal = c(1, 0, 0))
)
arima_compare <- map_dfr(candidates, function(m) {
  f <- forecast(m, h = h)
  tibble(AIC  = AIC(m), BIC = BIC(m),
         RMSE = sqrt(mean((test - f$mean)^2)),
         MAE  = mean(abs(test - f$mean)),
         R2   = 1 - sum((test - f$mean)^2) / sum((test - mean(test))^2))
}, .id = "Model")
arima_compare


set.seed(123)

ml <- df %>%
  transmute(Global_active_power, Global_reactive_power, Voltage,
            Global_intensity, Sub_metering_1, Sub_metering_2, Sub_metering_3,
            hour       = hour,
            is_weekend = as.integer(day_type == "Weekend"),
            month_num  = as.integer(month))

n_ml  <- nrow(ml)
split <- floor(0.8 * n_ml)
train <- ml[1:split, ]
test  <- ml[(split + 1):n_ml, ]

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

reg_models  <- list(Linear = lm_fit, RandomForest = rf_fit, XGBoost = xgb_fit)
reg_results <- map_dfr(reg_models, function(m) {
  as.list(postResample(predict(m, test), test$Global_active_power))
}, .id = "Model")
reg_results

sqrt(mean((test$Global_active_power - mean(train$Global_active_power))^2))

cut_value <- median(train$Global_active_power)
make_class <- function(d) {
  d %>%
    mutate(level = factor(ifelse(Global_active_power > cut_value,
                                 "High", "Low"),
                          levels = c("Low", "High"))) %>%
    select(-Global_active_power)
}
train_c <- make_class(train)
test_c  <- make_class(test)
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
  clf_results[[nm]] <- tibble(Model     = nm,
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
print(p_roc)


norm100 <- function(x) 100 * x / max(x)

get_imp <- function(model, name) {
  varImp(model)$importance %>%
    rownames_to_column("Variable") %>%
    transmute(Variable, !!name := norm100(Overall))
}

imp_lm  <- get_imp(lm_fit,  "Linear")
imp_rf  <- get_imp(rf_fit,  "RandomForest")
imp_xgb <- get_imp(xgb_fit, "XGBoost")

m_all   <- lm(Global_active_power ~ ., data = ml)
aov_tab <- Anova(m_all, type = 2)
imp_aov <- tibble(Variable = rownames(aov_tab)[-nrow(aov_tab)],
                  F_value  = aov_tab$`F value`[-nrow(aov_tab)],
                  p_value  = aov_tab$`Pr(>F)`[-nrow(aov_tab)]) %>%
  mutate(ANOVA_F = norm100(F_value)) %>%
  select(Variable, ANOVA_F, p_value)

imp_all <- imp_aov %>%
  left_join(imp_lm,  by = "Variable") %>%
  left_join(imp_rf,  by = "Variable") %>%
  left_join(imp_xgb, by = "Variable")

rank_cols <- c("ANOVA_F", "Linear", "RandomForest", "XGBoost")
ranks <- imp_all %>%
  mutate(across(all_of(rank_cols), ~ rank(-.x), .names = "rank_{.col}")) %>%
  mutate(mean_rank = rowMeans(across(starts_with("rank_")))) %>%
  arrange(mean_rank)
print(ranks, width = Inf)

imp_long <- imp_all %>%
  select(-p_value) %>%
  pivot_longer(-Variable, names_to = "Method", values_to = "Importance")
p_imp <- ggplot(imp_long,
                aes(reorder(Variable, Importance), Importance, fill = Method)) +
  geom_col(position = "dodge") +
  coord_flip() +
  labs(title = "Variable importance across methods (scaled 0-100)",
       x = NULL, y = "Relative importance")
ggsave("plots/07_variable_importance.png", p_imp, width = 8, height = 5)
print(p_imp)

