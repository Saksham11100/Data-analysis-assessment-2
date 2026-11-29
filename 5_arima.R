library(tidyverse); library(forecast)

ts_daily <- ts(daily$Global_active_power, frequency = 7)   

n <- length(ts_daily); h <- 28
train <- window(ts_daily, end = c(floor((n - h - 1) / 7) + 1, ((n - h - 1) %% 7) + 1))
test  <- window(ts_daily, start = time(ts_daily)[n - h + 1])

autoplot(ts_daily) + labs(title = "Daily mean Global Active Power",
                          x = "Week", y = "kW")

ndiffs(train)
ggAcf(train); ggPacf(train)

fit <- auto.arima(train, seasonal = TRUE, stepwise = FALSE, approximation = FALSE)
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
  "ARIMA(0,0,0)"        = Arima(train, order = c(0,0,0)),
  "ARIMA(1,0,0)"        = Arima(train, order = c(1,0,0)),
  "ARIMA(1,0,1)"        = Arima(train, order = c(1,0,1)),
  "ARIMA(0,0,0)(1,0,0)[7]" = Arima(train, order = c(0,0,0), seasonal = c(1,0,0))
)
map_dfr(candidates, function(m) {
  f <- forecast(m, h = h)
  tibble(AIC = AIC(m), BIC = BIC(m),
         RMSE = sqrt(mean((test - f$mean)^2)),
         MAE  = mean(abs(test - f$mean)),
         R2   = 1 - sum((test - f$mean)^2) / sum((test - mean(test))^2))
}, .id = "Model")