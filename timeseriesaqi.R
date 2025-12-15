library(tidyverse)
library(lubridate)
library(forecast)
library(ggplot2)


aqi <- read_csv("data\16_air_quality_prediction.csv")
aqi$date <- as.Date(aqi$date)
aqi_city <- aqi %>%
  filter(location == "Istanbul") %>%
  arrange(date)

ggplot(aqi_city, aes(date,predicted_aqi)) + geom_line() + geom_smooth()



aqi_ts <- ts(aqi_city$predicted_aqi, frequency = 7)


autoplot(aqi_ts)


aqi_lagged <- aqi_city %>%
  arrange(date) %>%
  mutate(
    aqi_lag1  = lag(predicted_aqi, 1),
    aqi_lag7  = lag(predicted_aqi, 7),
    aqi_lag14 = lag(predicted_aqi, 14)
  ) %>%
  drop_na()

train_data <- aqi_lagged[1:(nrow(aqi_lagged) - 14), ]
test_data  <- aqi_lagged[(nrow(aqi_lagged) - 13):nrow(aqi_lagged), ]

train_ts <- ts(train_data$predicted_aqi, frequency = 7)

fit_arima <- auto.arima(
  train_ts,
  seasonal = FALSE
)

forecast_arima <- forecast(fit_arima, h = 14)
autoplot(forecast_arima)

accuracy(forecast_arima, test_data$predicted_aqi)


h <- 14
aqi_train_df <- aqi_city[1:(nrow(aqi_city) - h), ]
aqi_test_df  <- aqi_city[(nrow(aqi_city) - h + 1):nrow(aqi_city), ]

aqi_train_ts <- ts(
  aqi_train_df$predicted_aqi,
  frequency = 7
)

xreg_train <- as.matrix(
  aqi_train_df[, c("pm2.5", "pm10", "temperature")]
)

xreg_test <- as.matrix(
  aqi_test_df[, c("pm2.5", "pm10", "temperature")]
)

fit_arimax <- auto.arima(
  aqi_train_ts,
  xreg = xreg_train,
  seasonal = FALSE
)

fc_arimax <- forecast(
  fit_arimax,
  xreg = xreg_test,
  h = h
)

accuracy(fc_arimax, aqi_test_df$predicted_aqi)





fc_values <- as.numeric(fc_arimax$mean)


plot_df <- data.frame(
  date = aqi_test_df$date,
  actual = aqi_test_df$predicted_aqi,
  predicted = fc_values
)

ggplot(plot_df, aes(x = date)) +
  geom_line(aes(y = actual, color = "Actual AQI"), size = 1) +
  geom_line(aes(y = predicted, color = "Predicted AQI"), size = 1) +
  labs(title = "ARIMAX: Actual vs Predicted AQI",
       x = "Date",
       y = "AQI") +
  scale_color_manual(values = c("Actual AQI" = "blue", "Predicted AQI" = "red"))

