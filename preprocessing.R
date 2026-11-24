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
  sum(x < q[1] - 1.5*iqr | x > q[2] + 1.5*iqr)
}
sapply(df %>% select(-Timestamp), count_outliers)

df <- df %>%
  mutate(
    date    = as_date(Timestamp),
    hour    = hour(Timestamp),
    month   = month(Timestamp, label = TRUE),
    weekday = wday(Timestamp, label = TRUE, week_start = 1),
    day_type = factor(ifelse(wday(Timestamp, week_start = 1) >= 6,
                             "Weekend", "Weekday")),
    season  = factor(case_when(month(Timestamp) %in% c(12, 1, 2) ~ "Winter",
                               month(Timestamp) %in% 3:5 ~ "Spring",
                               TRUE ~ "Summer"),
                     levels = c("Winter", "Spring", "Summer"))
  )

daily <- df %>%
  group_by(date) %>%
  summarise(
    Global_active_power   = mean(Global_active_power),
    Global_reactive_power = mean(Global_reactive_power),
    Voltage               = mean(Voltage),
    Global_intensity      = mean(Global_intensity),
    Sub_metering_1 = sum(Sub_metering_1),
    Sub_metering_2 = sum(Sub_metering_2),
    Sub_metering_3 = sum(Sub_metering_3),
    .groups = "drop"
  )

glimpse(df)
glimpse(daily)