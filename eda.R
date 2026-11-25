df_raw <- df

cap_iqr <- function(x) {
  q <- quantile(x, c(.25, .75)); iqr <- diff(q)
  pmin(pmax(x, q[1] - 1.5*iqr), q[2] + 1.5*iqr)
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

dir.create("plots", showWarnings = FALSE)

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
  geom_smooth(method = "lm", colour = "red") +
  labs(title = "Global Active Power vs Voltage",
       x = "Voltage (V)", y = "Global Active Power (kW)")
ggsave("plots/03_gap_voltage.png", p3, width = 7, height = 5)

p4 <- ggplot(df, aes(Global_intensity, Global_active_power)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "lm", colour = "red") +
  labs(title = "Global Active Power vs Global Intensity",
       x = "Global Intensity (A)", y = "Global Active Power (kW)")
ggsave("plots/04_gap_intensity.png", p4, width = 7, height = 5)

p5 <- ggplot(df, aes(day_type, Global_active_power, fill = day_type)) +
  geom_boxplot(show.legend = FALSE) +
  labs(title = "Global Active Power: Weekday vs Weekend",
       x = NULL, y = "Global Active Power (kW)")
ggsave("plots/05_box_daytype.png", p5, width = 6, height = 5)

p2; p3; p4; p5   