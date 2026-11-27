library(tidyverse); library(car)
df <- readRDS("df_clean.rds")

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
  summarise(mean = mean(Global_active_power), sd = sd(Global_active_power), n = n())

a_season <- aov(Global_active_power ~ season, data = df)
summary(a_season)
TukeyHSD(a_season)
df %>% group_by(season) %>%
  summarise(mean = mean(Global_active_power), sd = sd(Global_active_power), n = n())

summary(aov(Global_active_power ~ factor(hour), data = df))
summary(aov(Global_active_power ~ month, data = df))

leveneTest(Global_active_power ~ day_type, data = df)
leveneTest(Global_active_power ~ season, data = df)
set.seed(123)
shapiro.test(sample(residuals(a_season), 5000))