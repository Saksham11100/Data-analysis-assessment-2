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

df <- read_csv("household_electricity_consumption.csv")

glimpse(df)       
head(df)
summary(df)
colSums(is.na(df)) 



