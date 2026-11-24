Data analysis assessment 2: Household Electricity Consumption Analysis
Analysis of hourly household electricity consumption records (January to June 2023) for the EcoGrid Solutions case study, including a predictive model for Global Active Power.
Dataset: household_electricity_consumption.csv

Development environment:
IDE: RStudio
Language: R 4.6.2
Format: R scripts (.R) in an RStudio project 

Libraries used: tidyverse, lubridate, forecast, caret, randomForest, xgboost, car, imputeTS, ggplot2
Other tools: Git and GitHub, Microsoft Word
Requirements: R 4.6+ and the packages listed above

Install using:
r
install.packages(c("tidyverse", "lubridate", "forecast", "caret",
                   "randomForest", "xgboost", "car", "imputeTS"))
                   
How to run:
Download household_electricity_consumption.csv from Moodle and place it in the project folder.
Open Data-analysis-assessment-2.Rproj in RStudio.
Run the scripts in order or run main_analysis.R from top to bottom.

Development steps:
1. Project setup, package installation and data loading
2. Data pre-processing 
3. Hourly and daily aggregation with time features 
4. Exploratory data analysis and visualisation
5. Regression and ANOVA 
6. ARIMA forecasting and evaluation 
7. Machine learning models and model comparison
8. Variable importance analysis and ethical considerations
9. Report writing, testing and final checks

By: Saksham Gurung(2506241)
