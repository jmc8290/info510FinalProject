#INFO 510 James Christensen & Graham Gordon
#Data Cleaning and Preprocessing
#April 20, 2026

library(tidyverse)
library(lubridate)
library(janitor)

raw_data <- read.csv('./data/rawData.csv')

#First, converting date into a lubridate object
processed_data <- raw_data %>% 
  mutate(Date = ymd(Date))

#Next, one hot encoding the sector column
processed_data <- processed_data %>% 
  mutate(value = 1) %>% 
  pivot_wider(names_from = Sector, values_from = value, values_fill = 0)

#Now cleans up the names of the columns using janitor package
processed_data <- clean_names(processed_data)

#To see if standardized data performs better, we make a new dataset with standardized numerical columns
processed_data_standardized <- processed_data %>% 
  mutate(open_price = scale(open_price)) %>% 
  mutate(close_price = scale(close_price)) %>% 
  mutate(high_price = scale(high_price)) %>% 
  mutate(low_price = scale(low_price)) %>% 
  mutate(volume_traded = scale(volume_traded)) %>% 
  mutate(market_cap = scale(market_cap)) %>% 
  mutate(pe_ratio = scale(pe_ratio)) %>% 
  mutate(dividend_yield = scale(dividend_yield)) %>% 
  mutate(eps = scale(eps)) %>% 
  mutate(x52_week_high = scale(x52_week_high)) %>% 
  mutate(x52_week_low = scale(x52_week_low))

#For clustered data, we are interested in seeing individual stocks, not necessarily over time
#Whereas for regression, we want to see how stocks perform overtime

#Finalizing regression data by dropping the ticker column
regression_data <- processed_data %>% 
  select(-ticker)

regression_data_standard <- processed_data_standardized %>% 
  select(-ticker)

#write.csv(regression_data, 'regression_data.csv')
#write.csv(regression_data_standard, 'regression_data_standard.csv')


#Now clustered data needs to have the date column pivoted wider
cluster_data <- processed_data %>% 
  pivot_wider(names_from = date, values_from = columns_to_process)

cluster_data_standardized <- processed_data_standardized %>% 
  pivot_wider(names_from = date, values_from = columns_to_process)

  

#write.csv(cluster_data, 'cluster_data.csv')
#write.csv(cluster_data_standardized, 'cluster_data_standard.csv')
