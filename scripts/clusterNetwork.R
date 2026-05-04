#Gaussian Mixture Model for clustering

library(mclust)
library(tidyverse)
cluster_data_scaled <- read.csv('./data/cluster_data_standard.csv')
cluster_without_id <- cluster_data_scaled %>% 
  select(-ticker)

set.seed(44)
gmm_model <- Mclust(cluster_without_id)

summary(gmm_model)

clustered_data <- cluster_data_scaled
clustered_data$cluster <- gmm_model$classification

library(gtExtras)
library(gghighlight)

original <- read.csv('./data/cluster_data.csv')

table_data <- clustered_data %>% 
  mutate(sector = case_when(
    technology == 1 ~ 'Technology',
    healthcare == 1 ~ 'Health Care',
    financials == 1 ~ "Finance",
    real_estate == 1 ~ "Real Estate",
    consumer_discretionary == 1 ~ "Consumer Discretionary",
    industrials == 1 ~ "Industrials",
    consumer_staples == 1 ~ "Consumer Staples",
    energy == 1 ~ "Energy",
    communication_services == 1 ~ "Communication Services",
    utilities == 1 ~ "Utilities"
  )) %>% 
  select(-c(close_price_2025.07.23, open_price_2025.06.01)) %>% 
  left_join(original, by = 'ticker') %>% 
  mutate(overallChange = close_price_2025.07.23 - open_price_2025.06.01) %>% 
  select(c(ticker, sector, cluster, close_price_2025.07.23, overallChange)) %>% 
  rename(stockPrice = close_price_2025.07.23)

cluster_table <- clustered_data %>% 
  mutate(overallChangeNormalized = close_price_2025.07.23 - open_price_2025.06.01) %>% 
  mutate(sector = case_when(
    technology == 1 ~ 'Technology',
    healthcare == 1 ~ 'Health Care',
    financials == 1 ~ "Finance",
    real_estate == 1 ~ "Real Estate",
    consumer_discretionary == 1 ~ "Consumer Discretionary",
    industrials == 1 ~ "Industrials",
    consumer_staples == 1 ~ "Consumer Staples",
    energy == 1 ~ "Energy",
    communication_services == 1 ~ "Communication Services",
    utilities == 1 ~ "Utilities"
  )) %>% 
  select(c(ticker, sector, cluster, overallChangeNormalized)) %>% 
  gt() %>% 
  gt_theme_538() %>% 
  gt_highlight_rows(rows = cluster == 1,
                    fill = "purple") %>% 
  gt_highlight_rows(rows = cluster == 2,
                    fill = "#E5E7EB") %>% 
  gt_highlight_rows(rows = cluster == 3,
                     fill = "yellow") %>% 
  gt_highlight_rows(rows = cluster == 4,
                     fill = '#EEd2F7') %>% 
  gt_highlight_rows(rows = cluster == 5,
                    fill = '#3087FA') %>% 
  gt_highlight_rows(rows = cluster == 8, 
                     fill = '#CCCCFF') %>% 
  gt_highlight_rows(rows = cluster == 9,
                     fill = 'orange') %>% 
  cols_label(
    sector = "Economic Sector",
    overallChangeNormalized = "Overall Price Change (Normalized)"
  ) %>% 
  tab_style(style = cell_text(color = "red"),
            locations = cells_body(columns = overallChangeNormalized,
                                   rows = overallChangeNormalized < 0)) %>% 
  tab_style(style = cell_text(color = "#00dd00"),
            locations = cells_body(columns = overallChangeNormalized,
                                   rows = overallChangeNormalized > 0))
  

# gtsave(cluster_table, "clusterResults.html")
original <- read.csv('./data/cluster_data.csv')
clustered_data %>% 
  select(c(ticker, cluster)) %>% 
left_join(original) %>% 
  select(c(ticker, cluster, open_price_2025.06.01)) %>% 
  arrange(by = cluster)

clustered_data %>% 
filter(cluster == 9) %>% 
select(ticker)


create_cluster_table <- function(x) {
  curTable <- table_data %>% 
    filter(cluster == x) %>% 
    gt() %>% 
    gt_theme_538() %>% 
    gt_highlight_rows(rows = stockPrice == min(stockPrice),
                      fill = '#3087FA') %>% 
    gt_highlight_rows(rows = stockPrice == max(stockPrice),
                      fill = '#CCCCFF') %>% 
    cols_label(
      sector = "Economic Sector",
      stockPrice = "Stock Price",
      overallChange = "Overall Change"
    ) %>% 
    tab_style(style = cell_text(color = "red"),
              locations = cells_body(columns = overallChange,
                                     rows = overallChange < 0)) %>% 
    tab_style(style = cell_text(color = "#00dd00"),
              locations = cells_body(columns = overallChange,
                                     rows = overallChange > 0))
  gtsave(curTable, paste0('./clusterTable_', x, '.png'))
  
}

for(i in 1:9) {
  create_cluster_table(i)
}

png('bicClusterPlot.png')
(plot(gmm_model, what = "BIC"))
dev.off()

png('classificationClusterPlot.png')
plot(gmm_model, what = 'classification', dimens = c(12,117))
dev.off()

png('uncertaintyClusterPlot.png')
plot(gmm_model, what = 'uncertainty', dimens = c(12, 117))
dev.off()
