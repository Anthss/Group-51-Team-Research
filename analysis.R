library(tidyverse)

dataset <- read.csv("Global Electricity Statistics.csv", stringsAsFactors = FALSE)

# 1. Filter for 2021 net generation
df_transformed <- dataset %>%
  mutate(
    Country = str_trim(Country),
    Features = str_trim(Features),
    Region = str_trim(Region),
    X2021_raw = str_trim(as.character(X2021))
  ) %>%
  filter(Features == "net generation") %>%
  select(Country, Region, Features, X2021_raw)
