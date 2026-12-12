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



# 2. Check missing and non-numeric values ("ie", "null", "--", etc.)
df_transformed %>%
  filter(
    is.na(X2021_raw) | 
      tolower(X2021_raw) %in% c("ie", "null", "--", "na", "")
  ) %>%
  count(X2021_raw) %>%
  print()



# 3. Remove only "ie", "null", "--", and NA values, then convert to numeric
df_clean <- df_transformed %>%
  filter(
    !is.na(X2021_raw),
    !tolower(X2021_raw) %in% c("ie", "null", "--", "na", "")
  ) %>%
  mutate(X2021 = as.numeric(X2021_raw)) %>%
  select(Country, Region, Features, X2021)



# 4. Inspect remaining Country entries (to verify observational units)
print(nrow(df_clean))
print(sort(unique(df_clean$Country)))