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

# 5. Visualise 2021 net generation for Africa and Europe.
plot_data <- df_clean %>%
  filter(Region %in% c("Africa", "Europe"))

region_counts <- count(plot_data, Region)
region_labels <- setNames(
  sprintf("%s (n = %d)", region_counts$Region, region_counts$n),
  region_counts$Region
)
region_colours <- c(Africa = "#16756E", Europe = "#5151A2")
generation_label <- "Net electricity generation (TWh)"
plot_theme <- theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    legend.position = "bottom"
  )

# Show the interquartile boxes and medians, with whiskers collapsed to the box edges.
generation_boxplot <- ggplot(plot_data, aes(Region, X2021)) +
  geom_boxplot(aes(fill = Region), width = 0.45, alpha = 0.35,
               coef = 0, outliers = FALSE, whisker.linetype = "blank") +
  scale_fill_manual(values = region_colours) +
  scale_x_discrete(labels = region_labels) +
  labs(
    title = "Net electricity generation by reporting entry in 2021",
    x = "Region", y = generation_label, fill = NULL
  ) +
  plot_theme +
  theme(panel.grid.major.x = element_blank())

# Each panel uses the same 50 TWh bins and reports percentages within its region.
bin_width <- 50
generation_histograms <- ggplot(plot_data, aes(X2021, fill = Region)) +
  geom_histogram(
    aes(y = after_stat(100 * density * bin_width)),
    binwidth = bin_width, boundary = 0, closed = "left", colour = "white"
  ) +
  facet_wrap(vars(Region), labeller = as_labeller(region_labels)) +
  scale_fill_manual(values = region_colours) +
  scale_y_continuous(breaks = seq(0, 100, 20), limits = c(0, 100)) +
  labs(
    title = "Distribution of net electricity generation in 2021",
    x = generation_label, y = "Reporting entries in region (%)", fill = "Region"
  ) +
  plot_theme

dir.create("figures", showWarnings = FALSE)
ggsave("figures/net-generation-boxplot.png", generation_boxplot,
       width = 8, height = 5.2, dpi = 300, bg = "white")
ggsave("figures/net-generation-histograms.png", generation_histograms,
       width = 9, height = 4.7, dpi = 300, bg = "white")

# 6. Test the difference in mean generation for the two regions shown above.
generation_test <- t.test(X2021 ~ Region, data = plot_data, alternative = "two.sided")
print(generation_test),

# 7. Descriptive statistics for each region (2021 net generation, TWh).
region_summary <- plot_data %>%
  group_by(Region) %>%
  summarise(
    n = n(), mean = mean(X2021), median = median(X2021),
    sd = sd(X2021), min = min(X2021), max = max(X2021)
  )
print(region_summary)

# 8. Check normality within each region (Shapiro-Wilk) to support the choice of test.
normality_check <- plot_data %>%
  group_by(Region) %>%
  summarise(
    shapiro_W = shapiro.test(X2021)$statistic,
    shapiro_p = shapiro.test(X2021)$p.value
  )
print(normality_check)


# 9. Robustness check: Wilcoxon rank-sum (Mann-Whitney U) test, which does not assume normality.
wilcox_test <- wilcox.test(X2021 ~ Region, data = plot_data, exact = FALSE)
print(wilcox_test)