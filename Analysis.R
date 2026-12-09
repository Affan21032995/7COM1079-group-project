library(tidyverse)

# ---- 1. Load and prepare the data ----
raw <- read_csv("5-_respiratory-infection-death-rate-who-mdb.csv")

names(raw)[4] <- "Rate"

# Keep only 1990 and 2019
d <- raw %>%
  filter(Year %in% c(1990, 2019)) %>%
  mutate(Year = factor(Year))

# ---- 2. Create figures folder ----
dir.create("figures", showWarnings = FALSE)

# ---- 3. Boxplot: 1990 vs 2019 ----
p_box <- ggplot(d, aes(x = Year, y = Rate, fill = Year)) +
  geom_boxplot(outlier.shape = NA, alpha = 0.6) +
  geom_jitter(width = 0.12, alpha = 0.5, size = 1.5) +
  labs(
    title = "Respiratory Infection Death Rate by Country: 1990 vs 2019",
    x = "Year",
    y = "Age-standardised deaths per 100,000 people",
    fill = "Year"
  ) +
  theme_minimal()

# Display boxplot
print(p_box)

# Save boxplot
ggsave(
  "figures/fig1_boxplot.png",
  p_box,
  width = 7,
  height = 5,
  dpi = 300
)

# ---- 4. Histogram: 1990 vs 2019 ----
p_hist <- ggplot(d, aes(x = Rate, fill = Year)) +
  geom_histogram(bins = 20, colour = "white") +
  facet_wrap(~ Year, ncol = 1) +
  labs(
    title = "Distribution of Respiratory Infection Death Rates",
    x = "Age-standardised deaths per 100,000 people",
    y = "Number of countries",
    fill = "Year"
  ) +
  theme_minimal()

# Display histogram
print(p_hist)

# Save histogram
ggsave(
  "figures/fig2_histogram.png",
  p_hist,
  width = 7,
  height = 6,
  dpi = 300
)