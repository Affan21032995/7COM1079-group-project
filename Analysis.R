
# =====================================================================
# 7COM1079 - Team Research and Development Project
# Analysis.R : respiratory infection death rate, 1990 vs 2019
# Packages allowed: tidyverse + base R only
# Run from the folder that contains the CSV file.
# =====================================================================

library(tidyverse)

# ---- 1. Load and prepare the data -----------------------------------
raw <- read_csv("5-_respiratory-infection-death-rate-who-mdb.csv")
names(raw)[4] <- "Rate"   # age-standardised deaths per 100,000 people

# Keep only the two years named in the research question
d <- raw %>%
  filter(Year %in% c(1990, 2019)) %>%
  mutate(Year = factor(Year))

# ---- 2. Descriptive statistics --------------------------------------
desc <- d %>%
  group_by(Year) %>%
  summarise(
    n = n(),
    mean = mean(Rate),
    median = median(Rate),
    sd = sd(Rate),
    min = min(Rate),
    max = max(Rate)
  )

print(desc)

# ---- 3. Visualisation -----------------------------------------------
dir.create("figures", showWarnings = FALSE)

# 3.1 Main plot: boxplot with individual countries overlaid
p_box <- ggplot(d, aes(x = Year, y = Rate, fill = Year)) +
  geom_boxplot(outlier.shape = NA, alpha = 0.6) +
  geom_jitter(width = 0.12, alpha = 0.5, size = 1.5) +
  labs(title = "Respiratory infection death rate by country, 1990 vs 2019",
       x = "Year",
       y = "Age-standardised deaths per 100,000 people",
       fill = "Year") +
  theme_minimal()

print(p_box)

ggsave("figures/fig1_boxplot.png", p_box,
       width = 7, height = 5, dpi = 300)

# 3.2 Supplementary plot: histograms
p_hist <- ggplot(d, aes(x = Rate, fill = Year)) +
  geom_histogram(bins = 20, colour = "white") +
  facet_wrap(~ Year, ncol = 1) +
  labs(title = "Distribution of respiratory infection death rates",
       x = "Age-standardised deaths per 100,000 people",
       y = "Number of countries",
       fill = "Year") +
  theme_minimal()

print(p_hist)

ggsave("figures/fig2_histogram.png", p_hist,
       width = 7, height = 6, dpi = 300)

# ---- 4. Statistical analysis ----------------------------------------

# H0: mean rate 1990 = mean rate 2019
# H1: the means differ

# Normality check for each group
shapiro.test(d$Rate[d$Year == "1990"])
shapiro.test(d$Rate[d$Year == "2019"])

# Main test: Welch two-sample t-test (independent groups, two-tailed)
t_result <- t.test(Rate ~ Year, data = d)
print(t_result)

# Robustness check: non-parametric Wilcoxon rank-sum test
w_result <- wilcox.test(Rate ~ Year, data = d)
print(w_result)

# ---- 5. Statistical significance decision --------------------------
# NEW CODE - Commit 6

# Decision at the 5% significance level
if (t_result$p.value < 0.05) {
  cat("p =", round(t_result$p.value, 4),
      "< 0.05: reject the null hypothesis\n")
} else {
  cat("p =", round(t_result$p.value, 4),
      ">= 0.05: do not reject the null hypothesis\n")
}