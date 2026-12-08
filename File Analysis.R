library(tidyverse)

# ---- 1. Load and prepare the data ----
raw <- read_csv("5-_respiratory-infection-death-rate-who-mdb.csv")
names(raw)[4] <- "Rate"   # age-standardised deaths per 100,000 people