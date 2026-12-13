# Set Up ----
## Libraries

library(tidyverse)

# Load Data ----

measles_url <- paste0(
  "https://raw.githubusercontent.com/",
  "CSSEGISandData/measles_data/refs/heads/main/",
  "measles_county_all_updates_detailed.csv"
)

measles_data <- read_csv(
  measles_url,
  show_col_types = FALSE
)

# Save Raw Data ----

dir.create(
  "data/raw",
  recursive = TRUE,
  showWarnings = FALSE
)

write_csv(
  measles_data,
  "data/raw/measles_raw.csv"
)