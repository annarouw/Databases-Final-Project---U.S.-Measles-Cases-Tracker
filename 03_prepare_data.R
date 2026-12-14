# Set Up ----
## Libraries 

library(tidyverse)
library(arrow)

# Load Cleaned Data ----

measles_clean <- readRDS(
  "data/processed/measles_clean.rds"
)

# Save Parquet files ----

write_parquet(
  measles_clean[[1]],
  "data/processed/measles_county.parquet",
  compression = "zstd"
)

write_parquet(
  measles_clean[[2]],
  "data/processed/measles_state.parquet",
  compression = "zstd"
)
