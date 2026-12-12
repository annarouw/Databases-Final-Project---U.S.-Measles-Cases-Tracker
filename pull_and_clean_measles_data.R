# Set Up ----
## Libraries

library(tidyverse)
library(tigris)
library(sf)
library(slider)
library(dplyr)
library(datasets)
library(arrow)
library(sfarrow)
library(geoarrow)

options(tigris_use_cache = TRUE)

## Functions

state_to_st <- function(x){
  c(state.abb, 'DC')[match(x, c(state.name, 'District of Columbia'))]
} ## Credit to @sbha, https://stackoverflow.com/questions/5411979/state-name-to-abbreviation

"%!in%" <- Negate("%in%")

# Load CSSE Measles Data ----

measles_data <- read.csv("https://raw.githubusercontent.com/CSSEGISandData/measles_data/refs/heads/main/measles_county_all_updates_detailed.csv")

# Clean and Prepare Data ----
## County-Level ----
### Filter for county-level results

measles_county_data <- measles_data |> 
  filter(str_length(location_id) %in% c(4:5) & !str_detect(location_name, "(?i)unknown"))

### Clean FIPS code

measles_county_data <- measles_county_data |>
  mutate(location_id = ifelse(str_length(location_id) == 4, paste0("0", location_id), location_id))

### Organize case data

measles_county_data <- measles_county_data |>
  filter(outcome_type %in% c("case_local", "case_imported"))

### Add missing dates

measles_county_data <- measles_county_data |>
  mutate(date = as.Date(date, format = "%Y-%m-%d")) |>
  complete(
    location_id,
    outcome_type,
    date = seq(min(date), max(date), by = "day")
  ) |>
  mutate(location_type = "county") |>
  group_by(location_id) |>
  mutate(location_name_value = unique(location_name[which(!is.na(location_name))])) |>
  mutate(location_name = ifelse(is.na(location_name), location_name_value, location_name)) |>
  select(-location_name_value) |> 
  ungroup()

### Rolling count of active cases

measles_county_data <- measles_county_data |>
  mutate(value = coalesce(value, 0)) |>
  arrange(location_id, outcome_type, date) |>
  group_by(location_id, outcome_type) |>
  mutate(cases = slide_dbl(
    value,
    sum, 
    .before = 13,
    .complete = FALSE,
    na.rm = TRUE
  )) |> ungroup() |>
  select(-value)

### Final cleaning

measles_county_data <- measles_county_data |>
  mutate(outcome_type = ifelse(outcome_type == "case_local", "Local", "Imported")) |>
  mutate(location_type = "County-Level")

### Add geometry

counties <- counties(year = 2025, cb = TRUE) |>
  mutate(GEOID = ifelse(nchar(GEOID) == 4, paste0("0", GEOID), GEOID)) |>
  filter(GEOID %in% measles_county_data$location_id) |>
  select(GEOID, geometry)

counties <- counties |>
  st_transform(5070) |>
  st_simplify(
    dTolerance = 100,
    preserveTopology = TRUE
  ) |>
  st_transform(4326)

### Add state name

measles_county_data <- measles_county_data |>
  mutate(state_name = str_extract(location_name, "(?<=, ).*"))

## State-Level ----
### Filter for state-level results

measles_state_data <- measles_data |> 
  filter(is.na(location_id) | str_length(location_id) < 4 | str_detect(location_name, "(?i)unknown"))

### Clean name and state code

state_lookup <- tibble(
  state_name = state.name,
  state_code = c(
    "01", "02", "03", "04", "05", "06", "07", "08", "09", "10",
    "11", "12", "13", "14", "15", "16", "17", "18", "19",
    "20", "21", "22", "23", "24", "25", "26", "27",
    "28", "29", "30", "31", "32", "33", "34", "35",
    "36", "37", "38", "39", "40", "41", "42", "43", "44",
    "45", "46", "47", "48", "49", "50"
  )
)

measles_state_data <- measles_state_data |>
  mutate(location_type = "State") |>
  mutate(location_name = trimws(str_extract(location_name, "(?<=,).*"))) |> 
  left_join(state_lookup, by = c("location_name" = "state_name")) |>
  mutate(location_id = state_code) |> select(-state_code) 

### Organize case data

measles_state_data <- measles_state_data |>
  filter(outcome_type %in% c("case_local", "case_imported"))

### Add missing dates

measles_state_data <- measles_state_data |>
  mutate(date = as.Date(date, format = "%Y-%m-%d")) |>
  complete(
    location_id,
    outcome_type,
    date = seq(min(date), max(date), by = "day")
  ) |>
  group_by(location_id) |>
  mutate(location_name_value = unique(location_name[which(!is.na(location_name))])) |>
  mutate(location_name = ifelse(is.na(location_name), location_name_value, location_name)) |>
  select(-location_name_value) |> 
  ungroup()

### Rolling count of active cases

measles_state_data <- measles_state_data |>
  mutate(value = coalesce(value, 0)) |>
  arrange(location_id, outcome_type, date) |>
  group_by(location_id, outcome_type) |>
  mutate(cases = slide_dbl(
    value,
    sum, 
    .before = 13,
    .complete = FALSE,
    na.rm = TRUE
  )) |> ungroup() |>
  select(-value)

### Final cleaning

measles_state_data <- measles_state_data |>
  mutate(outcome_type = ifelse(outcome_type == "case_local", "Local", "Imported")) |>
  mutate(location_type = "State-Level")

### Add geometry

states <- states(year = 2025, cb = TRUE) |>
  filter(GEOID %in% measles_state_data$location_id) |>
  select(GEOID, geometry)

states <- states |>
  st_transform(5070) |>
  st_simplify(
    dTolerance = 100,
    preserveTopology = TRUE
  ) |>
  st_transform(4326)

### Add state name

measles_state_data <- measles_state_data |> 
  mutate(state_name = location_name)

# Join Data ----

measles_combined_data <- rbind(measles_county_data, measles_county_data)

# Save Data ----
## Measles Cases
### Counties
write.csv(measles_county_data, "measles_county_data.csv", row.names = FALSE)

### States
write.csv(measles_state_data, "measles_state_data.csv", row.names = FALSE)

### Combined
write.csv(measles_combined_data, "measles_combined_data.csv", row.names = FALSE)

## Geometries
### Counties
sfarrow::st_write_parquet(
  obj = counties,
  dsn = "counties.parquet",
  compression = "zstd"
)

### States
sfarrow::st_write_parquet(
  obj = states,
  dsn = "states.parquet",
  compression = "zstd"
)


