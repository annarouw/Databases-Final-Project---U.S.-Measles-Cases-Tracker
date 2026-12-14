# Set Up ----
## Libraries

library(tidyverse)
library(slider)
library(tigris)
library(sf)

## Functions

state_to_st <- function(x){
  c(state.abb, 'DC')[match(x, c(state.name, 'District of Columbia'))]
} ## Credit to @sbha, https://stackoverflow.com/questions/5411979/state-name-to-abbreviation

"%!in%" <- Negate("%in%")

## Options

options(tigris_use_cache = TRUE)

# Load Data ----

measles_data <- read_csv(
  "data/raw/measles_raw.csv",
  show_col_types = FALSE
)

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
  select(GEOID, geometry) |>
  mutate(state_id = str_extract(GEOID, "^.{2}")) |>
  filter(state_id %!in% c("60", "66", "69", "72", "78"))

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

### Final cleaning

measles_county_data <- measles_county_data |> 
  select(location_id, location_name, state_name, location_type, date, outcome_type, cases)

### Most recent data

measles_county_data <- measles_county_data |>
  filter(date == max(date))

## State-Level ----
### Filter for state-level results

measles_state_data <- measles_data |> 
  filter(is.na(location_id) | str_length(location_id) < 4 | str_detect(location_name, "(?i)unknown")) |>
  select(-location_type)

### Clean name and state code

state_lookup <- data.frame(
  state_name = c(
    "Alabama", "Alaska", "Arizona", "Arkansas",
    "California", "Colorado", "Connecticut", "Delaware",
    "District of Columbia", "Florida", "Georgia", "Hawaii",
    "Idaho", "Illinois", "Indiana", "Iowa",
    "Kansas", "Kentucky", "Louisiana", "Maine",
    "Maryland", "Massachusetts", "Michigan", "Minnesota",
    "Mississippi", "Missouri", "Montana", "Nebraska",
    "Nevada", "New Hampshire", "New Jersey", "New Mexico",
    "New York", "North Carolina", "North Dakota", "Ohio",
    "Oklahoma", "Oregon", "Pennsylvania", "Rhode Island",
    "South Carolina", "South Dakota", "Tennessee", "Texas",
    "Utah", "Vermont", "Virginia", "Washington",
    "West Virginia", "Wisconsin", "Wyoming"
  ),
  state_code = c(
    "01", "02", "04", "05",
    "06", "08", "09", "10",
    "11", "12", "13", "15",
    "16", "17", "18", "19",
    "20", "21", "22", "23",
    "24", "25", "26", "27",
    "28", "29", "30", "31",
    "32", "33", "34", "35",
    "36", "37", "38", "39",
    "40", "41", "42", "44",
    "45", "46", "47", "48",
    "49", "50", "51", "53",
    "54", "55", "56"
  ),
  stringsAsFactors = FALSE
)

measles_state_data <- measles_state_data |>
  mutate(location_name = trimws(str_extract(location_name, "(?<=,).*"))) |> 
  left_join(state_lookup, by = c("location_name" = "state_name")) |>
  mutate(location_id = state_code) |> select(-state_code) 

### Organize case data

measles_state_data <- measles_state_data |>
  filter(outcome_type %in% c("case_local", "case_imported"))

### Aggregate

measles_state_data <- measles_state_data |>
  group_by(location_name, location_id, date, outcome_type) |>
  mutate(value = sum(value, na.rm = T)) |>
  ungroup() |> 
  unique()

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

### Add county-level counts

measles_state_data <- rbind(measles_county_data |>
  select(-location_id, -location_name, -location_type) |>
  group_by(outcome_type, date, state_name) |>
  mutate(cases = sum(cases, na.rm = T)) |>
  ungroup() |>
  unique() |>
  mutate(location_name = state_name) |>
  left_join(state_lookup) |>
  rename("location_id" = state_code),
  
  measles_state_data |>
  mutate(state_name = location_name,
         outcome_type = ifelse(outcome_type == "case_local", "Local", "Imported"))) |>
  group_by(outcome_type, date, state_name, location_name, location_id) |>
  mutate(cases = sum(cases, na.rm = T)) |>
  ungroup() |>
  unique()

measles_state_data <- measles_state_data |> mutate(location_type = "State-Level")

### Final cleaning

measles_state_data <- measles_state_data |> select(location_id, location_name, state_name, location_type, date, outcome_type, cases)

### Most recent data

measles_state_data <- measles_state_data |>
  filter(date == max(date))

### Add geometry

states <- states(year = 2025, cb = TRUE) |>
  select(GEOID, geometry) |>
  filter(GEOID %!in% c("60", "66", "69", "72", "78"))

states <- states |>
  st_transform(5070) |>
  st_simplify(
    dTolerance = 100,
    preserveTopology = TRUE
  ) |>
  st_transform(4326)

# Save Data ----

dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "data/geography",
  recursive = TRUE,
  showWarnings = FALSE
)

saveRDS(
  list(
    county = measles_county_data,
    state = measles_state_data
  ),
  "data/processed/measles_clean.rds"
)

st_write(
  states,
  "data/geography/states.geojson",
  delete_dsn = TRUE
)

st_write(
  counties,
  "data/geography/counties.geojson",
  delete_dsn = TRUE
)


