# Set Up ----

## Libraries

library(jsonlite)
library(DBI)
library(sf)
library(dplyr)
library(RPostgres)
library(arcgis)
library(httr2)
library(jsonify)
library(arcgisutils)
library(arcgislayers)
library(geojsonsf)
library(dotenv)

## Functions

upload_to_arcgis <- function(
    sf_data,
    layer_url,
    token,
    batch_size = 200
) {
  
  # Transform geometry to WGS84
  sf_data <- sf::st_transform(sf_data, 4326)
  
  total <- nrow(sf_data)
  results <- list()
  
  for (start in seq(1, total, by = batch_size)) {
    
    end <- min(start + batch_size - 1, total)
    
    batch <- sf_data[start:end, ]
    
    # Convert to ArcGIS Feature JSON
    features_json <- arcgisutils::as_esri_features(batch)
    
    # Upload batch
    response <- httr2::request(
      paste0(layer_url, "/addFeatures")
    ) |>
      httr2::req_body_form(
        features = features_json,
        f = "json",
        token = token
      ) |>
      httr2::req_perform()
    
    result <- httr2::resp_body_json(response)
    
    results[[length(results) + 1]] <- result
    
    message("Processed ", end, " / ", total)
  }
  
  results
}


upload_table_to_arcgis <- function(
    data,
    table_url,
    token,
    batch_size = 200
) {
  
  total <- nrow(data)
  results <- list()
  
  for (start in seq(1, total, by = batch_size)) {
    
    end <- min(start + batch_size - 1, total)
    
    batch <- data[start:end, ]
    
    # Convert rows to ArcGIS feature attributes
    features <- lapply(seq_len(nrow(batch)), function(i) {
      
      attributes <- lapply(batch, function(column) {
        value <- column[i]
        
        if (length(value) == 0 || is.na(value)) {
          return(NULL)
        }
        
        if (inherits(value, "POSIXt")) {
          return(as.numeric(value) * 1000)
        }
        
        if (inherits(value, "Date")) {
          return(as.numeric(as.POSIXct(value, tz = "UTC")) * 1000)
        }
        
        if (is.factor(value)) {
          return(as.character(value))
        }
        
        value
      })
      
      list(attributes = attributes)
    })
    
    # Convert features to JSON
    features_json <- jsonlite::toJSON(
      features,
      auto_unbox = TRUE,
      null = "null",
      digits = NA
    )
    
    # Upload to ArcGIS Online
    response <- httr2::request(
      paste0(table_url, "/addFeatures")
    ) |>
      httr2::req_body_form(
        features = features_json,
        f = "json",
        token = token
      ) |>
      httr2::req_perform()
    
    result <- httr2::resp_body_json(response)
    
    results[[length(results) + 1]] <- result
    
    message(
      "Processed ",
      end,
      " / ",
      total,
      " records"
    )
  }
  
  results
}

## Load Credentials

if (file.exists(".env")) {
  load_dot_env(".env")
}

# Connect to Database ----

con <- dbConnect(
  RPostgres::Postgres(),
  host = Sys.getenv("DB_HOST"),
  dbname = Sys.getenv("DB_NAME"),
  user = Sys.getenv("DB_USER"),
  password = Sys.getenv("DB_PASSWORD"),
  port = as.integer(Sys.getenv("DB_PORT")),
  sslmode = "require"
)

# Retrieve Data ----
## State Boundaries

state_boundaries <- st_read(
  con,
  query = "
    SELECT *
    FROM public.state_boundaries
  "
)

state_boundaries <- state_boundaries %>%
  mutate(
    geoid = as.character(geoid)
  ) %>%
  st_make_valid() %>%
  st_transform(3857)

## County Boundaries

county_boundaries <- st_read(
  con,
  query = "
    SELECT *
    FROM public.county_boundaries
  "
)

county_boundaries <- county_boundaries %>%
  mutate(
    geoid = as.character(geoid),
    state_id = as.character(state_id)
  ) %>%
  st_make_valid() %>%
  st_transform(3857)

## State Measles Cases

state_cases <- st_read(
  con,
  query = "
    SELECT *
    FROM public.measles_state
  "
)

state_cases <- state_cases |> rename("case_date" = date)

## County Measles Cases

county_cases <- st_read(
  con,
  query = "
    SELECT *
    FROM public.measles_county
  "
)

county_cases <- county_cases |> rename("case_date" = date)

# Upload to ArcGIS Online ----
## URLs
state_boundaries_url <- "https://services1.arcgis.com/0MSEUqKaxRlEPj5g/arcgis/rest/services/State_Boundaries_AR/FeatureServer/0"

county_boundaries_url <- "https://services1.arcgis.com/0MSEUqKaxRlEPj5g/arcgis/rest/services/County_Boundaries_AR/FeatureServer/0"

state_cases_url <- "https://services1.arcgis.com/0MSEUqKaxRlEPj5g/arcgis/rest/services/Measles_Cases_State_AR/FeatureServer/0"

county_cases_url <- "https://services1.arcgis.com/0MSEUqKaxRlEPj5g/arcgis/rest/services/Measles_Cases_County_AR/FeatureServer/0"

## Connect to ArcGIS 

client_id <- Sys.getenv("ARCGIS_CLIENT_ID")

client_secret <- Sys.getenv("ARCGIS_CLIENT_SECRET")

## Test Connection

token_response <- request(
  "https://www.arcgis.com/sharing/rest/oauth2/token"
) |>
  req_body_form(
    client_id = Sys.getenv("ARCGIS_CLIENT_ID"),
    client_secret = Sys.getenv("ARCGIS_CLIENT_SECRET"),
    grant_type = "client_credentials",
    f = "json"
  ) |>
  req_perform()

token_data <- resp_body_json(token_response)

arcgis_token <- token_data$access_token

if (!is.null(arcgis_token)) {
  message("Successfully authenticated with ArcGIS Online!")
} else {
  print(token_data)
}

## State Boundaries

state_upload <- upload_to_arcgis(
  sf_data = state_boundaries,
  layer_url = state_boundaries_url,
  token = arcgis_token
)

## County Boundaries

county_upload <- upload_to_arcgis(
  sf_data = county_boundaries,
  layer_url = county_boundaries_url,
  token = arcgis_token
)

## State Cases

state_cases_upload <- upload_table_to_arcgis(
  data = state_cases,
  table_url = state_cases_url,
  token = arcgis_token
)

## County Cases

county_cases_upload <- upload_table_to_arcgis(
  data = county_cases,
  table_url = county_cases_url,
  token = arcgis_token
)
