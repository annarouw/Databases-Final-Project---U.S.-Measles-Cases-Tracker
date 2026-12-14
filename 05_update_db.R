# Set Up ----
## Libraries

library(DBI)
library(RPostgres)
library(dotenv)
library(arrow)
library(dplyr)
library(purrr)
library(sf)

## Functions

prepare_upload <- function(data) {
  
  data <- as.data.frame(data)
  
  names(data) <- tolower(names(data))
  
  data |>
    mutate(
      location_id = as.character(location_id),
      date = as.Date(date)
    )
}

upload_data <- function(data, table_name, con) {
  
  staging_name <- paste0(table_name, "_staging")
  
  columns <- names(data)
  
  quoted_columns <- dbQuoteIdentifier(con, columns)
  
  target <- dbQuoteIdentifier(
    con,
    DBI::Id(schema = "public", table = table_name)
  )
  
  staging <- dbQuoteIdentifier(con, staging_name)
  
  # Upload temporary staging table
  dbWriteTable(
    con,
    staging_name,
    data,
    temporary = TRUE,
    overwrite = TRUE,
    row.names = FALSE
  )
  
  # Define primary key columns
  conflict_columns <- c(
    "location_id",
    "date",
    "outcome_type"
  )
  
  # Update non-key columns
  update_columns <- setdiff(
    columns,
    c(conflict_columns, "updated_at")
  )
  
  update_sql <- paste(
    dbQuoteIdentifier(con, update_columns),
    " = EXCLUDED.",
    dbQuoteIdentifier(con, update_columns),
    sep = "",
    collapse = ", "
  )
  
  sql <- paste0(
    "INSERT INTO ", target,
    " (", paste(quoted_columns, collapse = ", "), ") ",
    "SELECT ", paste(quoted_columns, collapse = ", "),
    " FROM ", staging,
    " ON CONFLICT (location_id, date, outcome_type) ",
    "DO UPDATE SET ",
    update_sql,
    ", updated_at = NOW()"
  )
  
  dbWithTransaction(con, {
    dbExecute(con, sql)
  })
  
  dbRemoveTable(con, staging_name)
  
  message(
    "Uploaded ",
    nrow(data),
    " records to ",
    table_name
  )
}

upload_geometry <- function(
    file_path,
    table_name,
    con
) {
  
  # Read GeoJSON
  geography <- sf::st_read(
    file_path,
    quiet = TRUE
  )
  
  # Transform to WGS84
  geography <- sf::st_transform(
    geography,
    4326
  )
  
  # Convert to MULTIPOLYGON
  geography <- sf::st_cast(
    geography,
    "MULTIPOLYGON",
    warn = FALSE
  )
  
  # Prepare attributes
  upload_data <- geography |>
    sf::st_drop_geometry() |>
    dplyr::transmute(
      geoid = as.character(GEOID)
    )
  
  # Add WKT geometry
  upload_data$geom_wkt <- sf::st_as_text(
    sf::st_geometry(geography)
  )
  
  # Staging table
  staging_name <- paste0(
    table_name,
    "_staging"
  )
  
  DBI::dbWriteTable(
    con,
    staging_name,
    upload_data,
    temporary = TRUE,
    overwrite = TRUE,
    row.names = FALSE
  )
  
  # SQL identifiers
  target <- DBI::dbQuoteIdentifier(
    con,
    DBI::Id(schema = "public", table = table_name)
  )
  
  staging <- DBI::dbQuoteIdentifier(
    con,
    staging_name
  )
  
  # Upsert geometry
  sql <- paste0(
    "INSERT INTO ", target,
    " (geoid, geom) ",
    "SELECT geoid, ",
    "ST_Multi(ST_GeomFromText(geom_wkt, 4326)) ",
    "FROM ", staging,
    " ON CONFLICT (geoid) DO UPDATE SET ",
    "geom = EXCLUDED.geom"
  )
  
  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, sql)
  })
  
  DBI::dbRemoveTable(con, staging_name)
  
  message(
    "Uploaded ",
    nrow(upload_data),
    " geographic features to ",
    table_name
  )
}

upload_geometry_counties <- function(
    file_path,
    table_name,
    con
) {
  
  # Read GeoJSON
  geography <- sf::st_read(
    file_path,
    quiet = TRUE
  )
  
  # Transform to WGS84
  geography <- sf::st_transform(
    geography,
    4326
  )
  
  # Convert to MULTIPOLYGON
  geography <- sf::st_cast(
    geography,
    "MULTIPOLYGON",
    warn = FALSE
  )
  
  # Prepare attributes
  upload_data <- geography |>
    sf::st_drop_geometry() |>
    dplyr::transmute(
      geoid = as.character(GEOID),
      state_id = as.character(state_id)
    )
  
  # Add WKT geometry
  upload_data$geom_wkt <- sf::st_as_text(
    sf::st_geometry(geography)
  )
  
  # Staging table
  staging_name <- paste0(
    table_name,
    "_staging"
  )
  
  DBI::dbWriteTable(
    con,
    staging_name,
    upload_data,
    temporary = TRUE,
    overwrite = TRUE,
    row.names = FALSE
  )
  
  # SQL identifiers
  target <- DBI::dbQuoteIdentifier(
    con,
    DBI::Id(schema = "public", table = table_name)
  )
  
  staging <- DBI::dbQuoteIdentifier(
    con,
    staging_name
  )
  
  # Upsert geometry and attributes
  sql <- paste0(
    "INSERT INTO ", target,
    " (geoid, state_id, geom) ",
    "SELECT geoid, state_id, ",
    "ST_Multi(ST_GeomFromText(geom_wkt, 4326)) ",
    "FROM ", staging,
    " ON CONFLICT (geoid) DO UPDATE SET ",
    "state_id = EXCLUDED.state_id, ",
    "geom = EXCLUDED.geom"
  )
  
  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, sql)
  })
  
  DBI::dbRemoveTable(con, staging_name)
  
  message(
    "Uploaded ",
    nrow(upload_data),
    " geographic features to ",
    table_name
  )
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

# Load Data ----

county_data <- read_parquet(
  "data/processed/measles_county.parquet"
)

state_data <- read_parquet(
  "data/processed/measles_state.parquet"
)

county_data <- prepare_upload(county_data)
state_data <- prepare_upload(state_data)

# Upload Data ----

upload_data(
  county_data,
  "measles_county",
  con
)

upload_data(
  state_data,
  "measles_state",
  con
)

upload_geometry_counties(
  file_path = "data/geography/counties.geojson",
  table_name = "county_boundaries",
  con = con
)

upload_geometry(
  file_path = "data/geography/states.geojson",
  table_name = "state_boundaries",
  con = con
)

dbDisconnect(con)



