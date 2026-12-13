# Set Up ----

## Libraries

library(jsonlite)

## Functions

export_geojson <- function(query, file_path, con) {
  
  # Convert each database row into a GeoJSON feature
  sql <- paste0(
    "SELECT json_build_object(
       'type', 'Feature',
       'geometry',
       ST_AsGeoJSON(
         ST_Transform(geom, 4326)
       )::json,
       'properties',
       to_jsonb(t) - 'geom'
     )::text AS feature
     FROM (", query, ") AS t"
  )
  
  features <- DBI::dbGetQuery(con, sql)$feature
  
  # Assemble GeoJSON FeatureCollection
  geojson <- paste0(
    '{"type":"FeatureCollection","features":[',
    paste(features, collapse = ","),
    ']}'
  )
  
  # Save GeoJSON file
  writeLines(
    geojson,
    file_path,
    useBytes = TRUE
  )
  
  message(
    "Exported ",
    length(features),
    " features to ",
    file_path
  )
}


export_batch <- function(
    con,
    table_name,
    file_path,
    batch_size = 50
) {
  
  n <- DBI::dbGetQuery(
    con,
    paste0(
      "SELECT COUNT(*) AS n FROM public.",
      table_name
    )
  )$n
  
  con_file <- file(file_path, "wt")
  on.exit(close(con_file))
  
  writeLines(
    '{"type":"FeatureCollection","features":[',
    con_file
  )
  
  first <- TRUE
  
  for (offset in seq(0, n - 1, by = batch_size)) {
    
    sql <- sprintf(
      "
      SELECT
        geoid,
        ST_AsGeoJSON(
          ST_Transform(geom, 4326)
        ) AS geometry
      FROM public.%s
      ORDER BY geoid
      LIMIT %d OFFSET %d
      ",
      table_name,
      batch_size,
      offset
    )
    
    batch <- DBI::dbGetQuery(con, sql)
    
    features <- lapply(seq_len(nrow(batch)), function(i) {
      list(
        type = "Feature",
        geometry = jsonlite::fromJSON(
          batch$geometry[i],
          simplifyVector = FALSE
        ),
        properties = list(
          geoid = batch$geoid[i]
        )
      )
    })
    
    for (feature in features) {
      
      if (!first) {
        writeLines(",", con_file)
      }
      
      writeLines(
        jsonlite::toJSON(
          feature,
          auto_unbox = TRUE,
          null = "null",
          digits = NA
        ),
        con_file
      )
      
      first <- FALSE
    }
    
    message("Exported ", min(offset + batch_size, n), " / ", n)
  }
  
  writeLines("]}", con_file)
  
  message("GeoJSON export completed.")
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

# Export GeoJSON ----
## County Cases

export_batch(
  con,
  "measles_county_map",
  "data/processed/measles_county.geojson",
  batch_size = 50
)

## State Cases

export_batch(
  con,
  "measles_state_map",
  "data/processed/measles_state.geojson",
  batch_size = 50
)
