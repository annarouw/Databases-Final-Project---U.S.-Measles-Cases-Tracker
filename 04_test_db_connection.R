library(DBI)
library(RPostgres)
library(dotenv)

# Load local credentials
load_dot_env(".env")

# Connect to Supabase
con <- dbConnect(
  RPostgres::Postgres(),
  host = Sys.getenv("DB_HOST"),
  dbname = Sys.getenv("DB_NAME"),
  user = Sys.getenv("DB_USER"),
  password = Sys.getenv("DB_PASSWORD"),
  port = as.integer(Sys.getenv("DB_PORT")),
  sslmode = "require"
)

# Test connection
dbGetQuery(con, "SELECT version();")

# Check current database
dbGetQuery(con, "SELECT current_database();")

# Disconnect
dbDisconnect(con)