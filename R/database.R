# Establish SQLite database connection

connect_database <- function(
    path = "database/sports_scheduling.sqlite"
) {
  
  con <- DBI::dbConnect(
    RSQLite::SQLite(),
    dbname = path
  )
  
  DBI::dbExecute(con, "PRAGMA foreign_keys = ON;")
  
  return(con)
}

# Store NBA datasets with historical schema harmonization

write_nba_data <- function(con, datasets, prefix = "nba_raw") {
  
  DBI::dbWithTransaction(con, {
    
    iwalk(datasets, function(df, name) {
      
      table_name <- paste(prefix, name, sep = "_")
      
      df <- harmonize_schema(con, df, table_name)
      
      DBI::dbWriteTable(
        con,
        name = table_name,
        value = df,
        append = TRUE,
        row.names = FALSE
      )
      
    })
    
  })
  
  invisible(NULL)
}

# Create unique indexes for NBA tables

create_nba_indexes <- function(con, prefix = "nba_raw") {
  
  keys <- list(
    schedule = "game_id",
    team_box = c("game_id", "team_id"),
    player_box = c("game_id", "team_id", "athlete_id"),
    pbp = c("game_id", "id")
  )
  
  iwalk(keys, function(columns, name) {
    
    table_name <- paste(prefix, name, sep = "_")
    index_name <- paste0("idx_", table_name, "_pk")
    
    sql <- paste0(
      "CREATE UNIQUE INDEX IF NOT EXISTS ",
      index_name, " ON ", table_name,
      " (", paste(columns, collapse = ", "), ");"
    )
    
    DBI::dbExecute(con, sql)
  })
}

# Check whether a season already exists in the database

season_exists <- function(con, season, prefix = "nba_raw") {
  
  table_name <- paste0(prefix, "_schedule")
  
  if (!DBI::dbExistsTable(con, table_name)) {
    return(FALSE)
  }
  
  existing_seasons <- tbl(con, table_name) |>
    filter(.data$season == !!season) |>
    summarise(n = n()) |>
    collect()
  
  return(existing_seasons$n > 0)
}

# Restore temporal data types after database retrieval

restore_datetime <- function(df, timezone = "America/New_York") {
  
  df |>
    mutate(
      game_date = as.Date(
        game_date,
        origin = "1970-01-01"
      ),
      game_date_time = as.POSIXct(
        game_date_time,
        origin = "1970-01-01",
        tz = timezone
      )
    )
}

# Harmonize historical data with the existing SQLite schema

harmonize_schema <- function(con, df, table_name) {
  
  df <- as.data.frame(df)
  
  if (!DBI::dbExistsTable(con, table_name)) {
    return(df)
  }
  
  existing_columns <- DBI::dbListFields(con, table_name)
  
  additional_columns <- setdiff(
    names(df), existing_columns
  )
  
  # Preserve newly encountered historical variables
  for (column in additional_columns) {
    
    DBI::dbExecute(
      con,
      paste(
        "ALTER TABLE",
        DBI::dbQuoteIdentifier(con, table_name),
        "ADD COLUMN",
        DBI::dbQuoteIdentifier(con, column),
        DBI::dbDataType(con, df[[column]])
      )
    )
  }
  
  existing_columns <- DBI::dbListFields(con, table_name)
  
  # Identify variables absent from historical data
  missing_columns <- setdiff(
    existing_columns, names(df)
  )
  
  for (column in missing_columns) {
    df[[column]] <- NA
  }
  
  # Match the database column order
  df[, existing_columns, drop = FALSE]
}