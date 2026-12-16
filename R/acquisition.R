# Acquire NBA data for a specified season

acquire_nba_data <- function(season) {
  list(
    schedule = hoopR::load_nba_schedule(seasons = season),
    team_box = hoopR::load_nba_team_box(seasons = season),
    player_box = hoopR::load_nba_player_box(seasons = season),
    pbp = hoopR::load_nba_pbp(seasons = season)
  )
}

# Automated NBA season import pipeline

import_nba_season <- function(con, season) {
  
  message("Processing season: ", season)
  
  raw_exists <- season_exists(con, season, "nba_raw")
  clean_exists <- season_exists(con, season, "nba_clean")
  
  if (raw_exists && clean_exists) {
    message("Season already imported.")
    return(invisible(NULL))
  }
  
  # Acquire and validate raw data
  raw <- acquire_nba_data(season)
  raw_report <- validate_nba_data(raw)
  
  save_validation_report(raw_report, season, "raw")
  
  if (!validation_passed(raw_report, stage = "raw")) {
    stop("Raw data validation failed for season ", season)
  }
  
  # Preprocess and validate cleaned data
  cleaned <- preprocess_nba_data(raw)
  clean_report <- validate_nba_data(cleaned)
  
  save_validation_report(clean_report, season, "clean")
  
  if (!validation_passed(clean_report, stage = "clean")) {
    stop("Cleaned data validation failed for season ", season)
  }
  
  # Store validated datasets
  if (!raw_exists) {
    write_nba_data(con, raw, "nba_raw")
  }
  
  if (!clean_exists) {
    write_nba_data(con, cleaned, "nba_clean")
  }
  
  message("Successfully imported season: ", season)
  
  invisible(list(
    season = season,
    raw_report = raw_report,
    clean_report = clean_report
  ))
}

# Import multiple NBA seasons

import_nba_seasons <- function(con, seasons) {
  
  map_dfr(seasons, function(season) {
    
    tryCatch(
      {
        result <- import_nba_season(con, season)
        
        tibble(
          season = season,
          status = if (is.null(result)) "Skipped" else "Success",
          error = NA_character_
        )
      },
      error = function(e) {
        tibble(
          season = season,
          status = "Failed",
          error = conditionMessage(e)
        )
      }
    )
    
  })
}