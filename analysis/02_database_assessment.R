# ============================================================
# 02_database_assessment.R
# Historical NBA Database Assessment
# ============================================================


# ------------------------------------------------------------
# 1. Database connection
# ------------------------------------------------------------

library(tidyverse)
library(DBI)
library(RSQLite)
library(dbplyr)

con <- DBI::dbConnect(
  RSQLite::SQLite(),
  dbname = "database/sports_scheduling.sqlite",
  flags = RSQLite::SQLITE_RO
)


# ------------------------------------------------------------
# 2. Database inventory
# ------------------------------------------------------------

clean_tables <- c(
  "nba_clean_schedule",
  "nba_clean_team_box",
  "nba_clean_player_box",
  "nba_clean_pbp"
)

nba_tables <- DBI::dbListTables(con) |>
  keep(~ str_detect(.x, "^nba_(raw|clean)_"))

database_inventory <- map_dfr(
  nba_tables,
  function(table_name) {
    
    tbl(con, table_name) |>
      summarise(
        rows = n(),
        unique_games = n_distinct(game_id),
        first_season = min(season),
        last_season = max(season)
      ) |>
      collect() |>
      mutate(
        table = table_name,
        columns = length(
          DBI::dbListFields(con, table_name)
        ),
        .before = 1
      )
  }
)

print(database_inventory, n = Inf, width = Inf)


# ------------------------------------------------------------
# 3. Primary key validation
# ------------------------------------------------------------

candidate_keys <- list(
  nba_clean_schedule = "game_id",
  nba_clean_team_box = c("game_id", "team_id"),
  nba_clean_player_box = c(
    "game_id", "team_id", "athlete_id"
  ),
  nba_clean_pbp = c("game_id", "id")
)

primary_key_validation <- imap_dfr(
  candidate_keys,
  function(keys, table_name) {
    
    key_table <- tbl(con, table_name) |>
      select(all_of(keys))
    
    total_rows <- key_table |>
      summarise(n = n()) |>
      collect() |>
      pull(n)
    
    unique_keys <- key_table |>
      distinct() |>
      summarise(n = n()) |>
      collect() |>
      pull(n)
    
    missing_keys <- key_table |>
      filter(if_any(everything(), is.na)) |>
      summarise(n = n()) |>
      collect() |>
      pull(n)
    
    tibble(
      table = table_name,
      total_rows = total_rows,
      unique_keys = unique_keys,
      duplicate_keys = total_rows - unique_keys,
      missing_keys = missing_keys
    )
  }
)

print(primary_key_validation, width = Inf)


# ------------------------------------------------------------
# 4. Foreign key validation
# ------------------------------------------------------------

schedule_keys <- tbl(con, "nba_clean_schedule") |>
  select(game_id)

schedule_team_keys <- union_all(
  tbl(con, "nba_clean_schedule") |>
    transmute(game_id, team_id = home_id),
  tbl(con, "nba_clean_schedule") |>
    transmute(game_id, team_id = away_id)
) |>
  distinct()

team_keys <- tbl(con, "nba_clean_team_box") |>
  select(game_id, team_id)

player_keys <- tbl(con, "nba_clean_player_box") |>
  select(game_id, team_id)

pbp_keys <- tbl(con, "nba_clean_pbp") |>
  select(game_id)

validate_relationship <- function(
    child, parent, keys, relationship) {
  
  total_rows <- child |>
    summarise(n = n()) |>
    collect() |>
    pull(n)
  
  orphan_rows <- child |>
    anti_join(parent, by = keys) |>
    summarise(n = n()) |>
    collect() |>
    pull(n)
  
  tibble(
    relationship = relationship,
    total_rows = total_rows,
    matched_rows = total_rows - orphan_rows,
    orphan_rows = orphan_rows,
    match_pct = 100 *
      (total_rows - orphan_rows) / total_rows
  )
}

foreign_key_validation <- bind_rows(
  validate_relationship(
    team_keys,
    schedule_team_keys,
    c("game_id", "team_id"),
    "Team -> Schedule"
  ),
  validate_relationship(
    player_keys,
    schedule_team_keys,
    c("game_id", "team_id"),
    "Player -> Schedule"
  ),
  validate_relationship(
    player_keys,
    team_keys,
    c("game_id", "team_id"),
    "Player -> Team"
  ),
  validate_relationship(
    pbp_keys,
    schedule_keys,
    "game_id",
    "PBP -> Schedule"
  )
)

print(foreign_key_validation, width = Inf)


# ------------------------------------------------------------
# 5. Historical game coverage
# ------------------------------------------------------------

completed_games <- tbl(con, "nba_clean_schedule") |>
  filter(status_type_completed == 1L) |>
  select(season, game_id)

seasonal_game_coverage <- map_dfr(
  setdiff(clean_tables, "nba_clean_schedule"),
  function(table_name) {
    
    observed_games <- tbl(con, table_name) |>
      distinct(game_id) |>
      mutate(available = 1L)
    
    completed_games |>
      left_join(observed_games, by = "game_id") |>
      group_by(season) |>
      summarise(
        expected_games = n(),
        available_games = sum(
          coalesce(available, 0L)
        ),
        .groups = "drop"
      ) |>
      collect() |>
      mutate(
        dataset = table_name,
        missing_games = expected_games - available_games,
        coverage_pct = 100 * available_games / expected_games,
        .before = 1
      )
  }
)

overall_game_coverage <- seasonal_game_coverage |>
  group_by(dataset) |>
  summarise(
    expected_games = sum(expected_games),
    available_games = sum(available_games),
    missing_games = sum(missing_games),
    coverage_pct = 100 * available_games / expected_games,
    .groups = "drop"
  )

print(overall_game_coverage, width = Inf)


# ------------------------------------------------------------
# 6. Variable-level missingness
# ------------------------------------------------------------

variable_missingness <- map_dfr(
  clean_tables,
  function(table_name) {
    
    tbl(con, table_name) |>
      summarise(
        total_rows = n(),
        across(
          everything(),
          ~ sum(if_else(is.na(.x), 1L, 0L))
        )
      ) |>
      collect() |>
      pivot_longer(
        cols = -total_rows,
        names_to = "variable",
        values_to = "missing_n"
      ) |>
      mutate(
        dataset = table_name,
        missing_pct = 100 * missing_n / total_rows,
        .before = 1
      )
  }
) |>
  arrange(dataset, desc(missing_pct))

missingness_summary <- variable_missingness |>
  group_by(dataset) |>
  summarise(
    variables = n(),
    complete_variables = sum(missing_n == 0),
    partially_missing_variables = sum(
      missing_pct > 0 & missing_pct < 100
    ),
    entirely_missing_variables = sum(
      missing_pct == 100
    ),
    .groups = "drop"
  )

print(missingness_summary, width = Inf)


# ------------------------------------------------------------
# 7. Scheduling chronology
# ------------------------------------------------------------

schedule <- tbl(con, "nba_clean_schedule") |>
  filter(status_type_completed == 1L) |>
  select(
    season, game_id, game_date, game_date_time,
    home_id, away_id, home_score, away_score,
    venue_id, venue_full_name, venue_address_city,
    neutral_site
  ) |>
  collect() |>
  mutate(
    game_date = as.Date(
      game_date, origin = "1970-01-01"
    ),
    game_date_time = as.POSIXct(
      game_date_time,
      origin = "1970-01-01",
      tz = "America/New_York"
    )
  )

team_schedule <- schedule |>
  pivot_longer(
    cols = c(home_id, away_id),
    names_to = "side",
    values_to = "team_id"
  )

same_day_conflicts <- team_schedule |>
  count(season, team_id, game_date) |>
  filter(n > 1)

chronology_summary <- tibble(
  completed_games = nrow(schedule),
  team_games = nrow(team_schedule),
  missing_dates = sum(is.na(schedule$game_date)),
  missing_timestamps = sum(
    is.na(schedule$game_date_time)
  ),
  same_day_conflicts = nrow(same_day_conflicts),
  duplicate_team_games = sum(
    duplicated(team_schedule[c("game_id", "team_id")])
  )
)

print(chronology_summary, width = Inf)


# ------------------------------------------------------------
# 8. Score validation
# ------------------------------------------------------------

score_validation <- schedule |>
  group_by(season) |>
  summarise(
    games = n(),
    missing_scores = sum(
      is.na(home_score) | is.na(away_score)
    ),
    nonpositive_scores = sum(
      home_score <= 0 | away_score <= 0,
      na.rm = TRUE
    ),
    tied_games = sum(
      home_score == away_score,
      na.rm = TRUE
    ),
    same_team = sum(home_id == away_id),
    .groups = "drop"
  )

print(score_validation, n = Inf, width = Inf)


# ------------------------------------------------------------
# 9. Geographic coverage
# ------------------------------------------------------------

geographic_coverage <- schedule |>
  group_by(season) |>
  summarise(
    games = n(),
    missing_venue_id = sum(
      is.na(venue_id) | venue_id <= 0
    ),
    missing_venue_name = sum(
      is.na(venue_full_name) |
        str_trim(venue_full_name) == ""
    ),
    missing_city = sum(
      is.na(venue_address_city) |
        str_trim(venue_address_city) == ""
    ),
    missing_neutral_status = sum(is.na(neutral_site)),
    neutral_games = sum(neutral_site == 1L, na.rm = TRUE),
    .groups = "drop"
  )

print(geographic_coverage, n = Inf, width = Inf)


# ------------------------------------------------------------
# 10. Routine SQLite integrity check
# ------------------------------------------------------------

sqlite_integrity <- DBI::dbGetQuery(
  con,
  "PRAGMA quick_check;"
)

print(sqlite_integrity)

# A full PRAGMA integrity_check was performed during
# the original historical investigation.
# quick_check is used for routine assessments.


# ------------------------------------------------------------
# 11. Final validation
# ------------------------------------------------------------

validation_summary <- tibble(
  primary_keys_passed = all(
    primary_key_validation$duplicate_keys == 0 &
      primary_key_validation$missing_keys == 0
  ),
  
  critical_relationships_passed = all(
    foreign_key_validation |>
      filter(relationship != "Player -> Team") |>
      pull(orphan_rows) == 0
  ),
  
  chronology_passed = all(
    chronology_summary$missing_dates == 0,
    chronology_summary$missing_timestamps == 0,
    chronology_summary$same_day_conflicts == 0,
    chronology_summary$duplicate_team_games == 0
  ),
  
  scores_passed = all(
    score_validation$missing_scores == 0,
    score_validation$nonpositive_scores == 0,
    score_validation$tied_games == 0,
    score_validation$same_team == 0
  ),
  
  sqlite_quick_check_passed = identical(
    sqlite_integrity[[1]],
    "ok"
  )
)

print(validation_summary, width = Inf)


# ------------------------------------------------------------
# 12. Save repeatable assessment reports
# ------------------------------------------------------------

audit_dir <- file.path(
  "results", "validation", "nba", "current"
)

dir.create(
  audit_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

audit_results <- list(
  database_inventory = database_inventory,
  primary_key_validation = primary_key_validation,
  foreign_key_validation = foreign_key_validation,
  seasonal_game_coverage = seasonal_game_coverage,
  overall_game_coverage = overall_game_coverage,
  variable_missingness = variable_missingness,
  missingness_summary = missingness_summary,
  chronology_summary = chronology_summary,
  score_validation = score_validation,
  geographic_coverage = geographic_coverage,
  sqlite_integrity = sqlite_integrity,
  validation_summary = validation_summary
)

iwalk(
  audit_results,
  function(data, name) {
    readr::write_csv(
      data,
      file.path(audit_dir, paste0(name, ".csv"))
    )
  }
)


# ------------------------------------------------------------
# 13. Close database connection and enforce validation
# ------------------------------------------------------------

DBI::dbDisconnect(con)

stopifnot(
  all(unlist(validation_summary))
)

message("NBA database assessment completed successfully.")