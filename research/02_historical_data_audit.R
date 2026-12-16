# Historical database inventory

library(tidyverse)
library(DBI)
library(RSQLite)
library(dbplyr)

source("R/database.R")

con <- connect_database()

database_inventory <- map_dfr(
  DBI::dbListTables(con),
  function(table_name) {
    
    tbl(con, table_name) |>
      summarise(
        rows = n(),
        seasons = n_distinct(season),
        games = n_distinct(game_id)
      ) |>
      collect() |>
      mutate(
        table = table_name,
        .before = 1
      )
  }
)

print(database_inventory, n = Inf, width = Inf)

# Historical game coverage by season

historical_coverage <- map_dfr(
  c("schedule", "team_box", "player_box", "pbp"),
  function(name) {
    
    tbl(con, paste0("nba_clean_", name)) |>
      group_by(season) |>
      summarise(
        games = n_distinct(game_id),
        .groups = "drop"
      ) |>
      collect() |>
      mutate(dataset = name)
  }
) |>
  pivot_wider(
    names_from = dataset,
    values_from = games
  ) |>
  arrange(season)

print(historical_coverage, n = Inf, width = Inf)

# Assess completed game coverage across historical seasons

completed_coverage <- tbl(con, "nba_clean_schedule") |>
  filter(status_type_completed == 1L) |>
  group_by(season) |>
  summarise(
    completed_games = n_distinct(game_id),
    .groups = "drop"
  ) |>
  collect() |>
  left_join(historical_coverage, by = "season") |>
  mutate(
    incomplete_games = schedule - completed_games,
    missing_team = completed_games - team_box,
    missing_player = completed_games - player_box,
    missing_pbp = completed_games - pbp,
    team_coverage = 100 * team_box / completed_games,
    player_coverage = 100 * player_box / completed_games,
    pbp_coverage = 100 * pbp / completed_games
  ) |>
  select(-schedule, -team_box, -player_box, -pbp)

print(completed_coverage, n = Inf, width = Inf)

# Examine historical game classifications

game_classifications <- tbl(con, "nba_clean_schedule") |>
  group_by(season_type, status_type_name) |>
  summarise(
    games = n(),
    .groups = "drop"
  ) |>
  collect() |>
  arrange(season_type, desc(games))

print(game_classifications, n = Inf)

# Identify all historical team identities

historical_teams <- tbl(con, "nba_clean_schedule") |>
  select(
    home_id,
    home_display_name,
    away_id,
    away_display_name
  ) |>
  distinct() |>
  collect() |>
  pivot_longer(
    cols = everything(),
    names_to = c("side", ".value"),
    names_pattern = "(home|away)_(.*)"
  ) |>
  distinct(id, display_name) |>
  arrange(id, display_name)

print(historical_teams, n = Inf)

# Investigate non-franchise games remaining in cleaned data

remaining_exhibitions <- tbl(con, "nba_clean_schedule") |>
  filter(
    home_id %in% c(111386L, 111387L) |
      away_id %in% c(111386L, 111387L)
  ) |>
  select(
    season,
    game_id,
    game_date,
    season_type,
    home_id,
    home_display_name,
    away_id,
    away_display_name,
    notes_headline
  ) |>
  collect() |>
  mutate(
    game_date = as.Date(game_date, origin = "1970-01-01")
  ) |>
  arrange(game_date)

print(remaining_exhibitions, n = Inf, width = Inf)

# Remove confirmed exhibition games from cleaned database

exhibition_ids <- c(
  401018033L,
  401098038L,
  401197814L
)

clean_tables <- c(
  "nba_clean_pbp",
  "nba_clean_player_box",
  "nba_clean_team_box",
  "nba_clean_schedule"
)

exhibition_removal <- DBI::dbWithTransaction(con, {
  
  map_dfr(clean_tables, function(table_name) {
    
    deleted_rows <- DBI::dbExecute(
      con,
      paste0(
        "DELETE FROM ", table_name,
        " WHERE game_id IN (",
        paste(exhibition_ids, collapse = ", "),
        ");"
      )
    )
    
    tibble(
      table = table_name,
      removed_rows = deleted_rows
    )
  })
})

print(exhibition_removal, n = Inf)

# Verify exhibition removal from raw and cleaned tables

exhibition_verification <- map_dfr(
  c("nba_raw", "nba_clean"),
  function(prefix) {
    
    map_dfr(
      c("schedule", "team_box", "player_box", "pbp"),
      function(dataset) {
        
        table_name <- paste(prefix, dataset, sep = "_")
        
        tbl(con, table_name) |>
          filter(game_id %in% !!exhibition_ids) |>
          summarise(
            exhibition_games = n_distinct(game_id),
            exhibition_rows = n()
          ) |>
          collect() |>
          mutate(table = table_name, .before = 1)
      }
    )
  }
)

print(exhibition_verification, n = Inf)

# Audit SQLite column storage types

schema_audit <- map_dfr(
  clean_tables,
  function(table_name) {
    
    DBI::dbGetQuery(
      con,
      paste0("PRAGMA table_info(", table_name, ");")
    ) |>
      as_tibble() |>
      transmute(
        table = table_name,
        variable = name,
        declared_type = type,
        not_null = notnull,
        primary_key = pk
      )
  }
)

schema_summary <- schema_audit |>
  count(table, declared_type, name = "variables")

print(schema_summary, n = Inf)

# Verify actual storage types for critical schedule variables

critical_schedule_variables <- c(
  "game_id",
  "season",
  "season_type",
  "game_date",
  "game_date_time",
  "home_id",
  "away_id",
  "home_score",
  "away_score",
  "status_type_completed"
)

schedule_type_audit <- map_dfr(
  critical_schedule_variables,
  function(variable) {
    
    column <- DBI::dbQuoteIdentifier(con, variable)
    
    query <- paste0(
      "SELECT typeof(", column, ") AS storage_type, ",
      "COUNT(*) AS observations ",
      "FROM nba_clean_schedule ",
      "GROUP BY typeof(", column, ");"
    )
    
    DBI::dbGetQuery(con, query) |>
      as_tibble() |>
      mutate(variable = variable, .before = 1)
  }
) |>
  left_join(
    schema_audit |>
      filter(table == "nba_clean_schedule") |>
      select(variable, declared_type),
    by = "variable"
  ) |>
  select(variable, declared_type, storage_type, observations)

print(schedule_type_audit, n = Inf)

# Audit critical supplementary data storage types

critical_variables <- list(
  
  nba_clean_team_box = c(
    "game_id",
    "team_id",
    "season",
    "game_date",
    "team_score",
    "field_goals_made",
    "field_goals_attempted",
    "rebounds",
    "turnovers"
  ),
  
  nba_clean_player_box = c(
    "game_id",
    "team_id",
    "athlete_id",
    "season",
    "minutes",
    "points",
    "did_not_play",
    "minutes_imputed"
  ),
  
  nba_clean_pbp = c(
    "game_id",
    "id",
    "season",
    "game_spread",
    "home_team_spread",
    "game_spread_available"
  )
)

supplementary_type_audit <- imap_dfr(
  critical_variables,
  function(variables, table_name) {
    
    variables <- intersect(
      variables,
      DBI::dbListFields(con, table_name)
    )
    
    map_dfr(variables, function(variable) {
      
      column <- DBI::dbQuoteIdentifier(con, variable)
      
      query <- paste0(
        "SELECT typeof(", column, ") AS storage_type, ",
        "COUNT(*) AS observations ",
        "FROM ", table_name, " ",
        "GROUP BY typeof(", column, ");"
      )
      
      DBI::dbGetQuery(con, query) |>
        as_tibble() |>
        mutate(
          table = table_name,
          variable = variable,
          .before = 1
        )
    })
  }
) |>
  left_join(
    schema_audit |>
      select(table, variable, declared_type),
    by = c("table", "variable")
  ) |>
  select(
    table, variable, declared_type,
    storage_type, observations
  )

print(supplementary_type_audit, n = Inf, width = Inf)

# Assess historical player performance missingness

player_missingness <- tbl(con, "nba_clean_player_box") |>
  group_by(season) |>
  summarise(
    observations = n(),
    
    missing_minutes = sum(
      if_else(is.na(minutes), 1L, 0L)
    ),
    
    missing_points = sum(
      if_else(is.na(points), 1L, 0L)
    ),
    
    dnp_records = sum(
      if_else(did_not_play == 1L, 1L, 0L)
    ),
    
    imputed_minutes = sum(
      if_else(minutes_imputed == 1L, 1L, 0L)
    ),
    
    .groups = "drop"
  ) |>
  collect() |>
  mutate(
    missing_minutes_pct = 100 * missing_minutes / observations,
    missing_points_pct = 100 * missing_points / observations,
    imputed_minutes_pct = 100 * imputed_minutes / observations
  ) |>
  arrange(season)

print(player_missingness, n = Inf, width = Inf)

# Investigate participation indicators for missing player minutes

missing_minutes_patterns <- tbl(con, "nba_clean_player_box") |>
  filter(is.na(minutes)) |>
  group_by(
    season,
    did_not_play,
    active,
    starter,
    points_missing = is.na(points),
    fga_missing = is.na(field_goals_attempted),
    rebounds_missing = is.na(rebounds),
    assists_missing = is.na(assists)
  ) |>
  summarise(
    observations = n(),
    .groups = "drop"
  ) |>
  collect() |>
  arrange(season, desc(observations))

print(missing_minutes_patterns, n = Inf, width = Inf)

# Investigate team-level minute accounting

team_minutes_audit <- tbl(con, "nba_clean_player_box") |>
  group_by(season, game_id, team_id) |>
  summarise(
    recorded_minutes = sum(minutes, na.rm = TRUE),
    missing_records = sum(
      if_else(is.na(minutes), 1L, 0L)
    ),
    player_records = n(),
    .groups = "drop"
  ) |>
  collect() |>
  mutate(
    implied_overtime = pmax(
      0,
      round((recorded_minutes - 240) / 25)
    ),
    implied_expected_minutes = 240 + 25 * implied_overtime,
    minute_difference = recorded_minutes - implied_expected_minutes,
    within_tolerance = abs(minute_difference) <= 5
  )

minute_accounting_summary <- team_minutes_audit |>
  group_by(season) |>
  summarise(
    team_games = n(),
    games_with_missing = sum(missing_records > 0),
    mean_recorded_minutes = mean(recorded_minutes),
    within_tolerance_pct = 100 * mean(within_tolerance),
    missing_but_accounted = sum(
      missing_records > 0 & within_tolerance
    ),
    missing_not_accounted = sum(
      missing_records > 0 & !within_tolerance
    ),
    .groups = "drop"
  )

print(minute_accounting_summary, n = Inf, width = Inf)

# Identify variables for independent game-duration verification

duration_variables <- schema_audit |>
  filter(
    str_detect(
      variable,
      regex(
        "period|quarter|overtime|linescore|clock|half|duration",
        ignore_case = TRUE
      )
    )
  ) |>
  select(
    table,
    variable,
    declared_type
  ) |>
  arrange(table, variable)

print(duration_variables, n = Inf, width = Inf)

# Assess historical game-duration recording

game_duration_summary <- tbl(con, "nba_clean_schedule") |>
  filter(status_type_completed == 1L) |>
  group_by(
    season,
    format_regulation_periods,
    status_period
  ) |>
  summarise(
    games = n(),
    .groups = "drop"
  ) |>
  collect() |>
  arrange(season, status_period)

print(game_duration_summary, n = Inf, width = Inf)

# Independently verify team-level player-minute accounting

game_durations <- tbl(con, "nba_clean_schedule") |>
  filter(status_type_completed == 1L) |>
  select(game_id, status_period, format_regulation_periods) |>
  collect() |>
  mutate(
    valid_duration = format_regulation_periods == 4 &
      status_period >= 4,

    overtime_periods = if_else(
      valid_duration,
      status_period - 4,
      NA_real_
    ),

    expected_minutes = 240 + 25 * overtime_periods
  )

verified_minutes_audit <- team_minutes_audit |>
  left_join(game_durations, by = "game_id") |>
  mutate(
    minute_deficit = expected_minutes - recorded_minutes,
    duration_available = !is.na(expected_minutes),
    verified_accounting = duration_available &
      abs(minute_deficit) <= 5
  )

verified_minutes_summary <- verified_minutes_audit |>
  group_by(season) |>
  summarise(
    team_games = n(),
    unavailable_duration = sum(!duration_available),
    games_with_missing = sum(missing_records > 0),
    accounting_pass_pct = 100 * mean(verified_accounting),
    missing_but_accounted = sum(
      missing_records > 0 & verified_accounting
    ),
    missing_not_accounted = sum(
      missing_records > 0 & !verified_accounting
    ),
    .groups = "drop"
  )

print(verified_minutes_summary, n = Inf, width = Inf)

# Cross-validate schedule and play-by-play game duration

pbp_game_durations <- tbl(con, "nba_clean_pbp") |>
  group_by(game_id) |>
  summarise(
    pbp_final_period = max(period_number, na.rm = TRUE),
    .groups = "drop"
  ) |>
  collect()

duration_comparison <- game_durations |>
  left_join(pbp_game_durations, by = "game_id") |>
  mutate(
    duration_status = case_when(
      is.na(pbp_final_period) ~ "PBP unavailable",
      status_period == pbp_final_period ~ "Agreement",
      TRUE ~ "Disagreement"
    )
  )

duration_agreement_summary <- duration_comparison |>
  count(duration_status, name = "games") |>
  mutate(
    percentage = 100 * games / sum(games)
  )

print(duration_agreement_summary, n = Inf)

duration_comparison |>
  filter(duration_status == "Disagreement") |>
  print(n = Inf, width = Inf)

# Investigate conflicting game-duration measurements

duration_discrepancies <- duration_comparison |>
  filter(duration_status == "Disagreement") |>
  select(
    game_id,
    status_period,
    pbp_final_period
  ) |>
  inner_join(
    team_minutes_audit |>
      select(
        season,
        game_id,
        team_id,
        recorded_minutes,
        missing_records
      ),
    by = "game_id"
  ) |>
  mutate(
    schedule_expected = if_else(
      status_period >= 4,
      240 + 25 * (status_period - 4),
      NA_real_
    ),
    pbp_expected = if_else(
      pbp_final_period >= 4,
      240 + 25 * (pbp_final_period - 4),
      NA_real_
    ),
    schedule_error = abs(
      recorded_minutes - schedule_expected
    ),
    pbp_error = abs(
      recorded_minutes - pbp_expected
    )
  ) |>
  arrange(season, game_id, team_id)

print(duration_discrepancies, n = Inf, width = Inf)

# Identify conservative zero-minute imputation candidates

eligible_team_games <- verified_minutes_audit |>
  filter(verified_accounting) |>
  inner_join(
    duration_comparison |>
      filter(duration_status == "Agreement") |>
      select(game_id),
    by = "game_id"
  ) |>
  select(game_id, team_id)

missing_player_records <- tbl(con, "nba_clean_player_box") |>
  filter(is.na(minutes)) |>
  collect()

minute_imputation_candidates <- missing_player_records |>
  filter(
    starter == 0L,
    is.na(points),
    is.na(field_goals_attempted),
    is.na(free_throws_attempted),
    is.na(rebounds),
    is.na(assists),
    is.na(steals),
    is.na(blocks),
    is.na(turnovers),
    is.na(fouls)
  ) |>
  semi_join(
    eligible_team_games,
    by = c("game_id", "team_id")
  )

imputation_impact <- missing_player_records |>
  count(season, name = "original_missing") |>
  left_join(
    minute_imputation_candidates |>
      count(season, name = "eligible"),
    by = "season"
  ) |>
  mutate(
    eligible = coalesce(eligible, 0L),
    remaining_missing = original_missing - eligible,
    recovery_pct = 100 * eligible / original_missing
  )

print(imputation_impact, n = Inf, width = Inf)

# Test inferred zero-minute imputation on the 2005–06 season

source("R/preprocessing.R")

test_datasets <- list(
  schedule = tbl(con, "nba_clean_schedule") |>
    filter(season == 2006) |>
    collect(),
  
  player_box = tbl(con, "nba_clean_player_box") |>
    filter(season == 2006) |>
    collect(),
  
  pbp = tbl(con, "nba_clean_pbp") |>
    filter(season == 2006) |>
    select(game_id, period_number) |>
    collect()
)

test_inferred_minutes <- infer_zero_minutes(test_datasets)

tibble(
  original_rows = nrow(test_datasets$player_box),
  updated_rows = nrow(test_inferred_minutes),
  original_missing = sum(is.na(test_datasets$player_box$minutes)),
  inferred_minutes = sum(test_inferred_minutes$minutes_inferred),
  remaining_missing = sum(is.na(test_inferred_minutes$minutes)),
  total_imputed = sum(test_inferred_minutes$minutes_imputed)
) |>
  print(width = Inf)

# Validate inferred zero-minute imputation across all seasons

source("R/preprocessing.R")

historical_imputation_test <- map_dfr(
  2006:2025,
  function(yr) {
    
    message("Testing season: ", yr)
    
    season_data <- list(
      schedule = tbl(con, "nba_clean_schedule") |>
        filter(season == !!yr) |>
        collect(),
      
      player_box = tbl(con, "nba_clean_player_box") |>
        filter(season == !!yr) |>
        collect(),
      
      pbp = tbl(con, "nba_clean_pbp") |>
        filter(season == !!yr) |>
        select(game_id, period_number) |>
        collect()
    )
    
    updated <- infer_zero_minutes(season_data)
    
    tibble(
      season = yr,
      original_rows = nrow(season_data$player_box),
      updated_rows = nrow(updated),
      original_missing = sum(is.na(season_data$player_box$minutes)),
      inferred_minutes = sum(updated$minutes_inferred),
      remaining_missing = sum(is.na(updated$minutes)),
      rows_preserved = original_rows == updated_rows,
      accounting_pass = original_missing ==
        inferred_minutes + remaining_missing
    )
  }
)

print(historical_imputation_test, n = Inf, width = Inf)

# Add historical imputation provenance column

if (!"minutes_inferred" %in%
    DBI::dbListFields(con, "nba_clean_player_box")) {
  
  DBI::dbExecute(
    con,
    paste(
      "ALTER TABLE nba_clean_player_box",
      "ADD COLUMN minutes_inferred INTEGER",
      "NOT NULL DEFAULT 0;"
    )
  )
}

tbl(con, "nba_clean_player_box") |>
  count(minutes_inferred) |>
  collect() |>
  print()

# Apply validated historical zero-minute imputations

imputation_keys <- minute_imputation_candidates |>
  select(game_id, team_id, athlete_id) |>
  distinct()

stopifnot(
  nrow(imputation_keys) ==
    sum(historical_imputation_test$inferred_minutes)
)

historical_imputation_update <- DBI::dbWithTransaction(con, {
  
  DBI::dbWriteTable(
    con,
    "minute_imputation_keys",
    imputation_keys,
    temporary = TRUE,
    overwrite = TRUE
  )
  
  updated_rows <- DBI::dbExecute(
    con,
    "
    UPDATE nba_clean_player_box
    SET minutes = 0,
        minutes_imputed = 1,
        minutes_inferred = 1
    WHERE minutes IS NULL
      AND EXISTS (
        SELECT 1
        FROM minute_imputation_keys AS k
        WHERE k.game_id = nba_clean_player_box.game_id
          AND k.team_id = nba_clean_player_box.team_id
          AND k.athlete_id = nba_clean_player_box.athlete_id
      );
    "
  )
  
  stopifnot(updated_rows == nrow(imputation_keys))
  
  DBI::dbRemoveTable(con, "minute_imputation_keys")
  
  updated_rows
})

print(historical_imputation_update)

# Verify historical minute imputation integrity

final_minute_audit <- tbl(con, "nba_clean_player_box") |>
  summarise(
    total_records = n(),
    
    missing_minutes = sum(
      if_else(is.na(minutes), 1L, 0L)
    ),
    
    inferred_minutes = sum(minutes_inferred),
    
    total_imputed = sum(minutes_imputed),
    
    invalid_inferred = sum(
      if_else(
        minutes_inferred == 1L &
          (is.na(minutes) |
             minutes != 0 |
             minutes_imputed != 1L),
        1L,
        0L
      )
    )
  ) |>
  collect() |>
  mutate(
    missing_pct = 100 * missing_minutes / total_records
  )

print(final_minute_audit, width = Inf)

# Classify unresolved player-minute missingness

unresolved_minutes <- tbl(con, "nba_clean_player_box") |>
  filter(is.na(minutes)) |>
  collect() |>
  left_join(
    duration_comparison |>
      select(game_id, duration_status),
    by = "game_id"
  ) |>
  left_join(
    verified_minutes_audit |>
      select(game_id, team_id, verified_accounting),
    by = c("game_id", "team_id")
  ) |>
  mutate(
    missingness_reason = case_when(
      !is.na(points) |
        !is.na(field_goals_attempted) |
        !is.na(rebounds) |
        !is.na(assists) ~ "Recorded performance",
      
      starter == 1L ~ "Recorded starter",
      
      is.na(duration_status) |
        duration_status == "PBP unavailable" ~ "Unavailable duration",
      
      duration_status == "Disagreement" ~ "Conflicting duration",
      
      is.na(verified_accounting) |
        !verified_accounting ~ "Failed minute accounting",
      
      TRUE ~ "Other unresolved condition"
    )
  )

unresolved_minutes_summary <- unresolved_minutes |>
  count(
    season,
    missingness_reason,
    name = "observations"
  ) |>
  arrange(season, desc(observations))

print(unresolved_minutes_summary, n = Inf, width = Inf)

# Save historical player-minute assessment results

minute_audit_dir <- file.path(
  "results",
  "validation",
  "nba",
  "historical",
  "player_minutes"
)

dir.create(
  minute_audit_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

minute_audit_results <- list(
  original_missingness = player_missingness,
  missingness_patterns = missing_minutes_patterns,
  preliminary_accounting = minute_accounting_summary,
  verified_accounting = verified_minutes_summary,
  duration_agreement = duration_agreement_summary,
  duration_discrepancies = duration_discrepancies,
  imputation_impact = imputation_impact,
  historical_function_validation = historical_imputation_test,
  final_imputation_audit = final_minute_audit,
  unresolved_missingness = unresolved_minutes_summary
)

iwalk(
  minute_audit_results,
  function(data, name) {
    readr::write_csv(
      data,
      file.path(
        minute_audit_dir,
        paste0(name, ".csv")
      )
    )
  }
)

list.files(minute_audit_dir)

# Assess game-level betting spread availability

game_spread_audit <- tbl(con, "nba_clean_pbp") |>
  group_by(season, game_id) |>
  summarise(
    pbp_events = n(),
    
    available_events = sum(
      if_else(game_spread_available == 1L, 1L, 0L)
    ),
    
    unique_game_spreads = n_distinct(game_spread),
    
    unique_home_spreads = n_distinct(home_team_spread),
    
    .groups = "drop"
  ) |>
  collect() |>
  mutate(
    spread_available = available_events > 0,
    
    spread_consistent = unique_game_spreads == 1 &
      unique_home_spreads == 1
  )

spread_coverage_summary <- game_spread_audit |>
  group_by(season) |>
  summarise(
    pbp_games = n(),
    games_with_spread = sum(spread_available),
    games_without_spread = sum(!spread_available),
    inconsistent_spreads = sum(
      spread_available & !spread_consistent
    ),
    .groups = "drop"
  ) |>
  left_join(
    completed_coverage |>
      select(season, completed_games),
    by = "season"
  ) |>
  mutate(
    completed_games = completed_games -
      if_else(season %in% c(2018L, 2019L, 2020L), 1L, 0L),
    
    coverage_pct = 100 * games_with_spread / completed_games
  )

print(spread_coverage_summary, n = Inf, width = Inf)

# Investigate historical betting spread conventions

game_spreads <- tbl(con, "nba_clean_pbp") |>
  filter(game_spread_available == 1L) |>
  group_by(season, game_id) |>
  summarise(
    game_spread = min(game_spread, na.rm = TRUE),
    home_team_spread = min(home_team_spread, na.rm = TRUE),
    .groups = "drop"
  ) |>
  collect()

spread_distribution <- game_spreads |>
  summarise(
    games = n(),
    
    min_game_spread = min(game_spread, na.rm = TRUE),
    max_game_spread = max(game_spread, na.rm = TRUE),
    
    min_home_spread = min(home_team_spread, na.rm = TRUE),
    max_home_spread = max(home_team_spread, na.rm = TRUE),
    
    negative_game_spreads = sum(game_spread < 0, na.rm = TRUE),
    negative_home_spreads = sum(home_team_spread < 0, na.rm = TRUE),
    positive_home_spreads = sum(home_team_spread > 0, na.rm = TRUE),
    zero_home_spreads = sum(home_team_spread == 0, na.rm = TRUE),
    
    magnitude_mismatches = sum(
      abs(game_spread) != abs(home_team_spread),
      na.rm = TRUE
    )
  )

print(spread_distribution, width = Inf)

print(
  summary(game_spreads[, c("game_spread", "home_team_spread")])
)

# Investigate spread direction using actual game outcomes

game_outcomes <- tbl(con, "nba_clean_schedule") |>
  filter(status_type_completed == 1L) |>
  select(
    game_id,
    home_id,
    away_id,
    home_score,
    away_score
  ) |>
  collect() |>
  mutate(
    actual_margin = home_score - away_score
  )

spread_outcomes <- game_spreads |>
  inner_join(game_outcomes, by = "game_id")

spread_direction_summary <- spread_outcomes |>
  summarise(
    games = n(),
    
    mean_actual_margin = mean(actual_margin),
    
    cor_game_spread = cor(
      game_spread, actual_margin
    ),
    
    cor_home_spread = cor(
      home_team_spread, actual_margin
    ),
    
    rmse_positive_home = sqrt(
      mean((actual_margin - home_team_spread)^2)
    ),
    
    rmse_negative_home = sqrt(
      mean((actual_margin + home_team_spread)^2)
    ),
    
    same_spread_sign = sum(
      game_spread == home_team_spread
    ),
    
    opposite_spread_sign = sum(
      game_spread == -home_team_spread &
        game_spread != 0
    )
  )

print(spread_direction_summary, width = Inf)

# Assess historical betting spread calibration

market_calibration <- spread_outcomes |>
  mutate(
    market_margin = home_team_spread,
    market_residual = actual_margin - market_margin
  ) |>
  group_by(season) |>
  summarise(
    games = n(),
    
    mean_actual_margin = mean(actual_margin),
    
    mean_market_margin = mean(market_margin),
    
    mean_residual = mean(market_residual),
    
    residual_sd = sd(market_residual),
    
    correlation = cor(
      market_margin, actual_margin
    ),
    
    mae = mean(abs(market_residual)),
    
    rmse = sqrt(mean(market_residual^2)),
    
    .groups = "drop"
  ) |>
  arrange(season)

print(market_calibration, n = Inf, width = Inf)

# Assess linear market calibration by season

market_calibration_models <- spread_outcomes |>
  group_by(season) |>
  group_modify(function(data, key) {
    
    model <- lm(
      actual_margin ~ home_team_spread,
      data = data
    )
    
    tibble(
      games = nrow(data),
      intercept = unname(coef(model)[1]),
      slope = unname(coef(model)[2]),
      r_squared = summary(model)$r.squared,
      residual_se = sigma(model)
    )
  }) |>
  ungroup()

print(market_calibration_models, n = Inf, width = Inf)

# Assess market calibration across spread magnitudes

market_conditional_calibration <- spread_outcomes |>
  mutate(
    market_margin = home_team_spread,
    market_residual = actual_margin - market_margin,
    
    spread_group = cut(
      market_margin,
      breaks = c(
        -Inf, -10, -5, -2, 2, 5, 10, Inf
      ),
      labels = c(
        "Heavy away favorite",
        "Moderate away favorite",
        "Small away favorite",
        "Near even",
        "Small home favorite",
        "Moderate home favorite",
        "Heavy home favorite"
      ),
      include.lowest = TRUE
    )
  ) |>
  group_by(spread_group) |>
  summarise(
    games = n(),
    mean_market_margin = mean(market_margin),
    mean_actual_margin = mean(actual_margin),
    mean_residual = mean(market_residual),
    residual_sd = sd(market_residual),
    mae = mean(abs(market_residual)),
    rmse = sqrt(mean(market_residual^2)),
    .groups = "drop"
  )

print(
  market_conditional_calibration,
  n = Inf,
  width = Inf
)

# Save historical betting-market assessment results

market_audit_dir <- file.path(
  "results",
  "validation",
  "nba",
  "historical",
  "betting_market"
)

dir.create(
  market_audit_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

market_audit_results <- list(
  spread_coverage = spread_coverage_summary,
  spread_distribution = spread_distribution,
  spread_direction = spread_direction_summary,
  seasonal_calibration = market_calibration,
  linear_calibration = market_calibration_models,
  conditional_calibration = market_conditional_calibration
)

iwalk(
  market_audit_results,
  function(data, name) {
    readr::write_csv(
      data,
      file.path(
        market_audit_dir,
        paste0(name, ".csv")
      )
    )
  }
)

list.files(market_audit_dir)


# Validate historical game dates and timestamps

schedule_temporal_audit <- tbl(con, "nba_clean_schedule") |>
  filter(status_type_completed == 1L) |>
  select(
    season,
    game_id,
    game_date,
    game_date_time
  ) |>
  collect() |>
  restore_datetime() |>
  mutate(
    timestamp_date = as.Date(
      game_date_time,
      tz = "America/New_York"
    ),
    
    date_mismatch = game_date != timestamp_date,
    
    valid_season_year = year(game_date) %in% c(2005:2025) &
      (
        year(game_date) == season |
          year(game_date) == season - 1L
      )
  )

temporal_validation_summary <- schedule_temporal_audit |>
  group_by(season) |>
  summarise(
    games = n(),
    first_game = min(game_date),
    last_game = max(game_date),
    missing_dates = sum(is.na(game_date)),
    missing_timestamps = sum(is.na(game_date_time)),
    date_mismatches = sum(date_mismatch, na.rm = TRUE),
    invalid_season_year = sum(
      !valid_season_year,
      na.rm = TRUE
    ),
    duplicate_games = n() - n_distinct(game_id),
    .groups = "drop"
  )

print(
  temporal_validation_summary,
  n = Inf,
  width = Inf
)

# Validate team-level scheduling chronology

team_schedule_audit <- tbl(con, "nba_clean_schedule") |>
  filter(status_type_completed == 1L) |>
  select(
    season,
    game_id,
    game_date,
    game_date_time,
    home_id,
    away_id
  ) |>
  collect() |>
  restore_datetime() |>
  pivot_longer(
    cols = c(home_id, away_id),
    names_to = "game_side",
    values_to = "team_id"
  ) |>
  arrange(season, team_id, game_date_time)

team_date_conflicts <- team_schedule_audit |>
  group_by(season, team_id, game_date) |>
  summarise(
    games = n(),
    .groups = "drop"
  ) |>
  filter(games > 1)

team_chronology_summary <- tibble(
  total_team_games = nrow(team_schedule_audit),
  unique_teams = n_distinct(team_schedule_audit$team_id),
  same_day_conflicts = nrow(team_date_conflicts),
  duplicate_team_games = sum(
    duplicated(
      team_schedule_audit[c("game_id", "team_id")]
    )
  )
)

print(team_chronology_summary, width = Inf)

print(team_date_conflicts, n = Inf, width = Inf)  # Investigate conflicting historical game dates

same_day_game_ids <- team_schedule_audit |>
  semi_join(
    team_date_conflicts,
    by = c("season", "team_id", "game_date")
  ) |>
  pull(game_id) |>
  unique()

same_day_discrepancies <- tbl(con, "nba_clean_schedule") |>
  filter(game_id %in% !!same_day_game_ids) |>
  select(
    season,
    game_id,
    game_date,
    game_date_time,
    home_display_name,
    away_display_name,
    home_score,
    away_score,
    status_type_name,
    status_period,
    notes_headline
  ) |>
  collect() |>
  restore_datetime() |>
  arrange(game_date_time)

print(same_day_discrepancies, n = Inf, width = Inf)

# Investigate conflicting historical game dates

same_day_game_ids <- team_schedule_audit |>
  semi_join(
    team_date_conflicts,
    by = c("season", "team_id", "game_date")
  ) |>
  pull(game_id) |>
  unique()

same_day_discrepancies <- tbl(con, "nba_clean_schedule") |>
  filter(game_id %in% !!same_day_game_ids) |>
  select(
    season,
    game_id,
    game_date,
    game_date_time,
    home_display_name,
    away_display_name,
    home_score,
    away_score,
    status_type_name,
    status_period,
    notes_headline
  ) |>
  collect() |>
  restore_datetime() |>
  arrange(game_date_time)

print(same_day_discrepancies, n = Inf, width = Inf)

# Document externally verified game-date corrections

temporal_corrections <- tibble(
  game_id = 401161536L,
  season = 2020L,
  
  original_date = as.Date("2020-03-01"),
  corrected_date = as.Date("2020-02-29"),
  
  original_timestamp = as.POSIXct(
    "2020-03-01 07:30:00",
    tz = "America/New_York"
  ),
  
  corrected_timestamp = as.POSIXct(
    "2020-02-29 21:00:00",
    tz = "America/New_York"
  ),
  
  correction_reason = "Externally verified incorrect game date and time",
  
  date_source = paste0(
    "https://www.nba.com/game/",
    "gsw-vs-phx-0021900894"
  ),
  
  timestamp_source = paste0(
    "https://www.basketball-reference.com/",
    "leagues/NBA_2020_games-february.html"
  )
)

print(temporal_corrections, width = Inf)

# Apply verified temporal corrections to cleaned database

temporal_update <- DBI::dbWithTransaction(con, {
  
  map_dfr(clean_tables, function(table_name) {
    
    fields <- DBI::dbListFields(con, table_name)
    
    if (!all(c("game_date", "game_date_time") %in% fields)) {
      stop("Required temporal fields missing: ", table_name)
    }
    
    updated_rows <- DBI::dbExecute(
      con,
      paste0(
        "UPDATE ", table_name, " ",
        "SET game_date = ?, game_date_time = ? ",
        "WHERE game_id = ?;"
      ),
      params = list(
        as.numeric(temporal_corrections$corrected_date),
        as.numeric(temporal_corrections$corrected_timestamp),
        temporal_corrections$game_id
      )
    )
    
    tibble(
      table = table_name,
      updated_rows = updated_rows
    )
  })
})

print(temporal_update, n = Inf)

# Verify corrected historical scheduling chronology

corrected_team_schedule <- tbl(con, "nba_clean_schedule") |>
  filter(status_type_completed == 1L) |>
  select(
    season,
    game_id,
    game_date,
    game_date_time,
    home_id,
    away_id
  ) |>
  collect() |>
  restore_datetime() |>
  pivot_longer(
    cols = c(home_id, away_id),
    names_to = "game_side",
    values_to = "team_id"
  ) |>
  arrange(season, team_id, game_date_time)

corrected_date_conflicts <- corrected_team_schedule |>
  count(season, team_id, game_date, name = "games") |>
  filter(games > 1)

corrected_chronology_summary <- tibble(
  total_team_games = nrow(corrected_team_schedule),
  unique_teams = n_distinct(corrected_team_schedule$team_id),
  same_day_conflicts = nrow(corrected_date_conflicts),
  duplicate_team_games = sum(
    duplicated(
      corrected_team_schedule[c("game_id", "team_id")]
    )
  )
)

print(corrected_chronology_summary, width = Inf)

print(corrected_date_conflicts, n = Inf)


# Save historical temporal validation results

temporal_audit_dir <- file.path(
  "results",
  "validation",
  "nba",
  "historical",
  "temporal"
)

dir.create(
  temporal_audit_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

temporal_audit_results <- list(
  seasonal_temporal_validation = temporal_validation_summary,
  original_chronology = team_chronology_summary,
  original_date_conflicts = team_date_conflicts,
  investigated_discrepancies = same_day_discrepancies,
  temporal_corrections = temporal_corrections,
  database_updates = temporal_update,
  corrected_chronology = corrected_chronology_summary,
  remaining_date_conflicts = corrected_date_conflicts
)

iwalk(
  temporal_audit_results,
  function(data, name) {
    readr::write_csv(
      data,
      file.path(
        temporal_audit_dir,
        paste0(name, ".csv")
      )
    )
  }
)

list.files(temporal_audit_dir)

# Validate historical completed game scores

score_validation <- tbl(con, "nba_clean_schedule") |>
  filter(status_type_completed == 1L) |>
  select(
    season,
    game_id,
    home_id,
    away_id,
    home_score,
    away_score
  ) |>
  collect() |>
  group_by(season) |>
  summarise(
    games = n(),
    
    missing_scores = sum(
      is.na(home_score) | is.na(away_score)
    ),
    
    negative_scores = sum(
      home_score < 0 | away_score < 0,
      na.rm = TRUE
    ),
    
    zero_scores = sum(
      home_score == 0 | away_score == 0,
      na.rm = TRUE
    ),
    
    tied_games = sum(
      home_score == away_score,
      na.rm = TRUE
    ),
    
    same_team = sum(home_id == away_id),
    
    minimum_score = min(home_score, away_score),
    
    maximum_score = max(home_score, away_score),
    
    .groups = "drop"
  )

print(score_validation, n = Inf, width = Inf)

# Validate agreement between schedule and team box scores

schedule_team_scores <- tbl(con, "nba_clean_schedule") |>
  filter(status_type_completed == 1L) |>
  select(
    season,
    game_id,
    home_id,
    away_id,
    home_score,
    away_score
  ) |>
  collect() |>
  pivot_longer(
    cols = c(home_id, away_id, home_score, away_score),
    names_to = c("side", ".value"),
    names_pattern = "(home|away)_(.*)"
  ) |>
  rename(
    team_id = id,
    schedule_score = score
  )

team_score_comparison <- schedule_team_scores |>
  left_join(
    tbl(con, "nba_clean_team_box") |>
      select(game_id, team_id, team_score) |>
      collect(),
    by = c("game_id", "team_id")
  ) |>
  mutate(
    score_difference = schedule_score - team_score,
    
    score_status = case_when(
      is.na(team_score) ~ "Team box unavailable",
      score_difference == 0 ~ "Agreement",
      TRUE ~ "Disagreement"
    )
  )

team_score_agreement <- team_score_comparison |>
  count(season, score_status, name = "team_games") |>
  pivot_wider(
    names_from = score_status,
    values_from = team_games,
    values_fill = 0
  ) |>
  arrange(season)

print(team_score_agreement, n = Inf, width = Inf)

team_score_comparison |>
  filter(score_status == "Disagreement") |>
  print(n = Inf, width = Inf)

# Validate aggregated player points against schedule scores

player_scoring_totals <- tbl(con, "nba_clean_player_box") |>
  group_by(game_id, team_id) |>
  summarise(
    player_records = n(),
    
    aggregated_points = sum(points, na.rm = TRUE),
    
    missing_points = sum(
      if_else(is.na(points), 1L, 0L)
    ),
    
    .groups = "drop"
  ) |>
  collect()

player_score_comparison <- schedule_team_scores |>
  left_join(
    player_scoring_totals,
    by = c("game_id", "team_id")
  ) |>
  mutate(
    score_difference = schedule_score - aggregated_points,
    
    score_status = case_when(
      is.na(player_records) ~ "Player box unavailable",
      is.na(aggregated_points) ~ "Player points unavailable",
      score_difference == 0 ~ "Agreement",
      TRUE ~ "Disagreement"
    )
  )

player_score_agreement <- player_score_comparison |>
  count(season, score_status, name = "team_games") |>
  pivot_wider(
    names_from = score_status,
    values_from = team_games,
    values_fill = 0
  ) |>
  arrange(season)

print(player_score_agreement, n = Inf, width = Inf)

player_score_comparison |>
  filter(score_status == "Disagreement") |>
  print(n = 30, width = Inf)

# Investigate player scoring inconsistencies

player_score_discrepancies <- player_score_comparison |>
  filter(score_status == "Disagreement")

discrepancy_game_ids <- unique(
  player_score_discrepancies$game_id
)

player_scoring_details <- tbl(con, "nba_clean_player_box") |>
  filter(game_id %in% !!discrepancy_game_ids) |>
  select(
    season,
    game_id,
    team_id,
    athlete_id,
    athlete_display_name,
    minutes,
    points,
    field_goals_made,
    three_point_field_goals_made,
    free_throws_made,
    did_not_play
  ) |>
  collect() |>
  semi_join(
    player_score_discrepancies,
    by = c("game_id", "team_id")
  ) |>
  mutate(
    reconstructed_points =
      2 * field_goals_made +
      three_point_field_goals_made +
      free_throws_made,
    
    individual_difference =
      points - reconstructed_points
  )

player_scoring_diagnostic <- player_scoring_details |>
  group_by(season, game_id, team_id) |>
  summarise(
    reported_points = sum(points, na.rm = TRUE),
    
    reconstructed_points = sum(
      reconstructed_points,
      na.rm = TRUE
    ),
    
    individual_mismatches = sum(
      individual_difference != 0,
      na.rm = TRUE
    ),
    
    available_shooting_records = sum(
      !is.na(reconstructed_points)
    ),
    
    .groups = "drop"
  ) |>
  left_join(
    player_score_discrepancies |>
      select(game_id, team_id, schedule_score),
    by = c("game_id", "team_id")
  ) |>
  mutate(
    reported_error = reported_points - schedule_score,
    reconstructed_error =
      reconstructed_points - schedule_score
  ) |>
  arrange(desc(season), game_id, team_id)

print(player_scoring_diagnostic, n = Inf, width = Inf)

# Investigate player scoring inconsistencies

player_score_discrepancies <- player_score_comparison |>
  filter(score_status == "Disagreement")

discrepancy_game_ids <- unique(
  player_score_discrepancies$game_id
)

player_scoring_details <- tbl(con, "nba_clean_player_box") |>
  filter(game_id %in% !!discrepancy_game_ids) |>
  select(
    season,
    game_id,
    team_id,
    athlete_id,
    athlete_display_name,
    minutes,
    points,
    field_goals_made,
    three_point_field_goals_made,
    free_throws_made,
    did_not_play
  ) |>
  collect() |>
  semi_join(
    player_score_discrepancies,
    by = c("game_id", "team_id")
  ) |>
  mutate(
    reconstructed_points =
      2 * field_goals_made +
      three_point_field_goals_made +
      free_throws_made,
    
    individual_difference =
      points - reconstructed_points
  )

player_scoring_diagnostic <- player_scoring_details |>
  group_by(season, game_id, team_id) |>
  summarise(
    player_records = n(),
    
    reported_points = sum(
      points, na.rm = TRUE
    ),
    
    available_shooting_records = sum(
      !is.na(reconstructed_points)
    ),
    
    individual_mismatches = sum(
      individual_difference != 0,
      na.rm = TRUE
    ),
    
    reconstructed_total = sum(
      reconstructed_points,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  ) |>
  left_join(
    player_score_discrepancies |>
      select(game_id, team_id, schedule_score),
    by = c("game_id", "team_id")
  ) |>
  mutate(
    reported_error =
      reported_points - schedule_score,
    
    reconstructed_error =
      reconstructed_total - schedule_score
  ) |>
  arrange(desc(season), game_id, team_id)

print(
  player_scoring_diagnostic,
  n = Inf,
  width = Inf
)

# Validate team shooting statistics against final scores

team_shooting_audit <- tbl(con, "nba_clean_team_box") |>
  select(
    season,
    game_id,
    team_id,
    team_score,
    field_goals_made,
    field_goals_attempted,
    three_point_field_goals_made,
    three_point_field_goals_attempted,
    free_throws_made,
    free_throws_attempted
  ) |>
  collect() |>
  mutate(
    reconstructed_score =
      2 * field_goals_made +
      three_point_field_goals_made +
      free_throws_made,
    
    score_difference =
      team_score - reconstructed_score
  )

team_shooting_summary <- team_shooting_audit |>
  group_by(season) |>
  summarise(
    team_games = n(),
    
    scoring_discrepancies = sum(
      score_difference != 0,
      na.rm = TRUE
    ),
    
    invalid_field_goals = sum(
      field_goals_made > field_goals_attempted,
      na.rm = TRUE
    ),
    
    invalid_three_pointers = sum(
      three_point_field_goals_made >
        three_point_field_goals_attempted,
      na.rm = TRUE
    ),
    
    invalid_free_throws = sum(
      free_throws_made > free_throws_attempted,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  )

print(team_shooting_summary, n = Inf, width = Inf)

# Investigate team shooting discrepancies

team_shooting_discrepancies <- team_shooting_audit |>
  filter(
    !is.na(score_difference),
    score_difference != 0
  )

shooting_discrepancy_ids <- unique(
  team_shooting_discrepancies$game_id
)

player_shooting_totals <- tbl(con, "nba_clean_player_box") |>
  filter(game_id %in% !!shooting_discrepancy_ids) |>
  group_by(game_id, team_id) |>
  summarise(
    player_points = sum(points, na.rm = TRUE),
    
    player_fgm = sum(
      field_goals_made, na.rm = TRUE
    ),
    
    player_3pm = sum(
      three_point_field_goals_made, na.rm = TRUE
    ),
    
    player_ftm = sum(
      free_throws_made, na.rm = TRUE
    ),
    
    .groups = "drop"
  ) |>
  collect()

team_shooting_diagnostic <- team_shooting_discrepancies |>
  left_join(
    player_shooting_totals,
    by = c("game_id", "team_id")
  ) |>
  mutate(
    fgm_difference =
      field_goals_made - player_fgm,
    
    three_pm_difference =
      three_point_field_goals_made - player_3pm,
    
    ftm_difference =
      free_throws_made - player_ftm
  )

print(team_shooting_diagnostic, n = Inf, width = Inf)

list.files(scoring_audit_dir)


# Save historical scoring validation reports

scoring_audit_dir <- file.path(
  "results",
  "validation",
  "nba",
  "historical",
  "scoring"
)

dir.create(
  scoring_audit_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

scoring_audit_results <- list(
  completed_game_scores = score_validation,
  team_score_agreement = team_score_agreement,
  player_score_agreement = player_score_agreement,
  player_score_discrepancies = player_score_discrepancies,
  player_scoring_diagnostic = player_scoring_diagnostic,
  team_shooting_summary = team_shooting_summary,
  team_shooting_discrepancies = team_shooting_discrepancies,
  team_shooting_diagnostic = team_shooting_diagnostic
)

iwalk(
  scoring_audit_results,
  function(data, name) {
    readr::write_csv(
      data,
      file.path(
        scoring_audit_dir,
        paste0(name, ".csv")
      )
    )
  }
)

list.files(scoring_audit_dir)

# Assess historical venue information coverage

venue_schedule <- tbl(con, "nba_clean_schedule") |>
  filter(status_type_completed == 1L) |>
  select(
    season,
    game_id,
    game_date,
    game_date_time,
    home_id,
    away_id,
    home_venue_id,
    venue_id,
    venue_full_name,
    venue_address_city,
    venue_address_state,
    neutral_site
  ) |>
  collect() |>
  restore_datetime()

venue_coverage_summary <- venue_schedule |>
  group_by(season) |>
  summarise(
    games = n(),
    
    unique_venues = n_distinct(
      venue_id, na.rm = TRUE
    ),
    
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
    
    missing_state = sum(
      is.na(venue_address_state) |
        str_trim(venue_address_state) == ""
    ),
    
    missing_neutral_status = sum(
      is.na(neutral_site)
    ),
    
    neutral_games = sum(
      neutral_site == 1L,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  )

print(venue_coverage_summary, n = Inf, width = Inf)

# Investigate games with missing venue information

missing_venue_games <- venue_schedule |>
  filter(
    is.na(venue_id) |
      venue_id <= 0 |
      is.na(venue_full_name) |
      str_trim(venue_full_name) == "" |
      is.na(venue_address_city) |
      str_trim(venue_address_city) == ""
  ) |>
  left_join(
    tbl(con, "nba_clean_schedule") |>
      select(
        game_id,
        home_display_name,
        away_display_name,
        home_score,
        away_score
      ) |>
      collect(),
    by = "game_id"
  ) |>
  select(
    season,
    game_id,
    game_date,
    home_display_name,
    away_display_name,
    home_score,
    away_score,
    home_venue_id,
    venue_id,
    venue_full_name,
    venue_address_city,
    venue_address_state,
    neutral_site
  ) |>
  arrange(season, game_date)

print(missing_venue_games, n = Inf, width = Inf)

# Identify existing venue identifiers for historical corrections

historical_venue_candidates <- venue_schedule |>
  filter(
    !is.na(venue_id),
    venue_id > 0
  ) |>
  filter(
    str_detect(
      coalesce(venue_full_name, ""),
      regex(
        "Maravich|Noble|Spectrum|Staples|Crypto.com|O2 Arena",
        ignore_case = TRUE
      )
    ) |
      str_detect(
        coalesce(venue_address_city, ""),
        regex(
          "Baton Rouge|Norman|London",
          ignore_case = TRUE
        )
      )
  ) |>
  group_by(
    venue_id,
    venue_full_name,
    venue_address_city,
    venue_address_state
  ) |>
  summarise(
    games = n(),
    first_season = min(season),
    last_season = max(season),
    .groups = "drop"
  ) |>
  arrange(venue_id, first_season)

print(
  historical_venue_candidates,
  n = Inf,
  width = Inf
)

# Construct historical venue correction table

venue_corrections <- tribble(
  ~game_id, ~venue_id, ~venue_full_name,
  ~venue_address_city, ~venue_address_state,
  
  251216003L, NA_integer_,
  "Pete Maravich Assembly Center",
  "Baton Rouge", "LA",
  
  260113003L, NA_integer_,
  "Lloyd Noble Center",
  "Norman", "OK",
  
  290313020L, NA_integer_,
  "Wachovia Spectrum",
  "Philadelphia", "PA",
  
  301027012L, 1841L,
  "crypto.com Arena",
  "Los Angeles", "CA",
  
  310304017L, 2590L,
  "O2 Arena (ENG)",
  "London", NA_character_,
  
  310305017L, 2590L,
  "O2 Arena (ENG)",
  "London", NA_character_
)

print(venue_corrections, n = Inf, width = Inf)

# Apply historical venue corrections to the clean database

venue_update_results <- DBI::dbWithTransaction(con, {
  
  map_dfr(seq_len(nrow(venue_corrections)), function(i) {
    
    correction <- venue_corrections[i, ]
    
    rows_updated <- DBI::dbExecute(
      con,
      "
      UPDATE nba_clean_schedule
      SET
        venue_id = ?,
        venue_full_name = ?,
        venue_address_city = ?,
        venue_address_state = ?
      WHERE game_id = ?
      ",
      params = list(
        correction$venue_id,
        correction$venue_full_name,
        correction$venue_address_city,
        correction$venue_address_state,
        correction$game_id
      )
    )
    
    if (rows_updated != 1L) {
      stop("Unexpected update count for game ", correction$game_id)
    }
    
    tibble(
      game_id = correction$game_id,
      rows_updated = rows_updated
    )
  })
})

print(venue_update_results, n = Inf)

stopifnot(
  sum(venue_update_results$rows_updated) == 6L
)

# Verify historical venue corrections

venue_verification <- map_dfr(
  c("nba_raw_schedule", "nba_clean_schedule"),
  function(table_name) {
    
    tbl(con, table_name) |>
      filter(game_id %in% !!venue_corrections$game_id) |>
      select(
        season,
        game_id,
        venue_id,
        venue_full_name,
        venue_address_city,
        venue_address_state
      ) |>
      collect() |>
      mutate(
        dataset = table_name,
        .before = 1
      )
  }
) |>
  arrange(game_id, desc(dataset))

print(
  venue_verification,
  n = Inf,
  width = Inf
)

# Test reproducibility of historical venue corrections

source("R/preprocessing.R")

raw_venue_test <- tbl(con, "nba_raw_schedule") |>
  filter(game_id %in% !!venue_corrections$game_id) |>
  collect()

corrected_venue_test <- correct_nba_venues(
  list(schedule = raw_venue_test)
)$schedule

venue_test_columns <- c(
  "game_id",
  "venue_id",
  "venue_full_name",
  "venue_address_city",
  "venue_address_state"
)

actual_venue_test <- corrected_venue_test |>
  select(all_of(venue_test_columns)) |>
  arrange(game_id)

expected_venue_test <- venue_corrections |>
  select(all_of(venue_test_columns)) |>
  arrange(game_id)

venue_reproducibility <- tibble(
  records_tested = nrow(actual_venue_test),
  
  corrections_reproduced = isTRUE(
    all.equal(
      actual_venue_test,
      expected_venue_test,
      check.attributes = FALSE
    )
  ),
  
  missing_venue_names = sum(
    is.na(actual_venue_test$venue_full_name)
  ),
  
  missing_cities = sum(
    is.na(actual_venue_test$venue_address_city)
  ),
  
  unresolved_venue_ids = sum(
    is.na(actual_venue_test$venue_id)
  )
)

print(venue_reproducibility, width = Inf)

stopifnot(
  venue_reproducibility$records_tested == 6L,
  venue_reproducibility$corrections_reproduced
)

# Assess actual versus designated home venues

venue_location_comparison <- tbl(con, "nba_clean_schedule") |>
  filter(status_type_completed == 1L) |>
  select(
    season,
    game_id,
    game_date,
    home_id,
    home_display_name,
    home_venue_id,
    venue_id,
    venue_full_name,
    venue_address_city,
    venue_address_state,
    neutral_site
  ) |>
  collect()

venue_location_summary <- venue_location_comparison |>
  group_by(season) |>
  summarise(
    games = n(),
    
    comparable_venues = sum(
      !is.na(home_venue_id) &
        !is.na(venue_id)
    ),
    
    matching_venues = sum(
      home_venue_id == venue_id,
      na.rm = TRUE
    ),
    
    different_venues = sum(
      home_venue_id != venue_id,
      na.rm = TRUE
    ),
    
    reported_neutral_games = sum(
      neutral_site == 1L,
      na.rm = TRUE
    ),
    
    different_venue_not_neutral = sum(
      home_venue_id != venue_id &
        neutral_site == 0L,
      na.rm = TRUE
    ),
    
    unavailable_comparison = sum(
      is.na(home_venue_id) |
        is.na(venue_id)
    ),
    
    .groups = "drop"
  )

print(venue_location_summary, n = Inf, width = Inf)

# Investigate systematic venue discrepancies

venue_mismatch_patterns <- venue_location_comparison |>
  filter(
    !is.na(home_venue_id),
    !is.na(venue_id),
    home_venue_id != venue_id
  ) |>
  group_by(
    home_id,
    home_display_name,
    home_venue_id,
    venue_id,
    venue_full_name,
    venue_address_city,
    venue_address_state
  ) |>
  summarise(
    games = n(),
    
    first_season = min(season),
    
    last_season = max(season),
    
    reported_neutral_games = sum(
      neutral_site == 1L,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  ) |>
  arrange(desc(games))

print(
  venue_mismatch_patterns,
  n = Inf,
  width = Inf
)

# Investigate neutral-site venue classifications

neutral_venue_audit <- venue_location_comparison |>
  filter(
    venue_id %in% c(
      4066L, # NBA bubble
      2590L, # London
      4008L, # Mexico City
      5779L, # Mexico City
      6271L, # Paris
      10660L, # Paris
      5060L  # Las Vegas
    )
  ) |>
  group_by(
    season,
    venue_id,
    venue_full_name,
    venue_address_city
  ) |>
  summarise(
    games = n(),
    
    reported_neutral = sum(
      neutral_site == 1L,
      na.rm = TRUE
    ),
    
    reported_non_neutral = sum(
      neutral_site == 0L,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  ) |>
  arrange(season, venue_id)

print(neutral_venue_audit, n = Inf, width = Inf)

# Identify proposed historical neutral-site corrections

neutral_site_corrections <- venue_location_comparison |>
  filter(
    neutral_site == 0L,
    
    (season == 2011L & venue_id == 2590L) |
      (season == 2020L & venue_id == 4066L) |
      (season == 2023L & venue_id == 5779L) |
      (season == 2024L & venue_id == 5060L)
  ) |>
  mutate(
    original_neutral_site = neutral_site,
    corrected_neutral_site = 1L
  ) |>
  select(
    season,
    game_id,
    game_date,
    home_display_name,
    venue_id,
    venue_full_name,
    venue_address_city,
    original_neutral_site,
    corrected_neutral_site
  ) |>
  arrange(season, game_date)

neutral_correction_summary <- neutral_site_corrections |>
  count(
    season,
    venue_full_name,
    name = "games_to_correct"
  )

print(neutral_correction_summary, n = Inf, width = Inf)

print(
  neutral_site_corrections |>
    filter(season != 2020L),
  n = Inf,
  width = Inf
)

stopifnot(nrow(neutral_site_corrections) == 177L)

# Apply documented neutral-site corrections

neutral_update_results <- DBI::dbWithTransaction(con, {
  
  map_dfr(
    neutral_site_corrections$game_id,
    function(id) {
      
      rows_updated <- DBI::dbExecute(
        con,
        "
        UPDATE nba_clean_schedule
        SET neutral_site = 1
        WHERE game_id = ?
          AND neutral_site = 0
        ",
        params = list(id)
      )
      
      if (rows_updated != 1L) {
        stop("Unexpected update count for game ", id)
      }
      
      tibble(
        game_id = id,
        rows_updated = rows_updated
      )
    }
  )
})

neutral_update_summary <- tibble(
  expected_updates = nrow(neutral_site_corrections),
  successful_updates = sum(
    neutral_update_results$rows_updated
  )
)

print(neutral_update_summary)

stopifnot(
  neutral_update_summary$successful_updates == 177L
)

# Verify NBA bubble venue coverage

bubble_venue_audit <- tbl(con, "nba_clean_schedule") |>
  filter(
    season == 2020L,
    status_type_completed == 1L
  ) |>
  select(
    game_id,
    game_date,
    game_date_time,
    season_type,
    home_display_name,
    away_display_name,
    venue_id,
    venue_full_name,
    venue_address_city,
    neutral_site
  ) |>
  collect() |>
  restore_datetime() |>
  filter(
    game_date >= as.Date("2020-07-30"),
    game_date <= as.Date("2020-10-11")
  )

bubble_venue_summary <- bubble_venue_audit |>
  group_by(
    venue_id,
    venue_full_name,
    venue_address_city
  ) |>
  summarise(
    games = n(),
    
    neutral_games = sum(
      neutral_site == 1L,
      na.rm = TRUE
    ),
    
    non_neutral_games = sum(
      neutral_site == 0L,
      na.rm = TRUE
    ),
    
    first_game = min(game_date),
    
    last_game = max(game_date),
    
    .groups = "drop"
  ) |>
  arrange(desc(games))

print(bubble_venue_summary, n = Inf, width = Inf)

print(
  bubble_venue_audit |>
    filter(is.na(venue_id) | venue_id != 4066L),
  n = Inf,
  width = Inf
)

# Test reproducibility of historical neutral-site corrections

source("R/preprocessing.R")

raw_neutral_test <- tbl(con, "nba_raw_schedule") |>
  filter(game_id %in% !!neutral_site_corrections$game_id) |>
  collect() |>
  restore_datetime()

corrected_neutral_test <- list(
  schedule = raw_neutral_test
) |>
  correct_nba_venues() |>
  correct_nba_neutral_sites()

neutral_reproducibility <- corrected_neutral_test$schedule |>
  summarise(
    records_tested = n(),
    
    correct_neutral_classifications = sum(
      neutral_site == TRUE,
      na.rm = TRUE
    ),
    
    incorrect_classifications = sum(
      is.na(neutral_site) | neutral_site != TRUE
    ),
    
    corrections_reproduced = all(
      !is.na(neutral_site) & neutral_site == TRUE
    )
  )

print(neutral_reproducibility, width = Inf)

stopifnot(
  neutral_reproducibility$records_tested == 177L,
  neutral_reproducibility$corrections_reproduced
)

# Save historical geographic validation reports

geographic_audit_dir <- file.path(
  "results",
  "validation",
  "nba",
  "historical",
  "geographic"
)

dir.create(
  geographic_audit_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

geographic_audit_results <- list(
  original_venue_coverage = venue_coverage_summary,
  original_missing_venues = missing_venue_games,
  historical_venue_candidates = historical_venue_candidates,
  venue_corrections = venue_corrections,
  venue_updates = venue_update_results,
  venue_verification = venue_verification,
  venue_reproducibility = venue_reproducibility,
  home_venue_comparison = venue_location_summary,
  venue_mismatch_patterns = venue_mismatch_patterns,
  original_neutral_venue_audit = neutral_venue_audit,
  neutral_site_corrections = neutral_site_corrections,
  neutral_update_summary = neutral_update_summary,
  bubble_venue_validation = bubble_venue_summary,
  neutral_reproducibility = neutral_reproducibility
)

iwalk(
  geographic_audit_results,
  function(data, name) {
    readr::write_csv(
      data,
      file.path(
        geographic_audit_dir,
        paste0(name, ".csv")
      )
    )
  }
)

list.files(geographic_audit_dir)

# Final historical database inventory

final_database_inventory <- map_dfr(
  DBI::dbListTables(con),
  function(table_name) {
    
    table_ref <- tbl(con, table_name)
    
    tibble(
      table = table_name,
      
      rows = table_ref |>
        summarise(n = n()) |>
        collect() |>
        pull(n),
      
      columns = length(
        DBI::dbListFields(con, table_name)
      ),
      
      unique_games = table_ref |>
        summarise(n = n_distinct(game_id)) |>
        collect() |>
        pull(n),
      
      first_season = table_ref |>
        summarise(season = min(season)) |>
        collect() |>
        pull(season),
      
      last_season = table_ref |>
        summarise(season = max(season)) |>
        collect() |>
        pull(season)
    )
  }
) |>
  arrange(table)

print(final_database_inventory, n = Inf, width = Inf)

# Final primary key validation

final_candidate_keys <- list(
  nba_clean_schedule = "game_id",
  
  nba_clean_team_box = c(
    "game_id", "team_id"
  ),
  
  nba_clean_player_box = c(
    "game_id", "team_id", "athlete_id"
  ),
  
  nba_clean_pbp = c(
    "game_id", "id"
  )
)

final_primary_key_validation <- imap_dfr(
  final_candidate_keys,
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
      filter(
        if_any(everything(), is.na)
      ) |>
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

print(
  final_primary_key_validation,
  n = Inf,
  width = Inf
)

stopifnot(
  all(final_primary_key_validation$duplicate_keys == 0),
  all(final_primary_key_validation$missing_keys == 0)
)

# Final foreign key validation

final_schedule_keys <- tbl(con, "nba_clean_schedule") |>
  select(game_id)

final_schedule_team_keys <- union_all(
  tbl(con, "nba_clean_schedule") |>
    transmute(game_id, team_id = home_id),
  
  tbl(con, "nba_clean_schedule") |>
    transmute(game_id, team_id = away_id)
) |>
  distinct()

final_team_keys <- tbl(con, "nba_clean_team_box") |>
  select(game_id, team_id)

final_player_keys <- tbl(con, "nba_clean_player_box") |>
  select(game_id, team_id)

final_pbp_keys <- tbl(con, "nba_clean_pbp") |>
  select(game_id)

# Validate database relationships

validate_database_relationship <- function(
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
    match_pct = 100 * (total_rows - orphan_rows) / total_rows
  )
}

# Evaluate all four relationships

final_foreign_key_validation <- bind_rows(
  
  validate_database_relationship(
    final_team_keys,
    final_schedule_team_keys,
    c("game_id", "team_id"),
    "Team -> Schedule"
  ),
  
  validate_database_relationship(
    final_player_keys,
    final_schedule_team_keys,
    c("game_id", "team_id"),
    "Player -> Schedule"
  ),
  
  validate_database_relationship(
    final_player_keys,
    final_team_keys,
    c("game_id", "team_id"),
    "Player -> Team"
  ),
  
  validate_database_relationship(
    final_pbp_keys,
    final_schedule_keys,
    "game_id",
    "PBP -> Schedule"
  )
)

print(
  final_foreign_key_validation,
  n = Inf,
  width = Inf
)

# Validate critical relationships

stopifnot(
  all(
    final_foreign_key_validation |>
      filter(relationship != "Player -> Team") |>
      pull(orphan_rows) == 0
  )
)

# Validate relationships directly through SQLite

validate_database_relationship <- function(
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
    match_pct = 100 * (total_rows - orphan_rows) / total_rows
  )
}

final_foreign_key_validation <- bind_rows(
  
  validate_database_relationship(
    final_team_keys,
    final_schedule_team_keys,
    c("game_id", "team_id"),
    "Team -> Schedule"
  ),
  
  validate_database_relationship(
    final_player_keys,
    final_schedule_team_keys,
    c("game_id", "team_id"),
    "Player -> Schedule"
  ),
  
  validate_database_relationship(
    final_player_keys,
    final_team_keys,
    c("game_id", "team_id"),
    "Player -> Team"
  ),
  
  validate_database_relationship(
    final_pbp_keys,
    final_schedule_keys,
    "game_id",
    "PBP -> Schedule"
  )
)

print(
  final_foreign_key_validation,
  n = Inf,
  width = Inf
)

stopifnot(
  all(
    final_foreign_key_validation |>
      filter(relationship != "Player -> Team") |>
      pull(orphan_rows) == 0
  )
)

# Final historical completed-game coverage

final_completed_games <- tbl(con, "nba_clean_schedule") |>
  filter(status_type_completed == 1L) |>
  select(season, game_id)

final_game_coverage <- map_dfr(
  c(
    "nba_clean_team_box",
    "nba_clean_player_box",
    "nba_clean_pbp"
  ),
  function(table_name) {
    
    observed_games <- tbl(con, table_name) |>
      select(game_id) |>
      distinct()
    
    final_completed_games |>
      left_join(
        observed_games |>
          mutate(available = 1L),
        by = "game_id"
      ) |>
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
        
        missing_games =
          expected_games - available_games,
        
        coverage_pct =
          100 * available_games / expected_games,
        
        .before = 1
      )
  }
)

final_coverage_summary <- final_game_coverage |>
  group_by(dataset) |>
  summarise(
    expected_games = sum(expected_games),
    
    available_games = sum(available_games),
    
    missing_games = sum(missing_games),
    
    coverage_pct =
      100 * available_games / expected_games,
    
    .groups = "drop"
  )

print(final_coverage_summary, n = Inf, width = Inf)

# Final historical variable-level missingness assessment

final_missingness <- map_dfr(
  clean_tables,
  function(table_name) {
    
    missingness_summary <- tbl(con, table_name) |>
      summarise(
        total_rows = n(),
        
        across(
          everything(),
          ~ sum(
            if_else(is.na(.x), 1L, 0L)
          )
        )
      ) |>
      collect()
    
    missingness_summary |>
      pivot_longer(
        cols = -total_rows,
        names_to = "variable",
        values_to = "missing_n"
      ) |>
      mutate(
        dataset = table_name,
        
        missing_pct =
          100 * missing_n / total_rows,
        
        .before = 1
      ) |>
      select(
        dataset,
        variable,
        total_rows,
        missing_n,
        missing_pct
      )
  }
) |>
  arrange(dataset, desc(missing_pct))

final_missingness_summary <- final_missingness |>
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

print(
  final_missingness_summary,
  n = Inf,
  width = Inf
)

final_missingness |>
  filter(missing_pct == 100) |>
  print(n = Inf, width = Inf)

# Final SQLite database integrity assessment

sqlite_integrity_check <- DBI::dbGetQuery(
  con,
  "PRAGMA integrity_check;"
)

sqlite_foreign_key_check <- DBI::dbGetQuery(
  con,
  "PRAGMA foreign_key_check;"
)

database_integrity_summary <- tibble(
  integrity_passed = identical(
    sqlite_integrity_check$integrity_check,
    "ok"
  ),
  
  declared_fk_violations = nrow(
    sqlite_foreign_key_check
  ),
  
  database_size_gb = file.size(
    "database/sports_scheduling.sqlite"
  ) / 1024^3
)

print(sqlite_integrity_check)

print(
  database_integrity_summary,
  width = Inf
)

stopifnot(
  database_integrity_summary$integrity_passed,
  database_integrity_summary$declared_fk_violations == 0
)

# Save final historical database assessment reports

final_audit_dir <- file.path(
  "results",
  "validation",
  "nba",
  "historical",
  "final"
)

dir.create(
  final_audit_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

final_audit_results <- list(
  database_inventory = final_database_inventory,
  primary_key_validation = final_primary_key_validation,
  foreign_key_validation = final_foreign_key_validation,
  seasonal_game_coverage = final_game_coverage,
  overall_game_coverage = final_coverage_summary,
  variable_missingness = final_missingness,
  missingness_summary = final_missingness_summary,
  sqlite_integrity = sqlite_integrity_check,
  database_integrity_summary = database_integrity_summary
)

iwalk(
  final_audit_results,
  function(data, name) {
    readr::write_csv(
      data,
      file.path(
        final_audit_dir,
        paste0(name, ".csv")
      )
    )
  }
)

list.files(final_audit_dir)