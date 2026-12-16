library(hoopR)
library(tidyverse)
library(DBI)
library(RSQLite)
library(dbplyr)
library(lubridate)

pilot_season <- 2025

schedule <- load_nba_schedule(seasons = pilot_season)

team_box <- load_nba_team_box(seasons = pilot_season)

player_box <- load_nba_player_box(seasons = pilot_season)

pbp <- load_nba_pbp(seasons = pilot_season)


datasets <- list(
  schedule = schedule,
  team_box = team_box,
  player_box = player_box,
  pbp = pbp
)

dataset_summary <- imap_dfr(
  datasets,
  function(df, name) {
    tibble(
      dataset = name,
      rows = nrow(df),
      columns = ncol(df),
      memory_mb = as.numeric(object.size(df)) / 1024^2
    )
  }
)

print(dataset_summary)

# Variable inventory

map(datasets, names)

variable_inventory <- imap_dfr(
  datasets,
  function(df, name) {
    tibble(
      dataset = name,
      variable = names(df),
      data_type = map_chr(
        df,
        ~ paste(class(.x), collapse = ", ")
      )
    )
  }
)

print(variable_inventory, n = Inf)

# Candidate primary keys

candidate_keys <- list(
  schedule = "game_id",
  team_box = c("game_id", "team_id"),
  player_box = c("game_id", "team_id", "athlete_id"),
  pbp = c("game_id", "id")
)

# Primary key validation function

validate_key <- function(df, keys) {
  
  key_data <- df |>
    select(all_of(keys))
  
  tibble(
    total_rows = nrow(df),
    unique_keys = nrow(distinct(key_data)),
    duplicate_keys = sum(duplicated(key_data)),
    missing_keys = sum(!complete.cases(key_data))
  )
}

# Validate candidate primary keys

key_summary <- imap_dfr(
  datasets,
  function(df, name) {
    validate_key(df, candidate_keys[[name]]) |>
      mutate(dataset = name, .before = 1)
  }
)

print(key_summary)

game_coverage <- imap_dfr(
  datasets,
  function(df, name) {
    tibble(
      dataset = name,
      unique_games = n_distinct(
        df$game_id,
        na.rm = TRUE
      ),
      missing_game_ids = sum(is.na(df$game_id))
    )
  }
)

print(game_coverage)

schedule |>
  count(
    season_type,
    status_type_name,
    status_type_completed,
    sort = TRUE
  )

# Foreign key validation function

validate_foreign_key <- function(child, parent, keys) {
  
  orphan_rows <- child |>
    anti_join(
      parent |> select(all_of(keys)) |> distinct(),
      by = keys,
      na_matches = "never"
    )
  
  tibble(
    total_rows = nrow(child),
    matched_rows = nrow(child) - nrow(orphan_rows),
    orphan_rows = nrow(orphan_rows),
    match_pct = 100 * (1 - nrow(orphan_rows) / nrow(child))
  )
}

foreign_key_summary <- bind_rows(
  
  validate_foreign_key(
    team_box, schedule, "game_id"
  ) |> mutate(relationship = "Team -> Schedule"),
  
  validate_foreign_key(
    player_box, schedule, "game_id"
  ) |> mutate(relationship = "Player -> Schedule"),
  
  validate_foreign_key(
    pbp, schedule, "game_id"
  ) |> mutate(relationship = "PBP -> Schedule"),
  
  validate_foreign_key(
    player_box, team_box, c("game_id", "team_id")
  ) |> mutate(relationship = "Player -> Team")
  
) |>
  select(relationship, everything())

print(foreign_key_summary)

schedule |>
  anti_join(
    team_box |> distinct(game_id),
    by = "game_id"
  ) |>
  select(
    game_id,
    game_date,
    home_display_name,
    away_display_name,
    season_type,
    status_type_name
  )

schedule |>
  anti_join(
    team_box |> distinct(game_id),
    by = "game_id"
  ) |>
  select(
    game_id,
    game_date,
    home_display_name,
    away_display_name,
    season_type,
    status_type_name
  )

completed_games <- schedule |>
  filter(status_type_completed == TRUE) |>
  distinct(game_id)

completed_coverage <- imap_dfr(
  datasets,
  function(df, name) {
    tibble(
      dataset = name,
      missing_completed_games = nrow(
        anti_join(
          completed_games,
          df |> distinct(game_id),
          by = "game_id"
        )
      )
    )
  }
)

print(completed_coverage)

team_box |>
  count(game_id, name = "teams_per_game") |>
  count(teams_per_game, name = "number_of_games")

schedule |>
  filter(season_type == 5) |>
  select(
    game_id,
    game_date,
    home_display_name,
    away_display_name,
    type_abbreviation,
    notes_headline
  )

# Variable-level missingness assessment

assess_missingness <- function(df) {
  
  tibble(
    variable = names(df),
    total_rows = nrow(df),
    missing_n = map_int(df, ~ sum(is.na(.x))),
    missing_pct = 100 * missing_n / total_rows
  ) |>
    arrange(desc(missing_pct))
}


missingness_inventory <- imap_dfr(
  datasets,
  function(df, name) {
    assess_missingness(df) |>
      mutate(dataset = name, .before = 1)
  }
)

print(missingness_inventory, n = Inf)

missingness_summary <- missingness_inventory |>
  group_by(dataset) |>
  summarise(
    total_variables = n(),
    complete_variables = sum(missing_pct == 0),
    partially_missing = sum(
      missing_pct > 0 & missing_pct < 100
    ),
    entirely_missing = sum(missing_pct == 100),
    missing_above_25 = sum(missing_pct > 25),
    missing_above_50 = sum(missing_pct > 50),
    .groups = "drop"
  )

print(missingness_summary)

missingness_inventory |>
  filter(missing_pct > 0) |>
  ggplot(
    aes(
      x = reorder(variable, missing_pct),
      y = missing_pct
    )
  ) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  facet_wrap(
    ~ dataset,
    scales = "free_y",
    ncol = 2
  ) +
  labs(
    title = "Variable-Level Missingness",
    subtitle = "2024–25 NBA pilot datasets",
    x = NULL,
    y = "Missing observations (%)"
  ) +
  theme_minimal()

missingness_inventory |>
  filter(missing_n > 0) |>
  arrange(dataset, desc(missing_pct)) |>
  print(n = Inf)


player_box |>
  group_by(did_not_play, active) |>
  summarise(
    observations = n(),
    missing_minutes = sum(is.na(minutes)),
    missing_points = sum(is.na(points)),
    missing_fgm = sum(is.na(field_goals_made)),
    .groups = "drop"
  )

player_box |>
  filter(
    !did_not_play,
    is.na(minutes)
  ) |>
  select(
    game_id,
    athlete_display_name,
    team_name,
    active,
    starter,
    minutes,
    points,
    reason
  ) |>
  print(n = 30)

player_box |>
  filter(did_not_play) |>
  count(reason, sort = TRUE) |>
  print(n = 30)

schedule |>
  group_by(status_type_name) |>
  summarise(
    observations = n(),
    missing_winner = sum(is.na(home_winner)),
    missing_linescores = sum(is.na(home_linescores)),
    missing_venue_state = sum(is.na(venue_address_state)),
    invalid_time = sum(!time_valid),
    zero_attendance = sum(attendance == 0),
    .groups = "drop"
  )


schedule |>
  filter(
    is.na(venue_address_state) |
      is.na(home_venue_id) |
      is.na(away_venue_id)
  ) |>
  select(
    game_id,
    game_date,
    home_display_name,
    away_display_name,
    venue_full_name,
    venue_address_city,
    venue_address_state,
    neutral_site,
    home_venue_id,
    away_venue_id
  ) |>
  print(width = Inf)


pbp |>
  group_by(type_text) |>
  summarise(
    observations = n(),
    missing_athlete = sum(is.na(athlete_id_1)),
    missing_team = sum(is.na(team_id)),
    .groups = "drop"
  ) |>
  filter(
    missing_athlete > 0 |
      missing_team > 0
  ) |>
  arrange(desc(missing_athlete)) |>
  print(n = 30)


pbp |>
  arrange(game_id, game_play_number) |>
  group_by(game_id) |>
  summarise(
    missing_lag = sum(is.na(lag_qtr)),
    missing_lead = sum(is.na(lead_qtr)),
    first_lag_missing = is.na(first(lag_qtr)),
    last_lead_missing = is.na(last(lead_qtr)),
    .groups = "drop"
  ) |>
  count(
    missing_lag,
    missing_lead,
    first_lag_missing,
    last_lead_missing
  )


pbp |>
  distinct(game_id, game_spread_available) |>
  count(game_spread_available)


spread_consistency <- pbp |>
  group_by(game_id) |>
  summarise(
    unique_spreads = n_distinct(game_spread),
    unique_home_spreads = n_distinct(home_team_spread),
    unique_availability = n_distinct(game_spread_available),
    .groups = "drop"
  )

spread_consistency |>
  count(
    unique_spreads,
    unique_home_spreads,
    unique_availability
  )

pbp |>
  filter(!game_spread_available) |>
  distinct(
    game_id,
    game_spread,
    home_team_spread
  ) |>
  head(20)


player_box |>
  filter(!did_not_play, is.na(minutes)) |>
  summarise(
    observations = n(),
    nonzero_points = sum(points != 0, na.rm = TRUE),
    nonzero_fga = sum(field_goals_attempted != 0, na.rm = TRUE),
    nonzero_fta = sum(free_throws_attempted != 0, na.rm = TRUE),
    nonzero_rebounds = sum(rebounds != 0, na.rm = TRUE),
    nonzero_assists = sum(assists != 0, na.rm = TRUE),
    nonzero_steals = sum(steals != 0, na.rm = TRUE),
    nonzero_blocks = sum(blocks != 0, na.rm = TRUE),
    nonzero_turnovers = sum(turnovers != 0, na.rm = TRUE),
    nonzero_fouls = sum(fouls != 0, na.rm = TRUE),
    starters = sum(starter)
  ) |>
  print(width = Inf)

schedule |>
  filter(status_type_completed) |>
  summarise(
    completed_games = n(),
    invalid_time = sum(!time_valid),
    zero_attendance = sum(attendance == 0),
    negative_attendance = sum(attendance < 0),
    zero_home_score = sum(home_score == 0),
    zero_away_score = sum(away_score == 0),
    negative_scores = sum(home_score < 0 | away_score < 0),
    tied_games = sum(home_score == away_score),
    same_team = sum(home_id == away_id),
    neutral_games = sum(neutral_site),
    inconsistent_winners = sum(
      home_winner != (home_score > away_score) |
        away_winner != (away_score > home_score)
    )
  ) |>
  print(width = Inf)

summary(schedule$attendance)

team_box |>
  summarise(
    observations = n(),
    
    invalid_fg = sum(
      field_goals_made > field_goals_attempted
    ),
    
    invalid_three_pt = sum(
      three_point_field_goals_made >
        three_point_field_goals_attempted
    ),
    
    invalid_ft = sum(
      free_throws_made > free_throws_attempted
    ),
    
    invalid_three_pt_fg = sum(
      three_point_field_goals_made > field_goals_made
    ),
    
    inconsistent_points = sum(
      team_score !=
        2 * field_goals_made +
        three_point_field_goals_made +
        free_throws_made
    ),
    
    inconsistent_rebounds = sum(
      total_rebounds !=
        offensive_rebounds + defensive_rebounds
    )
    
  ) |>
  print(width = Inf)

schedule_scores <- bind_rows(
  
  schedule |>
    filter(status_type_completed) |>
    transmute(
      game_id,
      team_id = home_id,
      schedule_score = home_score,
      schedule_side = "home"
    ),
  
  schedule |>
    filter(status_type_completed) |>
    transmute(
      game_id,
      team_id = away_id,
      schedule_score = away_score,
      schedule_side = "away"
    )
)


score_validation <- schedule_scores |>
  left_join(
    team_box |>
      select(
        game_id,
        team_id,
        team_score,
        team_home_away
      ),
    by = c("game_id", "team_id"),
    relationship = "one-to-one"
  )

score_validation |>
  summarise(
    observations = n(),
    unmatched = sum(is.na(team_score)),
    inconsistent_scores = sum(
      schedule_score != team_score,
      na.rm = TRUE
    ),
    inconsistent_side = sum(
      schedule_side != team_home_away,
      na.rm = TRUE
    )
  )

scoring_anomalies <- team_box |>
  mutate(
    calculated_points =
      2 * field_goals_made +
      three_point_field_goals_made +
      free_throws_made,
    
    score_discrepancy =
      team_score - calculated_points
  ) |>
  filter(score_discrepancy != 0) |>
  select(
    game_id,
    game_date,
    team_id,
    team_display_name,
    team_score,
    field_goals_made,
    three_point_field_goals_made,
    free_throws_made,
    calculated_points,
    score_discrepancy
  )

print(scoring_anomalies, width = Inf)


player_box |>
  group_by(game_id, team_id) |>
  summarise(
    player_points = sum(points, na.rm = TRUE),
    .groups = "drop"
  ) |>
  inner_join(
    scoring_anomalies,
    by = c("game_id", "team_id")
  ) |>
  select(
    game_id,
    team_display_name,
    team_score,
    calculated_points,
    player_points,
    score_discrepancy
  ) |>
  print(width = Inf)

schedule |>
  filter(
    status_type_completed,
    attendance == 0
  ) |>
  select(
    game_id,
    game_date,
    home_display_name,
    away_display_name,
    venue_full_name,
    attendance,
    neutral_site
  ) |>
  print(width = Inf)

schedule |>
  filter(
    status_type_completed,
    neutral_site
  ) |>
  select(
    game_id,
    game_date,
    home_display_name,
    away_display_name,
    venue_full_name,
    venue_address_city,
    venue_address_state,
    notes_headline
  ) |>
  print(width = Inf)

minutes_validation <- player_box |>
  group_by(game_id, team_id) |>
  summarise(
    total_minutes = sum(minutes, na.rm = TRUE),
    .groups = "drop"
  ) |>
  left_join(
    schedule |>
      select(
        game_id,
        status_period
      ),
    by = "game_id",
    relationship = "many-to-one"
  ) |>
  mutate(
    overtime_periods = pmax(status_period - 4, 0),
    expected_minutes = 240 + 25 * overtime_periods,
    minutes_discrepancy =
      total_minutes - expected_minutes
  )


summary(minutes_validation$minutes_discrepancy)


minutes_validation |>
  summarise(
    observations = n(),
    exact_match = sum(minutes_discrepancy == 0),
    within_one_minute = sum(
      abs(minutes_discrepancy) <= 1
    ),
    within_five_minutes = sum(
      abs(minutes_discrepancy) <= 5
    ),
    beyond_five_minutes = sum(
      abs(minutes_discrepancy) > 5
    )
  ) |>
  print(width = Inf)

minutes_validation |>
  arrange(desc(abs(minutes_discrepancy))) |>
  head(15)

all_star_ids <- c(401752955, 401752956, 401752957)

schedule |>
  filter(game_id %in% all_star_ids) |>
  select(
    game_id,
    home_display_name,
    away_display_name,
    notes_headline
  ) |>
  print(width = Inf)

player_box_clean <- player_box |>
  mutate(minutes = replace_na(minutes, 0))

datasets_clean <- list(
  schedule = schedule,
  team_box = team_box,
  player_box = player_box_clean,
  pbp = pbp
) |>
  map(~ filter(.x, !game_id %in% all_star_ids))

map_int(datasets_clean, nrow)

regular_season_counts <- datasets_clean$schedule |>
  filter(status_type_completed, season_type == 2) |>
  select(game_id, home_id, away_id,
         home_display_name, away_display_name) |>
  pivot_longer(
    cols = -game_id,
    names_to = c("side", ".value"),
    names_pattern = "(home|away)_(.*)"
  ) |>
  count(id, display_name, sort = TRUE)

print(regular_season_counts, n = Inf)

temporal_summary <- imap_dfr(
  datasets_clean,
  function(df, name) {
    tibble(
      dataset = name,
      first_game = min(df$game_date),
      last_game = max(df$game_date),
      timezone = lubridate::tz(df$game_date_time)
    )
  }
)

print(temporal_summary)

timestamp_validation <- imap_dfr(
  datasets_clean,
  function(df, name) {
    df |>
      distinct(game_id, game_date_time) |>
      left_join(
        datasets_clean$schedule |>
          select(game_id, schedule_time = game_date_time),
        by = "game_id"
      ) |>
      summarise(
        dataset = name,
        observations = n(),
        unmatched = sum(is.na(schedule_time)),
        inconsistent_timestamps = sum(
          game_date_time != schedule_time,
          na.rm = TRUE
        )
      )
  }
)

print(timestamp_validation)

foreign_key_summary <- bind_rows(
  validate_foreign_key(
    datasets_clean$team_box,
    datasets_clean$schedule,
    "game_id"
  ) |> mutate(relationship = "Team -> Schedule"),
  
  validate_foreign_key(
    datasets_clean$player_box,
    datasets_clean$team_box,
    c("game_id", "team_id")
  ) |> mutate(relationship = "Player -> Team"),
  
  validate_foreign_key(
    datasets_clean$pbp,
    datasets_clean$schedule,
    "game_id"
  ) |> mutate(relationship = "PBP -> Schedule")
) |>
  select(relationship, everything())

print(foreign_key_summary, width = Inf)

validate_foreign_key <- function(child, parent, keys) {
  
  orphan_rows <- child |>
    anti_join(
      parent |> select(all_of(keys)) |> distinct(),
      by = keys,
      na_matches = "never"
    )
  
  total_n <- nrow(child)
  orphan_n <- nrow(orphan_rows)
  
  tibble(
    total_rows = total_n,
    matched_rows = total_n - orphan_n,
    orphan_rows = orphan_n,
    match_pct = 100 * (total_n - orphan_n) / total_n
  )
}

validate_foreign_key(
  datasets_clean$player_box,
  datasets_clean$team_box,
  c("game_id", "team_id")
)

foreign_key_summary <- bind_rows(
  validate_foreign_key(
    datasets_clean$team_box,
    datasets_clean$schedule,
    "game_id"
  ) |> mutate(relationship = "Team -> Schedule"),
  
  validate_foreign_key(
    datasets_clean$player_box,
    datasets_clean$team_box,
    c("game_id", "team_id")
  ) |> mutate(relationship = "Player -> Team"),
  
  validate_foreign_key(
    datasets_clean$pbp,
    datasets_clean$schedule,
    "game_id"
  ) |> mutate(relationship = "PBP -> Schedule")
) |>
  select(relationship, everything())

print(foreign_key_summary, width = Inf)

source_files <- c(
  "R/acquisition.R",
  "R/validation.R",
  "R/preprocessing.R",
  "R/database.R"
)

file.create(source_files[!file.exists(source_files)])

list.files("R")

# Load reusable source functions

source("R/acquisition.R")
source("R/validation.R")
source("R/preprocessing.R")

# Initialize SQLite database

source("R/database.R")

con <- connect_database()

DBI::dbIsValid(con)
DBI::dbListTables(con)



# Test preprocessing on existing pilot data

pilot_clean <- preprocess_nba_data(datasets)

# Generate validation report

pilot_report <- validate_nba_data(pilot_clean)

print(pilot_report$dimensions)
print(pilot_report$primary_keys)
print(pilot_report$foreign_keys)

# Store original pilot datasets

write_nba_data(
  con,
  datasets,
  prefix = "nba_raw"
)

DBI::dbListTables(con)

# Reload corrected database functions

source("R/database.R")

# Import raw pilot data

if (!season_exists(con, pilot_season, prefix = "nba_raw")) {
  write_nba_data(con, datasets, prefix = "nba_raw")
}

DBI::dbListTables(con)

# Verify raw database storage

raw_database_summary <- map_dfr(
  DBI::dbListTables(con),
  function(table_name) {
    tbl(con, table_name) |>
      summarise(rows = n()) |>
      collect() |>
      mutate(table = table_name, .before = 1)
  }
)

print(raw_database_summary)

# Create and verify raw database indexes

create_nba_indexes(con, prefix = "nba_raw")

DBI::dbGetQuery(
  con,
  "SELECT name, tbl_name, sql
   FROM sqlite_master
   WHERE type = 'index';"
)


# Store cleaned pilot datasets

if (!season_exists(con, pilot_season, prefix = "nba_clean")) {
  invisible(
    write_nba_data(
      con,
      pilot_clean,
      prefix = "nba_clean"
    )
  )
}

DBI::dbListTables(con)

# Index and verify cleaned database tables

create_nba_indexes(con, prefix = "nba_clean")

clean_database_summary <- map_dfr(
  DBI::dbListTables(con)[
    startsWith(DBI::dbListTables(con), "nba_clean_")
  ],
  function(table_name) {
    tbl(con, table_name) |>
      summarise(rows = n()) |>
      collect() |>
      mutate(table = table_name, .before = 1)
  }
)

print(clean_database_summary)

# Inspect date and timestamp storage in SQLite

date_check <- tbl(con, "nba_clean_schedule") |>
  select(game_id, game_date, game_date_time) |>
  head(5) |>
  collect()

print(date_check)

str(date_check)

# Verify temporal reconstruction

source("R/database.R")

date_restored <- restore_datetime(date_check)

print(date_restored)
str(date_restored)

# Test automated import on the 2023–24 NBA season

source("R/acquisition.R")
source("R/validation.R")
source("R/preprocessing.R")
source("R/database.R")

test_import <- import_nba_season(con, season = 2024)

print(test_import$clean_report$dimensions)
print(test_import$clean_report$primary_keys)
print(test_import$clean_report$foreign_keys)

# Verify historical season coverage in SQLite

database_coverage <- map_dfr(
  names(datasets),
  function(name) {
    
    tbl(con, paste0("nba_clean_", name)) |>
      group_by(season) |>
      summarise(
        rows = n(),
        games = n_distinct(game_id),
        .groups = "drop"
      ) |>
      collect() |>
      mutate(dataset = name, .before = 1)
  }
)

print(database_coverage, n = Inf)

# Validate completed game coverage by season

historical_coverage <- tbl(con, "nba_clean_schedule") |>
  group_by(season) |>
  summarise(
    scheduled_games = n(),
    completed_games = sum(status_type_completed == 1L),
    incomplete_games = sum(status_type_completed == 0L),
    .groups = "drop"
  ) |>
  collect()

print(historical_coverage)

# Import the next five historical NBA seasons

source("R/acquisition.R")
source("R/validation.R")

batch_01 <- import_nba_seasons(
  con,
  seasons = 2023:2019
)

print(batch_01, width = Inf)

cat(batch_01$error[1])


# Retest the corrected import pipeline

source("R/validation.R")

test_import_2023 <- import_nba_season(con, season = 2023)

print(test_import_2023$clean_report$game_coverage)

# Import remaining seasons from the first batch

batch_01_retry <- import_nba_seasons(
  con,
  seasons = 2022:2019
)

print(batch_01_retry, width = Inf)

# Investigate failed historical seasons

for (season in c(2021, 2020, 2019)) {
  
  cat("\nSEASON:", season, "\n")
  
  path <- file.path(
    "results", "validation", "nba", season, "raw"
  )
  
  for (report in c("dimensions", "primary_keys",
                   "foreign_keys", "game_coverage")) {
    
    cat("\n", report, "\n")
    
    print(
      read_csv(
        file.path(path, paste0(report, ".csv")),
        show_col_types = FALSE
      ),
      width = Inf
    )
  }
}

# Investigate missing team box scores in 2020–21

historical_2021 <- acquire_nba_data(2021)

historical_2021$schedule |>
  filter(status_type_completed) |>
  anti_join(
    historical_2021$team_box |>
      distinct(game_id),
    by = "game_id"
  ) |>
  select(
    game_id,
    game_date,
    home_display_name,
    away_display_name,
    season_type,
    notes_headline
  ) |>
  print(width = Inf)

# Investigate missing play-by-play games in 2019–20

historical_2020 <- acquire_nba_data(2020)

historical_2020$schedule |>
  filter(status_type_completed) |>
  anti_join(
    historical_2020$pbp |> distinct(game_id),
    by = "game_id"
  ) |>
  select(
    game_id,
    game_date,
    home_display_name,
    away_display_name,
    season_type,
    notes_headline
  ) |>
  print(width = Inf)

# Investigate missing player box scores in 2018–19

historical_2019 <- acquire_nba_data(2019)

historical_2019$schedule |>
  filter(status_type_completed) |>
  anti_join(
    historical_2019$player_box |> distinct(game_id),
    by = "game_id"
  ) |>
  select(
    game_id,
    game_date,
    home_display_name,
    away_display_name,
    season_type,
    notes_headline
  ) |>
  print(width = Inf)

# Revalidate the 2020–21 season

source("R/validation.R")

report_2021 <- validate_nba_data(historical_2021)

print(report_2021$foreign_keys, width = Inf)

print(validation_passed(report_2021))

# Compare historical schemas against the pilot season

schema_differences <- imap_dfr(
  list(
    `2021` = historical_2021,
    `2020` = historical_2020,
    `2019` = historical_2019
  ),
  function(historical, season) {
    
    imap_dfr(historical, function(df, name) {
      
      tibble(
        season = as.integer(season),
        dataset = name,
        missing_columns = paste(
          setdiff(names(datasets[[name]]), names(df)),
          collapse = ", "
        ),
        additional_columns = paste(
          setdiff(names(df), names(datasets[[name]])),
          collapse = ", "
        )
      )
    })
  }
)

schema_differences |>
  filter(
    missing_columns != "" |
      additional_columns != ""
  ) |>
  as.data.frame() |>
  print(row.names = FALSE)

# Test revised validation and schema harmonization

source("R/database.R")
source("R/validation.R")

historical_retry <- import_nba_seasons(
  con,
  seasons = 2021:2019
)

print(historical_retry, width = Inf)
print(schema_differences, n = Inf, width = Inf)

# Import the next five historical NBA seasons

batch_02 <- import_nba_seasons(
  con,
  seasons = 2018:2014
)

print(batch_02, width = Inf)

# Import the next five historical NBA seasons

batch_03 <- import_nba_seasons(
  con,
  seasons = 2013:2009
)

print(batch_03, width = Inf)

# Investigate 2012–13 validation failure

for (report in c("dimensions", "primary_keys",
                 "foreign_keys", "game_coverage")) {
  
  cat("\n", report, "\n")
  
  print(
    read_csv(
      file.path(
        "results/validation/nba/2013/raw",
        paste0(report, ".csv")
      ),
      show_col_types = FALSE
    ),
    width = Inf
  )
}

# Investigate missing player identifiers in 2012–13

historical_2013 <- acquire_nba_data(2013)

historical_2013$player_box |>
  filter(
    is.na(game_id) |
      is.na(team_id) |
      is.na(athlete_id)
  ) |>
  select(
    game_id,
    game_date,
    team_id,
    athlete_id,
    athlete_display_name,
    team_display_name,
    minutes,
    points,
    did_not_play,
    reason
  ) |>
  print(width = Inf)

# Retry 2012–13 with revised validation and preprocessing

source("R/acquisition.R")
source("R/validation.R")
source("R/preprocessing.R")

test_import_2013 <- import_nba_season(con, season = 2013)

print(test_import_2013$raw_report$primary_keys)
print(test_import_2013$clean_report$primary_keys)

# Import the final three historical NBA seasons

batch_04 <- import_nba_seasons(
  con,
  seasons = 2008:2006
)

print(batch_04, width = Inf)