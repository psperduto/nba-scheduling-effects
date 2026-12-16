# ============================================================
# 03_feature_engineering.R
# ============================================================

library(tidyverse)
library(DBI)
library(RSQLite)
library(dbplyr)
library(lubridate)

source("R/database.R")

# ============================================================
# 1. Database connection
# ============================================================

con <- DBI::dbConnect(
  RSQLite::SQLite(),
  dbname = "database/sports_scheduling.sqlite",
  flags = RSQLite::SQLITE_RO
)

nba_schedule <- tbl(con, "nba_clean_schedule")
nba_team_box <- tbl(con, "nba_clean_team_box")
nba_player_box <- tbl(con, "nba_clean_player_box")
nba_pbp <- tbl(con, "nba_clean_pbp")

# ============================================================
# 2. Foundational team-game dataset
# ============================================================

nba_team_games <- union_all(
  
  nba_schedule |>
    filter(status_type_completed == 1L) |>
    transmute(
      season,
      season_type,
      game_id,
      game_date,
      game_date_time,
      team_id = home_id,
      opponent_id = away_id,
      team_name = home_display_name,
      opponent_name = away_display_name,
      is_home = 1L,
      neutral_site,
      points = home_score,
      points_allowed = away_score,
      venue_id,
      venue_full_name,
      venue_address_city,
      venue_address_state,
      status_period
    ),
  
  nba_schedule |>
    filter(status_type_completed == 1L) |>
    transmute(
      season,
      season_type,
      game_id,
      game_date,
      game_date_time,
      team_id = away_id,
      opponent_id = home_id,
      team_name = away_display_name,
      opponent_name = home_display_name,
      is_home = 0L,
      neutral_site,
      points = away_score,
      points_allowed = home_score,
      venue_id,
      venue_full_name,
      venue_address_city,
      venue_address_state,
      status_period
    )
  
) |>
  collect() |>
  restore_datetime() |>
  mutate(
    point_margin = points - points_allowed,
    win = as.integer(point_margin > 0)
  ) |>
  arrange(season, team_id, game_date_time)

message("Foundational team-game dataset constructed.")

# ============================================================
# 3. Rest and recovery features
# ============================================================

nba_team_games <- nba_team_games |>
  group_by(season, team_id) |>
  arrange(game_date_time, .by_group = TRUE) |>
  mutate(
    previous_game_id = lag(game_id),
    
    previous_game_date = lag(game_date),
    
    previous_game_time = lag(game_date_time),
    
    days_between_games = as.integer(
      game_date - previous_game_date
    ),
    
    hours_between_games = as.numeric(
      difftime(
        game_date_time,
        previous_game_time,
        units = "hours"
      )
    ),
    
    rest_days = days_between_games - 1L,
    
    back_to_back = as.integer(
      days_between_games == 1L
    )
  ) |>
  ungroup()

message("Rest and recovery features constructed.")

# ============================================================
# 4. Schedule congestion
# ============================================================

count_prior_games <- function(dates, window_days) {
  
  dates <- as.numeric(dates)
  
  lower_bound <- findInterval(
    dates - window_days - 1,
    dates
  )
  
  prior_games <- seq_along(dates) - 1L
  
  as.integer(prior_games - lower_bound)
}

nba_team_games <- nba_team_games |>
  group_by(season, team_id) |>
  arrange(game_date_time, .by_group = TRUE) |>
  mutate(
    games_last_3d = count_prior_games(game_date, 3),
    games_last_5d = count_prior_games(game_date, 5),
    games_last_7d = count_prior_games(game_date, 7),
    games_last_14d = count_prior_games(game_date, 14),
    games_last_30d = count_prior_games(game_date, 30)
  ) |>
  ungroup()

message("Schedule congestion features constructed.")

# ============================================================
# 5. High-density scheduling events
# ============================================================

count_consecutive_playing_days <- function(dates) {
  
  dates <- as.numeric(dates)
  streak <- rep(1L, length(dates))
  
  if (length(dates) > 1L) {
    for (i in seq.int(2L, length(dates))) {
      
      if (dates[i] - dates[i - 1L] == 1) {
        streak[i] <- streak[i - 1L] + 1L
      }
    }
  }
  
  streak
}

nba_team_games <- nba_team_games |>
  group_by(season, team_id) |>
  arrange(game_date_time, .by_group = TRUE) |>
  mutate(
    three_in_four = as.integer(
      games_last_3d >= 2L
    ),
    
    four_in_five = as.integer(
      count_prior_games(game_date, 4) >= 3L
    ),
    
    four_in_six = as.integer(
      games_last_5d >= 3L
    ),
    
    five_in_seven = as.integer(
      count_prior_games(game_date, 6) >= 4L
    ),
    
    consecutive_playing_days =
      count_consecutive_playing_days(game_date)
  ) |>
  ungroup()

message("High-density scheduling features constructed.")

# ============================================================
# 6. Home and road scheduling sequences
# ============================================================

count_location_streak <- function(locations) {
  
  streak <- rep(1L, length(locations))
  
  if (length(locations) > 1L) {
    for (i in seq.int(2L, length(locations))) {
      
      if (locations[i] == locations[i - 1L]) {
        streak[i] <- streak[i - 1L] + 1L
      }
    }
  }
  
  streak
}

count_prior_location_games <- function(
    dates, locations, target_location, window_days
) {
  
  vapply(
    seq_along(dates),
    function(i) {
      
      as.integer(sum(
        dates < dates[i] &
          dates >= dates[i] - window_days &
          locations == target_location
      ))
    },
    integer(1)
  )
}

nba_team_games <- nba_team_games |>
  group_by(season, team_id) |>
  arrange(game_date_time, .by_group = TRUE) |>
  mutate(
    game_location = case_when(
      neutral_site == 1L ~ "Neutral",
      is_home == 1L ~ "Home",
      TRUE ~ "Away"
    ),
    
    previous_game_location = lag(game_location),
    
    location_transition = if_else(
      is.na(previous_game_location),
      NA_character_,
      paste(
        previous_game_location,
        game_location,
        sep = "_to_"
      )
    ),
    
    location_streak = count_location_streak(
      game_location
    ),
    
    consecutive_home_games = if_else(
      game_location == "Home",
      location_streak,
      0L
    ),
    
    consecutive_road_games = if_else(
      game_location == "Away",
      location_streak,
      0L
    ),
    
    consecutive_neutral_games = if_else(
      game_location == "Neutral",
      location_streak,
      0L
    ),
    
    home_games_last_7d = count_prior_location_games(
      game_date, game_location, "Home", 7
    ),
    
    road_games_last_7d = count_prior_location_games(
      game_date, game_location, "Away", 7
    ),
    
    home_games_last_14d = count_prior_location_games(
      game_date, game_location, "Home", 14
    ),
    
    road_games_last_14d = count_prior_location_games(
      game_date, game_location, "Away", 14
    )
  ) |>
  ungroup()

message("Home and road sequence features constructed.")

# ============================================================
# 7. Geographic reference integration
# ============================================================

reference_dir <- file.path(
  "data", "processed", "reference"
)

nba_venue_aliases <- read_csv(
  file.path(reference_dir, "nba_venue_aliases.csv"),
  col_types = cols(
    venue_id = col_integer(),
    .default = col_character()
  )
)

nba_venue_geography <- read_csv(
  file.path(reference_dir, "nba_venue_geography.csv"),
  col_types = cols(
    latitude = col_double(),
    longitude = col_double(),
    .default = col_character()
  )
)

nba_team_games <- nba_team_games |>
  left_join(
    nba_venue_aliases,
    by = c(
      "venue_id",
      "venue_full_name",
      "venue_address_city",
      "venue_address_state"
    ),
    relationship = "many-to-one",
    na_matches = "na"
  ) |>
  left_join(
    nba_venue_geography |>
      select(
        physical_venue_id,
        canonical_venue_name,
        country,
        latitude,
        longitude,
        timezone
      ),
    by = "physical_venue_id",
    relationship = "many-to-one"
  )

stopifnot(
  !anyNA(nba_team_games$physical_venue_id),
  !anyNA(nba_team_games$latitude),
  !anyNA(nba_team_games$longitude),
  !anyNA(nba_team_games$timezone)
)

message("Geographic reference data integrated.")

# ============================================================
# 8. Travel distance
# ============================================================

haversine_distance <- function(
    lat1, lon1, lat2, lon2,
    radius = 6371.0088
) {
  
  radians <- pi / 180
  
  phi1 <- lat1 * radians
  phi2 <- lat2 * radians
  
  delta_phi <- (lat2 - lat1) * radians
  delta_lambda <- (lon2 - lon1) * radians
  
  a <- sin(delta_phi / 2)^2 +
    cos(phi1) * cos(phi2) *
    sin(delta_lambda / 2)^2
  
  a <- pmin(1, pmax(0, a))
  
  2 * radius * asin(sqrt(a))
}

nba_team_games <- nba_team_games |>
  group_by(season, team_id) |>
  arrange(game_date_time, .by_group = TRUE) |>
  mutate(
    previous_venue_id = lag(physical_venue_id),
    
    previous_latitude = lag(latitude),
    
    previous_longitude = lag(longitude),
    
    travel_distance_km = haversine_distance(
      previous_latitude,
      previous_longitude,
      latitude,
      longitude
    ),
    
    travel_distance_miles =
      travel_distance_km / 1.609344,
    
    venue_change = as.integer(
      physical_venue_id != previous_venue_id
    )
  ) |>
  ungroup()

message("Travel distance features constructed.")

# ============================================================
# 9. Directional travel
# ============================================================

calculate_bearing <- function(lat1, lon1, lat2, lon2) {
  
  radians <- pi / 180
  
  phi1 <- lat1 * radians
  phi2 <- lat2 * radians
  
  delta_lambda <- (lon2 - lon1) * radians
  
  y <- sin(delta_lambda) * cos(phi2)
  
  x <- cos(phi1) * sin(phi2) -
    sin(phi1) * cos(phi2) * cos(delta_lambda)
  
  bearing <- (atan2(y, x) / radians + 360) %% 360
  
  if_else(
    lat1 == lat2 & lon1 == lon2,
    NA_real_,
    bearing
  )
}

nba_team_games <- nba_team_games |>
  mutate(
    longitude_change =
      ((longitude - previous_longitude + 180) %% 360) - 180,
    
    latitude_change =
      latitude - previous_latitude,
    
    eastward_travel = as.integer(longitude_change > 0),
    westward_travel = as.integer(longitude_change < 0),
    northward_travel = as.integer(latitude_change > 0),
    southward_travel = as.integer(latitude_change < 0),
    
    travel_bearing = calculate_bearing(
      previous_latitude,
      previous_longitude,
      latitude,
      longitude
    )
  )

message("Directional travel features constructed.")

# ============================================================
# 10. Time-zone displacement
# ============================================================

calculate_utc_offset <- function(timestamps, timezones) {
  
  offsets <- rep(NA_real_, length(timestamps))
  
  valid_zones <- unique(
    timezones[!is.na(timezones)]
  )
  
  for (zone in valid_zones) {
    
    idx <- which(
      timezones == zone & !is.na(timestamps)
    )
    
    offset_string <- format(
      timestamps[idx],
      format = "%z",
      tz = zone
    )
    
    sign <- ifelse(
      substr(offset_string, 1, 1) == "-",
      -1, 1
    )
    
    hours <- as.numeric(
      substr(offset_string, 2, 3)
    )
    
    minutes <- as.numeric(
      substr(offset_string, 4, 5)
    )
    
    offsets[idx] <- sign * (
      hours + minutes / 60
    )
  }
  
  offsets
}

nba_team_games <- nba_team_games |>
  group_by(season, team_id) |>
  arrange(game_date_time, .by_group = TRUE) |>
  mutate(
    previous_timezone = lag(timezone)
  ) |>
  ungroup() |>
  mutate(
    utc_offset_hours = calculate_utc_offset(
      game_date_time,
      timezone
    ),
    
    previous_zone_utc_offset = calculate_utc_offset(
      game_date_time,
      previous_timezone
    ),
    
    timezone_change_hours =
      utc_offset_hours - previous_zone_utc_offset,
    
    absolute_timezone_change =
      abs(timezone_change_hours),
    
    clock_advance_hours =
      pmax(timezone_change_hours, 0),
    
    clock_delay_hours =
      pmax(-timezone_change_hours, 0),
    
    timezone_crossing = as.integer(
      absolute_timezone_change > 0
    )
  )

message("Time-zone displacement features constructed.")

# ============================================================
# 11. Local tipoff and body-clock proxies
# ============================================================

calculate_local_hour <- function(timestamps, timezones) {
  
  local_hours <- rep(NA_real_, length(timestamps))
  
  valid_zones <- unique(
    timezones[!is.na(timezones)]
  )
  
  for (zone in valid_zones) {
    
    idx <- which(
      timezones == zone & !is.na(timestamps)
    )
    
    hours <- as.numeric(
      format(timestamps[idx], "%H", tz = zone)
    )
    
    minutes <- as.numeric(
      format(timestamps[idx], "%M", tz = zone)
    )
    
    seconds <- as.numeric(
      format(timestamps[idx], "%S", tz = zone)
    )
    
    local_hours[idx] <-
      hours + minutes / 60 + seconds / 3600
  }
  
  local_hours
}

nba_team_games <- nba_team_games |>
  mutate(
    local_tipoff_hour = calculate_local_hour(
      game_date_time,
      timezone
    ),
    
    previous_zone_tipoff_hour = calculate_local_hour(
      game_date_time,
      previous_timezone
    ),
    
    early_tipoff = as.integer(
      local_tipoff_hour < 12
    ),
    
    afternoon_tipoff = as.integer(
      local_tipoff_hour >= 12 &
        local_tipoff_hour < 17
    ),
    
    evening_tipoff = as.integer(
      local_tipoff_hour >= 17
    ),
    
    local_time_sin = sin(
      2 * pi * local_tipoff_hour / 24
    ),
    
    local_time_cos = cos(
      2 * pi * local_tipoff_hour / 24
    ),
    
    body_clock_sin = sin(
      2 * pi * previous_zone_tipoff_hour / 24
    ),
    
    body_clock_cos = cos(
      2 * pi * previous_zone_tipoff_hour / 24
    )
  )

message("Local tipoff and body-clock features constructed.")

# ============================================================
# 12. Preliminary regenerated feature validation
# ============================================================

opening_games <- nba_team_games |>
  distinct(season, team_id) |>
  nrow()

regenerated_feature_summary <- nba_team_games |>
  summarise(
    team_games = n(),
    
    unique_games = n_distinct(game_id),
    
    unique_teams = n_distinct(team_id),
    
    seasons = n_distinct(season),
    
    variables = ncol(nba_team_games),
    
    duplicate_team_games = sum(
      duplicated(pick(game_id, team_id))
    ),
    
    missing_rest = sum(is.na(rest_days)),
    
    missing_travel = sum(is.na(travel_distance_miles)),
    
    missing_timezone_change = sum(
      is.na(timezone_change_hours)
    ),
    
    missing_local_tipoff = sum(
      is.na(local_tipoff_hour)
    ),
    
    negative_rest = sum(
      rest_days < 0, na.rm = TRUE
    ),
    
    nonpositive_recovery = sum(
      hours_between_games <= 0, na.rm = TRUE
    ),
    
    minimum_recovery_hours = min(
      hours_between_games, na.rm = TRUE
    ),
    
    earliest_local_tipoff = min(local_tipoff_hour),
    
    latest_local_tipoff = max(local_tipoff_hour),
    
    unusual_early_tipoffs = sum(
      local_tipoff_hour < 11
    ),
    
    mean_travel_miles = mean(
      travel_distance_miles, na.rm = TRUE
    )
  )

print(regenerated_feature_summary, width = Inf)

stopifnot(
  regenerated_feature_summary$duplicate_team_games == 0,
  regenerated_feature_summary$missing_rest == opening_games,
  regenerated_feature_summary$missing_travel == opening_games,
  regenerated_feature_summary$missing_timezone_change == opening_games,
  regenerated_feature_summary$missing_local_tipoff == 0,
  regenerated_feature_summary$negative_rest == 0,
  regenerated_feature_summary$nonpositive_recovery == 0
)

message("Preliminary feature engineering pipeline completed.")

# ============================================================
# 13. Recovery-adjusted travel burden
# ============================================================

nba_team_games <- nba_team_games |>
  mutate(
    recovery_interval_days =
      hours_between_games / 24,
    
    travel_miles_per_recovery_day =
      travel_distance_miles / recovery_interval_days,
    
    timezone_hours_per_recovery_day =
      absolute_timezone_change / recovery_interval_days,
    
    eastward_miles_per_recovery_day =
      travel_miles_per_recovery_day * eastward_travel,
    
    westward_miles_per_recovery_day =
      travel_miles_per_recovery_day * westward_travel,
    
    clock_advance_per_recovery_day =
      clock_advance_hours / recovery_interval_days,
    
    clock_delay_per_recovery_day =
      clock_delay_hours / recovery_interval_days
  )

recovery_burden_summary <- nba_team_games |>
  summarise(
    observations = n(),
    
    missing_burden = sum(
      is.na(travel_miles_per_recovery_day)
    ),
    
    mean_travel_burden = mean(
      travel_miles_per_recovery_day,
      na.rm = TRUE
    ),
    
    median_travel_burden = median(
      travel_miles_per_recovery_day,
      na.rm = TRUE
    ),
    
    p95_travel_burden = quantile(
      travel_miles_per_recovery_day,
      0.95,
      na.rm = TRUE
    ),
    
    maximum_travel_burden = max(
      travel_miles_per_recovery_day,
      na.rm = TRUE
    ),
    
    mean_timezone_burden = mean(
      timezone_hours_per_recovery_day,
      na.rm = TRUE
    ),
    
    infinite_burden = sum(
      is.infinite(travel_miles_per_recovery_day)
    ),
    
    negative_burden = sum(
      travel_miles_per_recovery_day < 0,
      na.rm = TRUE
    )
  )

print(recovery_burden_summary, width = Inf)

nba_team_games |>
  filter(!is.na(rest_days)) |>
  group_by(rest_days) |>
  summarise(
    observations = n(),
    
    mean_distance = mean(travel_distance_miles),
    
    mean_travel_burden = mean(
      travel_miles_per_recovery_day
    ),
    
    mean_timezone_burden = mean(
      timezone_hours_per_recovery_day
    ),
    
    .groups = "drop"
  ) |>
  filter(rest_days <= 7) |>
  print(n = Inf, width = Inf)

stopifnot(
  recovery_burden_summary$missing_burden == opening_games,
  recovery_burden_summary$infinite_burden == 0,
  recovery_burden_summary$negative_burden == 0
)

message("Recovery-adjusted travel features constructed.")

# ============================================================
# 14. Cumulative travel exposure
# ============================================================

calculate_rolling_exposure <- function(
    dates, exposure, window_days
) {
  
  dates <- as.numeric(dates)
  
  vapply(
    seq_along(dates),
    function(i) {
      
      idx <- which(
        dates <= dates[i] &
          dates > dates[i] - window_days
      )
      
      observed <- exposure[idx]
      
      if (all(is.na(observed))) {
        return(NA_real_)
      }
      
      sum(observed, na.rm = TRUE)
    },
    numeric(1)
  )
}

nba_team_games <- nba_team_games |>
  group_by(season, team_id) |>
  arrange(game_date_time, .by_group = TRUE) |>
  mutate(
    travel_miles_last_3d = calculate_rolling_exposure(
      game_date, travel_distance_miles, 3
    ),
    
    travel_miles_last_7d = calculate_rolling_exposure(
      game_date, travel_distance_miles, 7
    ),
    
    travel_miles_last_14d = calculate_rolling_exposure(
      game_date, travel_distance_miles, 14
    ),
    
    travel_miles_last_30d = calculate_rolling_exposure(
      game_date, travel_distance_miles, 30
    ),
    
    timezone_hours_last_3d = calculate_rolling_exposure(
      game_date, absolute_timezone_change, 3
    ),
    
    timezone_hours_last_7d = calculate_rolling_exposure(
      game_date, absolute_timezone_change, 7
    ),
    
    timezone_hours_last_14d = calculate_rolling_exposure(
      game_date, absolute_timezone_change, 14
    ),
    
    timezone_hours_last_30d = calculate_rolling_exposure(
      game_date, absolute_timezone_change, 30
    )
  ) |>
  ungroup()

# Summarize cumulative exposure distributions

cumulative_exposure_summary <- nba_team_games |>
  select(
    starts_with("travel_miles_last_"),
    starts_with("timezone_hours_last_")
  ) |>
  pivot_longer(
    everything(),
    names_to = "feature",
    values_to = "exposure"
  ) |>
  group_by(feature) |>
  summarise(
    observations = sum(!is.na(exposure)),
    missing = sum(is.na(exposure)),
    mean = mean(exposure, na.rm = TRUE),
    median = median(exposure, na.rm = TRUE),
    sd = sd(exposure, na.rm = TRUE),
    p95 = quantile(exposure, 0.95, na.rm = TRUE),
    maximum = max(exposure, na.rm = TRUE),
    .groups = "drop"
  )

print(
  cumulative_exposure_summary,
  n = Inf,
  width = Inf
)

# Validate cumulative exposure

cumulative_exposure_validation <- nba_team_games |>
  summarise(
    travel_3d_violations = sum(
      travel_miles_last_3d > travel_miles_last_7d,
      na.rm = TRUE
    ),
    
    travel_7d_violations = sum(
      travel_miles_last_7d > travel_miles_last_14d,
      na.rm = TRUE
    ),
    
    travel_14d_violations = sum(
      travel_miles_last_14d > travel_miles_last_30d,
      na.rm = TRUE
    ),
    
    timezone_3d_violations = sum(
      timezone_hours_last_3d > timezone_hours_last_7d,
      na.rm = TRUE
    ),
    
    timezone_7d_violations = sum(
      timezone_hours_last_7d > timezone_hours_last_14d,
      na.rm = TRUE
    ),
    
    timezone_14d_violations = sum(
      timezone_hours_last_14d > timezone_hours_last_30d,
      na.rm = TRUE
    ),
    
    negative_exposure = sum(
      travel_miles_last_3d < 0 |
        travel_miles_last_7d < 0 |
        travel_miles_last_14d < 0 |
        travel_miles_last_30d < 0,
      na.rm = TRUE
    ),
    
    current_trip_violations = sum(
      travel_miles_last_3d < travel_distance_miles,
      na.rm = TRUE
    )
  )

print(
  cumulative_exposure_validation,
  width = Inf
)

stopifnot(
  all(unlist(cumulative_exposure_validation) == 0)
)

message("Cumulative travel exposure features constructed.")

# ============================================================
# 15. Dynamic fatigue accumulation and exponential decay
# ============================================================

calculate_decayed_travel <- function(
    distance, elapsed_hours, half_life_days
) {
  
  n <- length(distance)
  burden <- rep(NA_real_, n)
  state <- 0
  
  if (n > 1L) {
    
    for (i in seq.int(2L, n)) {
      
      decay <- 2^(
        -(elapsed_hours[i] / 24) / half_life_days
      )
      
      state <- decay * state + distance[i]
      
      burden[i] <- state
    }
  }
  
  burden
}

calculate_decayed_game_load <- function(
    elapsed_hours, half_life_days
) {
  
  n <- length(elapsed_hours)
  burden <- numeric(n)
  
  if (n > 1L) {
    
    for (i in seq.int(2L, n)) {
      
      decay <- 2^(
        -(elapsed_hours[i] / 24) / half_life_days
      )
      
      burden[i] <- decay * (
        burden[i - 1L] + 1
      )
    }
  }
  
  burden
}

nba_team_games <- nba_team_games |>
  group_by(season, team_id) |>
  arrange(game_date_time, .by_group = TRUE) |>
  mutate(
    travel_fatigue_hl1 = calculate_decayed_travel(
      travel_distance_miles,
      hours_between_games,
      1
    ),
    
    travel_fatigue_hl2 = calculate_decayed_travel(
      travel_distance_miles,
      hours_between_games,
      2
    ),
    
    travel_fatigue_hl3 = calculate_decayed_travel(
      travel_distance_miles,
      hours_between_games,
      3
    ),
    
    game_fatigue_hl1 = calculate_decayed_game_load(
      hours_between_games,
      1
    ),
    
    game_fatigue_hl2 = calculate_decayed_game_load(
      hours_between_games,
      2
    ),
    
    game_fatigue_hl3 = calculate_decayed_game_load(
      hours_between_games,
      3
    )
  ) |>
  ungroup()

# Summarize dynamic fatigue distributions

dynamic_fatigue_summary <- nba_team_games |>
  select(
    starts_with("travel_fatigue_hl"),
    starts_with("game_fatigue_hl")
  ) |>
  pivot_longer(
    everything(),
    names_to = "feature",
    values_to = "burden"
  ) |>
  group_by(feature) |>
  summarise(
    observations = sum(!is.na(burden)),
    missing = sum(is.na(burden)),
    mean = mean(burden, na.rm = TRUE),
    median = median(burden, na.rm = TRUE),
    sd = sd(burden, na.rm = TRUE),
    p95 = quantile(burden, 0.95, na.rm = TRUE),
    maximum = max(burden, na.rm = TRUE),
    .groups = "drop"
  )

print(
  dynamic_fatigue_summary,
  n = Inf,
  width = Inf
)

# Validate dynamic fatigue features

dynamic_fatigue_validation <- nba_team_games |>
  summarise(
    travel_hl1_hl2_violations = sum(
      travel_fatigue_hl1 >
        travel_fatigue_hl2 + 1e-8,
      na.rm = TRUE
    ),
    
    travel_hl2_hl3_violations = sum(
      travel_fatigue_hl2 >
        travel_fatigue_hl3 + 1e-8,
      na.rm = TRUE
    ),
    
    game_hl1_hl2_violations = sum(
      game_fatigue_hl1 >
        game_fatigue_hl2 + 1e-8
    ),
    
    game_hl2_hl3_violations = sum(
      game_fatigue_hl2 >
        game_fatigue_hl3 + 1e-8
    ),
    
    current_trip_violations = sum(
      travel_fatigue_hl1 <
        travel_distance_miles - 1e-8,
      na.rm = TRUE
    ),
    
    negative_travel_fatigue = sum(
      travel_fatigue_hl1 < 0 |
        travel_fatigue_hl2 < 0 |
        travel_fatigue_hl3 < 0,
      na.rm = TRUE
    ),
    
    negative_game_fatigue = sum(
      game_fatigue_hl1 < 0 |
        game_fatigue_hl2 < 0 |
        game_fatigue_hl3 < 0
    ),
    
    opening_game_violations = sum(
      is.na(previous_game_id) &
        (
          game_fatigue_hl1 != 0 |
            game_fatigue_hl2 != 0 |
            game_fatigue_hl3 != 0
        )
    )
  )

print(
  dynamic_fatigue_validation,
  width = Inf
)

stopifnot(
  all(unlist(dynamic_fatigue_validation) == 0),
  all(
    dynamic_fatigue_summary$missing[
      startsWith(
        dynamic_fatigue_summary$feature,
        "travel_"
      )
    ] == opening_games
  ),
  all(
    dynamic_fatigue_summary$missing[
      startsWith(
        dynamic_fatigue_summary$feature,
        "game_"
      )
    ] == 0
  )
)

message("Dynamic fatigue accumulation features constructed.")

# ============================================================
# 16. Dynamic circadian adaptation
# ============================================================

calculate_circadian_displacement <- function(
    timezone_shift,
    elapsed_hours,
    advance_half_life,
    delay_half_life
) {
  
  n <- length(timezone_shift)
  displacement <- rep(NA_real_, n)
  state <- 0
  
  if (n > 1L) {
    
    for (i in seq.int(2L, n)) {
      
      half_life <- if (
        state > 0
      ) {
        advance_half_life
      } else {
        delay_half_life
      }
      
      decay <- 2^(
        -(elapsed_hours[i] / 24) / half_life
      )
      
      state <- decay * state + timezone_shift[i]
      
      displacement[i] <- state
    }
  }
  
  displacement
}

nba_team_games <- nba_team_games |>
  group_by(season, team_id) |>
  arrange(game_date_time, .by_group = TRUE) |>
  mutate(
    circadian_symmetric =
      calculate_circadian_displacement(
        timezone_change_hours,
        hours_between_games,
        advance_half_life = 2,
        delay_half_life = 2
      ),
    
    circadian_moderate =
      calculate_circadian_displacement(
        timezone_change_hours,
        hours_between_games,
        advance_half_life = 2,
        delay_half_life = 1
      ),
    
    circadian_strong =
      calculate_circadian_displacement(
        timezone_change_hours,
        hours_between_games,
        advance_half_life = 3,
        delay_half_life = 1
      ),
    
    circadian_absolute_symmetric =
      abs(circadian_symmetric),
    
    circadian_absolute_moderate =
      abs(circadian_moderate),
    
    circadian_absolute_strong =
      abs(circadian_strong),
    
    circadian_advance_burden =
      pmax(circadian_moderate, 0),
    
    circadian_delay_burden =
      pmax(-circadian_moderate, 0),
    
    adjusted_body_clock_hour =
      (local_tipoff_hour - circadian_moderate) %% 24,
    
    adjusted_body_clock_sin =
      sin(2 * pi * adjusted_body_clock_hour / 24),
    
    adjusted_body_clock_cos =
      cos(2 * pi * adjusted_body_clock_hour / 24)
  ) |>
  ungroup()

# Summarize dynamic circadian displacement

circadian_summary <- nba_team_games |>
  select(
    circadian_symmetric,
    circadian_moderate,
    circadian_strong,
    circadian_absolute_moderate,
    circadian_advance_burden,
    circadian_delay_burden,
    adjusted_body_clock_hour
  ) |>
  pivot_longer(
    everything(),
    names_to = "feature",
    values_to = "value"
  ) |>
  group_by(feature) |>
  summarise(
    observations = sum(!is.na(value)),
    missing = sum(is.na(value)),
    mean = mean(value, na.rm = TRUE),
    median = median(value, na.rm = TRUE),
    sd = sd(value, na.rm = TRUE),
    minimum = min(value, na.rm = TRUE),
    maximum = max(value, na.rm = TRUE),
    .groups = "drop"
  )

print(circadian_summary, n = Inf, width = Inf)

# Test recurrence using controlled examples

test_circadian <- calculate_circadian_displacement(
  timezone_shift = c(NA, 3, 0, 0),
  elapsed_hours = c(NA, 48, 48, 48),
  advance_half_life = 2,
  delay_half_life = 1
)

stopifnot(
  isTRUE(all.equal(
    test_circadian,
    c(NA_real_, 3, 1.5, 0.75)
  ))
)

# Validate constructed features

circadian_validation <- nba_team_games |>
  summarise(
    missing_displacement = sum(
      is.na(circadian_moderate)
    ),
    
    infinite_displacement = sum(
      is.infinite(circadian_symmetric) |
        is.infinite(circadian_moderate) |
        is.infinite(circadian_strong)
    ),
    
    negative_absolute_burden = sum(
      circadian_absolute_symmetric < 0 |
        circadian_absolute_moderate < 0 |
        circadian_absolute_strong < 0,
      na.rm = TRUE
    ),
    
    decomposition_errors = sum(
      abs(
        circadian_advance_burden -
          circadian_delay_burden -
          circadian_moderate
      ) > 1e-8,
      na.rm = TRUE
    ),
    
    invalid_body_clock_hours = sum(
      adjusted_body_clock_hour < 0 |
        adjusted_body_clock_hour >= 24,
      na.rm = TRUE
    ),
    
    circular_encoding_errors = sum(
      abs(
        adjusted_body_clock_sin^2 +
          adjusted_body_clock_cos^2 - 1
      ) > 1e-8,
      na.rm = TRUE
    ),
    
    residual_disruption_games = sum(
      timezone_change_hours == 0 &
        circadian_absolute_moderate >= 0.5,
      na.rm = TRUE
    )
  )

print(circadian_validation, width = Inf)

stopifnot(
  circadian_validation$missing_displacement ==
    opening_games,
  circadian_validation$infinite_displacement == 0,
  circadian_validation$negative_absolute_burden == 0,
  circadian_validation$decomposition_errors == 0,
  circadian_validation$invalid_body_clock_hours == 0,
  circadian_validation$circular_encoding_errors == 0
)

message("Dynamic circadian adaptation features constructed.")

# ============================================================
# 17. Historical home-base identification
# ============================================================

nba_home_venue_inventory <- nba_team_games |>
  filter(
    is_home == 1L,
    neutral_site == 0L
  ) |>
  group_by(
    season,
    team_id,
    physical_venue_id,
    canonical_venue_name,
    latitude,
    longitude,
    timezone
  ) |>
  summarise(
    home_games = n(),
    first_home_game = min(game_date),
    last_home_game = max(game_date),
    .groups = "drop"
  ) |>
  group_by(season, team_id) |>
  mutate(
    total_home_games = sum(home_games),
    home_game_share = home_games / total_home_games
  ) |>
  arrange(
    desc(home_games),
    first_home_game,
    .by_group = TRUE
  ) |>
  mutate(
    venue_rank = row_number()
  ) |>
  ungroup()

# Identify primary historical home venues

nba_primary_home_venues <- nba_home_venue_inventory |>
  filter(venue_rank == 1L)

# Identify team-seasons using multiple home venues

multiple_home_venues <- nba_home_venue_inventory |>
  group_by(season, team_id) |>
  summarise(
    distinct_home_venues = n(),
    primary_venue_share = max(home_game_share),
    total_home_games = first(total_home_games),
    .groups = "drop"
  ) |>
  filter(distinct_home_venues > 1L) |>
  arrange(primary_venue_share)

# Summarize historical home-base coverage

home_base_inventory_summary <- tibble(
  expected_team_seasons = opening_games,
  
  identified_team_seasons = nrow(
    nba_primary_home_venues
  ),
  
  distinct_home_venues = n_distinct(
    nba_home_venue_inventory$physical_venue_id
  ),
  
  multiple_venue_team_seasons = nrow(
    multiple_home_venues
  ),
  
  primary_venue_below_80pct = sum(
    nba_primary_home_venues$home_game_share < 0.80
  ),
  
  minimum_primary_venue_share = min(
    nba_primary_home_venues$home_game_share
  ),
  
  duplicate_team_seasons = sum(
    duplicated(
      nba_primary_home_venues |>
        select(season, team_id)
    )
  )
)

print(home_base_inventory_summary, width = Inf)

# Inspect team-seasons with substantial venue variation

nba_home_venue_inventory |>
  semi_join(
    multiple_home_venues |>
      filter(primary_venue_share < 0.80),
    by = c("season", "team_id")
  ) |>
  select(
    season,
    team_id,
    canonical_venue_name,
    home_games,
    total_home_games,
    home_game_share,
    first_home_game,
    last_home_game
  ) |>
  print(n = Inf, width = Inf)

# ============================================================
# 18. Temporally valid home-base assignment
# ============================================================

previous_season_home_bases <- nba_primary_home_venues |>
  transmute(
    season = season + 1L,
    team_id,
    previous_season_home_base = physical_venue_id
  )

calculate_historical_home_base <- function(
    venue_ids,
    game_locations,
    initial_base,
    minimum_home_games = 3L
) {
  
  n <- length(venue_ids)
  
  assigned_base <- rep(NA_character_, n)
  
  current_base <- initial_base
  
  venue_counts <- integer(0)
  
  for (i in seq_len(n)) {
    
    # Assign using information available before game i
    
    assigned_base[i] <- current_base
    
    # Update venue history after game i
    
    if (
      game_locations[i] == "Home" &&
      !is.na(venue_ids[i])
    ) {
      
      venue <- venue_ids[i]
      
      if (!venue %in% names(venue_counts)) {
        venue_counts[venue] <- 0L
      }
      
      venue_counts[venue] <- venue_counts[venue] + 1L
      
      maximum_count <- max(venue_counts)
      
      leading_venues <- names(
        venue_counts[venue_counts == maximum_count]
      )
      
      # Update only when a unique leading venue exists
      
      if (
        length(leading_venues) == 1L &&
        maximum_count >= minimum_home_games
      ) {
        
        current_base <- leading_venues[1L]
      }
    }
  }
  
  assigned_base
}

nba_team_games <- nba_team_games |>
  left_join(
    previous_season_home_bases,
    by = c("season", "team_id"),
    relationship = "many-to-one"
  ) |>
  group_by(season, team_id) |>
  arrange(game_date_time, .by_group = TRUE) |>
  mutate(
    home_base_venue_id =
      calculate_historical_home_base(
        venue_ids = physical_venue_id,
        game_locations = game_location,
        initial_base = first(
          previous_season_home_base
        ),
        minimum_home_games = 3L
      )
  ) |>
  ungroup() |>
  select(-previous_season_home_base)

# Summarize temporal home-base coverage

temporal_home_base_summary <- nba_team_games |>
  summarise(
    observations = n(),
    
    assigned_home_bases = sum(
      !is.na(home_base_venue_id)
    ),
    
    missing_home_bases = sum(
      is.na(home_base_venue_id)
    ),
    
    coverage = mean(
      !is.na(home_base_venue_id)
    ),
    
    distinct_assigned_venues = n_distinct(
      home_base_venue_id,
      na.rm = TRUE
    ),
    
    unknown_venue_ids = sum(
      !is.na(home_base_venue_id) &
        !home_base_venue_id %in%
        nba_venue_geography$physical_venue_id
    )
  )

print(
  temporal_home_base_summary,
  width = Inf
)

# Inspect missing assignments by season

nba_team_games |>
  group_by(season) |>
  summarise(
    observations = n(),
    
    missing_home_bases = sum(
      is.na(home_base_venue_id)
    ),
    
    coverage = mean(
      !is.na(home_base_venue_id)
    ),
    
    .groups = "drop"
  ) |>
  print(n = Inf, width = Inf)

# Compare temporal assignments against retrospective bases

home_base_agreement <- nba_team_games |>
  left_join(
    nba_primary_home_venues |>
      transmute(
        season,
        team_id,
        retrospective_home_base = physical_venue_id
      ),
    by = c("season", "team_id"),
    relationship = "many-to-one"
  ) |>
  filter(!is.na(home_base_venue_id)) |>
  summarise(
    compared_observations = n(),
    
    matching_assignments = sum(
      home_base_venue_id ==
        retrospective_home_base
    ),
    
    differing_assignments = sum(
      home_base_venue_id !=
        retrospective_home_base
    ),
    
    agreement_rate = mean(
      home_base_venue_id ==
        retrospective_home_base
    )
  )

print(home_base_agreement, width = Inf)

# Controlled temporal assignment test

test_home_base <- calculate_historical_home_base(
  venue_ids = c("B", "B", "B", "C", "B"),
  game_locations = c(
    "Home", "Home", "Home", "Away", "Home"
  ),
  initial_base = "A",
  minimum_home_games = 3L
)

stopifnot(
  identical(
    test_home_base,
    c("A", "A", "A", "B", "B")
  ),
  
  temporal_home_base_summary$unknown_venue_ids == 0,
  
  nrow(nba_team_games) == 51492L
)

message("Temporal home-base assignments constructed.")

# ============================================================
# 19. Home-base displacement
# ============================================================

count_away_from_base <- function(venue_ids, home_base_ids) {
  
  n <- length(venue_ids)
  streak <- rep(NA_integer_, n)
  
  for (i in seq_len(n)) {
    
    if (is.na(home_base_ids[i])) {
      next
    }
    
    if (venue_ids[i] == home_base_ids[i]) {
      
      streak[i] <- 0L
      
    } else if (i == 1L) {
      
      streak[i] <- 1L
      
    } else if (
      is.na(streak[i - 1L]) ||
      is.na(home_base_ids[i - 1L]) ||
      home_base_ids[i] != home_base_ids[i - 1L]
    ) {
      
      streak[i] <- 1L
      
    } else {
      
      streak[i] <- streak[i - 1L] + 1L
    }
  }
  
  streak
}

nba_team_games <- nba_team_games |>
  left_join(
    nba_venue_geography |>
      transmute(
        home_base_venue_id = physical_venue_id,
        home_base_latitude = latitude,
        home_base_longitude = longitude,
        home_base_timezone = timezone
      ),
    by = "home_base_venue_id",
    relationship = "many-to-one"
  ) |>
  mutate(
    distance_from_home_miles = haversine_distance(
      home_base_latitude,
      home_base_longitude,
      latitude,
      longitude
    ) / 1.609344,
    
    home_timezone_difference = 
      utc_offset_hours -
      calculate_utc_offset(
        game_date_time,
        home_base_timezone
      ),
    
    absolute_home_timezone_difference =
      abs(home_timezone_difference),
    
    at_home_base = as.integer(
      physical_venue_id == home_base_venue_id
    )
  ) |>
  group_by(season, team_id) |>
  arrange(game_date_time, .by_group = TRUE) |>
  mutate(
    consecutive_games_away_from_base =
      count_away_from_base(
        physical_venue_id,
        home_base_venue_id
      )
  ) |>
  ungroup()

# Summarize home-base displacement

home_base_displacement_summary <- nba_team_games |>
  summarise(
    observations = n(),
    
    missing_home_base = sum(
      is.na(home_base_venue_id)
    ),
    
    missing_home_distance = sum(
      is.na(distance_from_home_miles)
    ),
    
    games_at_home_base = sum(
      at_home_base == 1L,
      na.rm = TRUE
    ),
    
    games_away_from_base = sum(
      at_home_base == 0L,
      na.rm = TRUE
    ),
    
    mean_distance_from_home = mean(
      distance_from_home_miles,
      na.rm = TRUE
    ),
    
    mean_distance_when_away = mean(
      distance_from_home_miles[at_home_base == 0L],
      na.rm = TRUE
    ),
    
    maximum_distance_from_home = max(
      distance_from_home_miles,
      na.rm = TRUE
    ),
    
    mean_absolute_timezone_difference = mean(
      absolute_home_timezone_difference,
      na.rm = TRUE
    ),
    
    maximum_games_away = max(
      consecutive_games_away_from_base,
      na.rm = TRUE
    )
  )

print(
  home_base_displacement_summary,
  width = Inf
)

# Summarize by designated game location

nba_team_games |>
  group_by(game_location) |>
  summarise(
    observations = n(),
    
    mean_home_distance = mean(
      distance_from_home_miles,
      na.rm = TRUE
    ),
    
    median_home_distance = median(
      distance_from_home_miles,
      na.rm = TRUE
    ),
    
    mean_timezone_difference = mean(
      absolute_home_timezone_difference,
      na.rm = TRUE
    ),
    
    mean_away_streak = mean(
      consecutive_games_away_from_base,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  ) |>
  print(n = Inf, width = Inf)

# Validate home-base displacement

home_base_displacement_validation <- nba_team_games |>
  summarise(
    negative_distance = sum(
      distance_from_home_miles < 0,
      na.rm = TRUE
    ),
    
    home_distance_errors = sum(
      at_home_base == 1L &
        distance_from_home_miles > 1e-8,
      na.rm = TRUE
    ),
    
    home_timezone_errors = sum(
      at_home_base == 1L &
        absolute_home_timezone_difference > 1e-8,
      na.rm = TRUE
    ),
    
    home_streak_errors = sum(
      at_home_base == 1L &
        consecutive_games_away_from_base != 0L,
      na.rm = TRUE
    ),
    
    away_streak_errors = sum(
      at_home_base == 0L &
        consecutive_games_away_from_base < 1L,
      na.rm = TRUE
    ),
    
    missing_assignment_errors = sum(
      is.na(home_base_venue_id) !=
        is.na(distance_from_home_miles)
    ),
    
    duplicate_team_games = sum(
      duplicated(pick(game_id, team_id))
    )
  )

print(
  home_base_displacement_validation,
  width = Inf
)

stopifnot(
  all(unlist(home_base_displacement_validation) == 0),
  nrow(nba_team_games) == 51492L
)

message("Home-base displacement features constructed.")

# ============================================================
# 20. Player workload data preparation
# ============================================================

nba_player_games <- nba_player_box |>
  select(
    game_id,
    team_id,
    athlete_id,
    minutes,
    starter,
    minutes_imputed,
    minutes_inferred
  ) |>
  collect() |>
  inner_join(
    nba_team_games |>
      select(
        game_id,
        team_id,
        season,
        season_type,
        game_date,
        game_date_time,
        opponent_id,
        game_location,
        status_period
      ),
    by = c("game_id", "team_id"),
    relationship = "many-to-one"
  ) |>
  mutate(
    played = case_when(
      is.na(minutes) ~ NA_integer_,
      minutes > 0 ~ 1L,
      minutes == 0 ~ 0L,
      TRUE ~ NA_integer_
    )
  ) |>
  arrange(
    season,
    athlete_id,
    game_date_time
  )

# Document and handle historical replay exception

replay_exception_audit <- nba_player_games |>
  filter(as.character(game_id) == "271219001") |>
  mutate(
    original_game_date = as.Date("2007-12-19"),
    
    replay_date = as.Date("2008-03-08"),
    
    replay_seconds = 51.9,
    
    exclusion_reason = paste(
      "Combined original and replay player statistics",
      "cannot be reliably separated by event date."
    )
  )

replay_audit_dir <- file.path(
  "results",
  "validation",
  "nba",
  "historical",
  "replay_exception"
)

dir.create(
  replay_audit_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

write_csv(
  replay_exception_audit,
  file.path(
    replay_audit_dir,
    "player_workload_exclusions.csv"
  )
)

# Exclude temporally ambiguous records from workload history

player_records_before <- nrow(nba_player_games)

nba_player_games <- nba_player_games |>
  filter(as.character(game_id) != "271219001")

replay_exclusion_validation <- tibble(
  original_records = player_records_before,
  
  excluded_records = nrow(replay_exception_audit),
  
  retained_records = nrow(nba_player_games),
  
  exclusion_difference =
    player_records_before -
    nrow(nba_player_games) -
    nrow(replay_exception_audit),
  
  remaining_replay_records = sum(
    as.character(nba_player_games$game_id) == "271219001"
  )
)

print(replay_exclusion_validation, width = Inf)

stopifnot(
  replay_exclusion_validation$excluded_records == 34L,
  replay_exclusion_validation$retained_records == 689498L,
  replay_exclusion_validation$exclusion_difference == 0L,
  replay_exclusion_validation$remaining_replay_records == 0L
)

# Assess foundational player-game dataset

player_workload_inventory <- nba_player_games |>
  summarise(
    player_game_records = n(),
    
    unique_players = n_distinct(athlete_id),
    
    unique_games = n_distinct(game_id),
    
    unique_teams = n_distinct(team_id),
    
    seasons = n_distinct(season),
    
    played_games = sum(
      played == 1L, na.rm = TRUE
    ),
    
    zero_minute_records = sum(
      played == 0L, na.rm = TRUE
    ),
    
    missing_minutes = sum(is.na(minutes)),
    
    imputed_minutes = sum(
      minutes_imputed == 1L,
      na.rm = TRUE
    ),
    
    inferred_minutes = sum(
      minutes_inferred == 1L,
      na.rm = TRUE
    ),
    
    mean_minutes_when_played = mean(
      minutes[played == 1L],
      na.rm = TRUE
    ),
    
    maximum_minutes = max(
      minutes,
      na.rm = TRUE
    ),
    
    negative_minutes = sum(
      minutes < 0,
      na.rm = TRUE
    ),
    
    duplicate_player_games = sum(
      duplicated(
        pick(game_id, team_id, athlete_id)
      )
    )
  )

print(
  player_workload_inventory,
  width = Inf
)

# Assess player workload coverage by season

player_workload_coverage <- nba_player_games |>
  group_by(season) |>
  summarise(
    player_records = n(),
    
    unique_players = n_distinct(athlete_id),
    
    played_games = sum(
      played == 1L,
      na.rm = TRUE
    ),
    
    missing_minutes = sum(is.na(minutes)),
    
    missing_minutes_pct = 100 * mean(
      is.na(minutes)
    ),
    
    mean_minutes_when_played = mean(
      minutes[played == 1L],
      na.rm = TRUE
    ),
    
    .groups = "drop"
  )

print(
  player_workload_coverage,
  n = Inf,
  width = Inf
)

stopifnot(
  player_workload_inventory$negative_minutes == 0,
  player_workload_inventory$duplicate_player_games == 0,
  player_workload_inventory$unique_teams == 30,
  player_workload_inventory$seasons == 20
)

message("Foundational player workload dataset constructed.")

# ============================================================
# 21. Individual player rest and recovery
# ============================================================

calculate_previous_appearance <- function(
    timestamps, played
) {
  
  previous <- rep(NA_real_, length(timestamps))
  
  last_appearance <- NA_real_
  
  for (i in seq_along(timestamps)) {
    
    # Record previous appearance before updating state
    
    previous[i] <- last_appearance
    
    if (is.na(played[i])) {
      
      # Participation is unknown
      
      last_appearance <- NA_real_
      
    } else if (played[i] == 1L) {
      
      last_appearance <- as.numeric(timestamps[i])
    }
  }
  
  as.POSIXct(
    previous,
    origin = "1970-01-01",
    tz = "America/New_York"
  )
}

nba_player_games <- nba_player_games |>
  group_by(season, athlete_id) |>
  arrange(game_date_time, .by_group = TRUE) |>
  mutate(
    previous_appearance_time =
      calculate_previous_appearance(
        game_date_time,
        played
      ),
    
    player_hours_since_appearance = as.numeric(
      difftime(
        game_date_time,
        previous_appearance_time,
        units = "hours"
      )
    ),
    
    player_days_since_appearance =
      player_hours_since_appearance / 24,
    
    player_previous_appearance_date = as.Date(
      previous_appearance_time,
      tz = "America/New_York"
    ),
    
    player_rest_days = as.integer(
      game_date - player_previous_appearance_date
    ) - 1L,
    
    player_back_to_back = as.integer(
      player_rest_days == 0L
    )
  ) |>
  ungroup()

# Summarize individual recovery

player_recovery_summary <- nba_player_games |>
  summarise(
    observations = n(),
    
    known_previous_appearances = sum(
      !is.na(previous_appearance_time)
    ),
    
    missing_previous_appearances = sum(
      is.na(previous_appearance_time)
    ),
    
    mean_recovery_hours = mean(
      player_hours_since_appearance,
      na.rm = TRUE
    ),
    
    median_recovery_hours = median(
      player_hours_since_appearance,
      na.rm = TRUE
    ),
    
    minimum_recovery_hours = min(
      player_hours_since_appearance,
      na.rm = TRUE
    ),
    
    maximum_recovery_hours = max(
      player_hours_since_appearance,
      na.rm = TRUE
    ),
    
    player_back_to_backs = sum(
      player_back_to_back == 1L,
      na.rm = TRUE
    )
  )

print(player_recovery_summary, width = Inf)

# Compare individual and team recovery

player_team_recovery_comparison <- nba_player_games |>
  left_join(
    nba_team_games |>
      select(
        game_id,
        team_id,
        hours_between_games
      ),
    by = c("game_id", "team_id"),
    relationship = "many-to-one"
  ) |>
  filter(
    !is.na(player_hours_since_appearance),
    !is.na(hours_between_games)
  ) |>
  summarise(
    compared_records = n(),
    
    equal_recovery = sum(
      abs(
        player_hours_since_appearance -
          hours_between_games
      ) < 1e-8
    ),
    
    player_more_recovery = sum(
      player_hours_since_appearance >
        hours_between_games + 1e-8
    ),
    
    player_less_recovery = sum(
      player_hours_since_appearance <
        hours_between_games - 1e-8
    )
  )

print(
  player_team_recovery_comparison,
  width = Inf
)

# Controlled test

test_times <- as.POSIXct(
  c(
    "2025-01-01 19:00:00",
    "2025-01-02 19:00:00",
    "2025-01-04 19:00:00",
    "2025-01-06 19:00:00"
  ),
  tz = "America/New_York"
)

test_previous <- calculate_previous_appearance(
  test_times,
  c(1L, 0L, 1L, 1L)
)

stopifnot(
  is.na(test_previous[1]),
  test_previous[2] == test_times[1],
  test_previous[3] == test_times[1],
  test_previous[4] == test_times[3]
)

# Validate individual recovery

player_recovery_validation <- nba_player_games |>
  summarise(
    nonpositive_recovery = sum(
      player_hours_since_appearance <= 0,
      na.rm = TRUE
    ),
    
    negative_rest_days = sum(
      player_rest_days < 0,
      na.rm = TRUE
    ),
    
    future_appearance_errors = sum(
      previous_appearance_time >= game_date_time,
      na.rm = TRUE
    ),
    
    duplicate_player_games = sum(
      duplicated(
        pick(game_id, team_id, athlete_id)
      )
    )
  )

print(
  player_recovery_validation,
  width = Inf
)

stopifnot(
  all(unlist(player_recovery_validation) == 0)
)

message("Individual player recovery features constructed.")

# ============================================================
# 22. Rolling individual player workload
# ============================================================

calculate_prior_minutes <- function(
    dates, minutes, window_days
) {
  
  dates <- as.numeric(dates)
  
  vapply(
    seq_along(dates),
    function(i) {
      
      idx <- which(
        dates < dates[i] &
          dates >= dates[i] - window_days
      )
      
      if (length(idx) == 0L) {
        return(0)
      }
      
      # Do not treat unknown minutes as zero
      
      if (anyNA(minutes[idx])) {
        return(NA_real_)
      }
      
      sum(minutes[idx])
    },
    numeric(1)
  )
}

calculate_prior_appearances <- function(
    dates, played, window_days
) {
  
  dates <- as.numeric(dates)
  
  vapply(
    seq_along(dates),
    function(i) {
      
      idx <- which(
        dates < dates[i] &
          dates >= dates[i] - window_days
      )
      
      if (length(idx) == 0L) {
        return(0L)
      }
      
      if (anyNA(played[idx])) {
        return(NA_integer_)
      }
      
      as.integer(sum(played[idx]))
    },
    integer(1)
  )
}

nba_player_games <- nba_player_games |>
  group_by(season, athlete_id) |>
  arrange(game_date_time, .by_group = TRUE) |>
  mutate(
    player_minutes_last_3d = calculate_prior_minutes(
      game_date, minutes, 3
    ),
    
    player_minutes_last_7d = calculate_prior_minutes(
      game_date, minutes, 7
    ),
    
    player_minutes_last_14d = calculate_prior_minutes(
      game_date, minutes, 14
    ),
    
    player_minutes_last_30d = calculate_prior_minutes(
      game_date, minutes, 30
    ),
    
    player_appearances_last_3d =
      calculate_prior_appearances(
        game_date, played, 3
      ),
    
    player_appearances_last_7d =
      calculate_prior_appearances(
        game_date, played, 7
      ),
    
    player_appearances_last_14d =
      calculate_prior_appearances(
        game_date, played, 14
      ),
    
    player_appearances_last_30d =
      calculate_prior_appearances(
        game_date, played, 30
      ),
    
    player_avg_minutes_last_7d = if_else(
      player_appearances_last_7d > 0,
      player_minutes_last_7d /
        player_appearances_last_7d,
      NA_real_
    ),
    
    player_avg_minutes_last_14d = if_else(
      player_appearances_last_14d > 0,
      player_minutes_last_14d /
        player_appearances_last_14d,
      NA_real_
    )
  ) |>
  ungroup()

# Summarize rolling workload distributions

player_rolling_workload_summary <- nba_player_games |>
  select(
    starts_with("player_minutes_last_"),
    starts_with("player_appearances_last_"),
    starts_with("player_avg_minutes_last_")
  ) |>
  pivot_longer(
    everything(),
    names_to = "feature",
    values_to = "value"
  ) |>
  group_by(feature) |>
  summarise(
    observations = sum(!is.na(value)),
    missing = sum(is.na(value)),
    mean = mean(value, na.rm = TRUE),
    median = median(value, na.rm = TRUE),
    sd = sd(value, na.rm = TRUE),
    p95 = quantile(value, 0.95, na.rm = TRUE),
    maximum = max(value, na.rm = TRUE),
    .groups = "drop"
  )

print(
  player_rolling_workload_summary,
  n = Inf,
  width = Inf
)

# Controlled tests for temporal leakage

test_workload_dates <- as.Date(
  c(
    "2025-01-01",
    "2025-01-02",
    "2025-01-04",
    "2025-01-08"
  )
)

test_workload_minutes <- c(30, 0, 40, 35)

stopifnot(
  identical(
    calculate_prior_minutes(
      test_workload_dates,
      test_workload_minutes,
      3
    ),
    c(0, 30, 30, 0)
  ),
  
  identical(
    calculate_prior_minutes(
      test_workload_dates,
      test_workload_minutes,
      7
    ),
    c(0, 30, 30, 70)
  )
)

# Verify missing-minute propagation

stopifnot(
  identical(
    calculate_prior_minutes(
      test_workload_dates,
      c(30, NA_real_, 40, 35),
      7
    ),
    c(0, 30, NA_real_, NA_real_)
  )
)

# Validate rolling workload consistency

player_rolling_workload_validation <- nba_player_games |>
  summarise(
    minutes_3d_violations = sum(
      player_minutes_last_3d >
        player_minutes_last_7d,
      na.rm = TRUE
    ),
    
    minutes_7d_violations = sum(
      player_minutes_last_7d >
        player_minutes_last_14d,
      na.rm = TRUE
    ),
    
    minutes_14d_violations = sum(
      player_minutes_last_14d >
        player_minutes_last_30d,
      na.rm = TRUE
    ),
    
    appearances_3d_violations = sum(
      player_appearances_last_3d >
        player_appearances_last_7d,
      na.rm = TRUE
    ),
    
    appearances_7d_violations = sum(
      player_appearances_last_7d >
        player_appearances_last_14d,
      na.rm = TRUE
    ),
    
    appearances_14d_violations = sum(
      player_appearances_last_14d >
        player_appearances_last_30d,
      na.rm = TRUE
    ),
    
    negative_workload = sum(
      player_minutes_last_3d < 0 |
        player_minutes_last_7d < 0 |
        player_minutes_last_14d < 0 |
        player_minutes_last_30d < 0,
      na.rm = TRUE
    ),
    
    invalid_average_minutes = sum(
      is.infinite(player_avg_minutes_last_7d) |
        is.infinite(player_avg_minutes_last_14d)
    ),
    
    zero_appearance_errors = sum(
      player_appearances_last_7d == 0 &
        player_minutes_last_7d != 0,
      na.rm = TRUE
    )
  )

print(
  player_rolling_workload_validation,
  width = Inf
)

stopifnot(
  all(unlist(player_rolling_workload_validation) == 0),
  nrow(nba_player_games) == 689498L
)

message("Rolling individual player workload features constructed.")

# ============================================================
# 23. Exponentially decaying individual player workload
# ============================================================

calculate_decayed_player_workload <- function(
    timestamps,
    minutes,
    half_life_days,
    maximum_history_days = 30
) {
  
  times <- as.numeric(timestamps) / 86400
  
  vapply(
    seq_along(times),
    function(i) {
      
      elapsed_days <- times[i] - times
      
      idx <- which(
        elapsed_days > 0 &
          elapsed_days <= maximum_history_days
      )
      
      if (length(idx) == 0L) {
        return(0)
      }
      
      if (anyNA(minutes[idx])) {
        return(NA_real_)
      }
      
      decay_weights <- 2^(
        -elapsed_days[idx] / half_life_days
      )
      
      sum(minutes[idx] * decay_weights)
    },
    numeric(1)
  )
}

nba_player_games <- nba_player_games |>
  group_by(season, athlete_id) |>
  arrange(game_date_time, .by_group = TRUE) |>
  mutate(
    player_fatigue_hl1 =
      calculate_decayed_player_workload(
        game_date_time,
        minutes,
        half_life_days = 1
      ),
    
    player_fatigue_hl2 =
      calculate_decayed_player_workload(
        game_date_time,
        minutes,
        half_life_days = 2
      ),
    
    player_fatigue_hl3 =
      calculate_decayed_player_workload(
        game_date_time,
        minutes,
        half_life_days = 3
      )
  ) |>
  ungroup()

# Summarize dynamic player workload

player_dynamic_workload_summary <- nba_player_games |>
  select(starts_with("player_fatigue_hl")) |>
  pivot_longer(
    everything(),
    names_to = "feature",
    values_to = "workload"
  ) |>
  group_by(feature) |>
  summarise(
    observations = sum(!is.na(workload)),
    
    missing = sum(is.na(workload)),
    
    mean = mean(workload, na.rm = TRUE),
    
    median = median(workload, na.rm = TRUE),
    
    sd = sd(workload, na.rm = TRUE),
    
    p95 = quantile(
      workload, 0.95, na.rm = TRUE
    ),
    
    maximum = max(workload, na.rm = TRUE),
    
    .groups = "drop"
  )

print(
  player_dynamic_workload_summary,
  n = Inf,
  width = Inf
)

# Controlled mathematical test

test_decay_times <- as.POSIXct(
  c(
    "2025-01-01 19:00:00",
    "2025-01-02 19:00:00",
    "2025-01-03 19:00:00",
    "2025-01-04 19:00:00"
  ),
  tz = "America/New_York"
)

test_decay_minutes <- c(40, 0, 30, 35)

test_decay_workload <-
  calculate_decayed_player_workload(
    test_decay_times,
    test_decay_minutes,
    half_life_days = 1
  )

stopifnot(
  isTRUE(
    all.equal(
      test_decay_workload,
      c(0, 20, 10, 20)
    )
  )
)

# Verify that current minutes cannot affect current workload

test_modified_minutes <- c(40, 0, 30, 48)

stopifnot(
  isTRUE(
    all.equal(
      test_decay_workload,
      calculate_decayed_player_workload(
        test_decay_times,
        test_modified_minutes,
        half_life_days = 1
      )
    )
  )
)

# Verify missing-minute propagation

test_missing_workload <-
  calculate_decayed_player_workload(
    test_decay_times,
    c(40, NA_real_, 30, 35),
    half_life_days = 1
  )

stopifnot(
  isTRUE(
    all.equal(
      test_missing_workload,
      c(0, 20, NA_real_, NA_real_)
    )
  )
)

# Validate constructed player workload features

player_dynamic_workload_validation <- nba_player_games |>
  summarise(
    hl1_hl2_violations = sum(
      player_fatigue_hl1 >
        player_fatigue_hl2 + 1e-8,
      na.rm = TRUE
    ),
    
    hl2_hl3_violations = sum(
      player_fatigue_hl2 >
        player_fatigue_hl3 + 1e-8,
      na.rm = TRUE
    ),
    
    negative_workload = sum(
      player_fatigue_hl1 < 0 |
        player_fatigue_hl2 < 0 |
        player_fatigue_hl3 < 0,
      na.rm = TRUE
    ),
    
    infinite_workload = sum(
      is.infinite(player_fatigue_hl1) |
        is.infinite(player_fatigue_hl2) |
        is.infinite(player_fatigue_hl3)
    ),
    
    inconsistent_missingness = sum(
      is.na(player_fatigue_hl1) !=
        is.na(player_fatigue_hl2) |
        is.na(player_fatigue_hl2) !=
        is.na(player_fatigue_hl3)
    ),
    
    duplicate_player_games = sum(
      duplicated(
        pick(game_id, team_id, athlete_id)
      )
    )
  )

print(
  player_dynamic_workload_validation,
  width = Inf
)

stopifnot(
  all(
    unlist(player_dynamic_workload_validation) == 0
  ),
  nrow(nba_player_games) == 689498L
)

message("Dynamic individual player workload features constructed.")

# ============================================================
# 24. Individual overtime workload exposure
# ============================================================

nba_player_games <- nba_player_games |>
  mutate(
    game_overtime_periods = pmax(
      status_period - 4L, 0L
    ),
    
    game_overtime_minutes =
      5 * game_overtime_periods,
    
    player_overtime_exposure = case_when(
      played == 0L ~ 0,
      played == 1L ~ game_overtime_minutes,
      TRUE ~ NA_real_
    ),
    
    player_overtime_appearance = case_when(
      played == 0L ~ 0L,
      played == 1L ~ as.integer(
        game_overtime_periods > 0
      ),
      TRUE ~ NA_integer_
    )
  ) |>
  group_by(season, athlete_id) |>
  arrange(game_date_time, .by_group = TRUE) |>
  mutate(
    player_ot_exposure_last_3d =
      calculate_prior_minutes(
        game_date,
        player_overtime_exposure,
        3
      ),
    
    player_ot_exposure_last_7d =
      calculate_prior_minutes(
        game_date,
        player_overtime_exposure,
        7
      ),
    
    player_ot_exposure_last_14d =
      calculate_prior_minutes(
        game_date,
        player_overtime_exposure,
        14
      ),
    
    player_ot_exposure_last_30d =
      calculate_prior_minutes(
        game_date,
        player_overtime_exposure,
        30
      ),
    
    player_ot_games_last_7d =
      calculate_prior_appearances(
        game_date,
        player_overtime_appearance,
        7
      ),
    
    player_ot_games_last_14d =
      calculate_prior_appearances(
        game_date,
        player_overtime_appearance,
        14
      ),
    
    player_ot_fatigue_hl2 =
      calculate_decayed_player_workload(
        game_date_time,
        player_overtime_exposure,
        half_life_days = 2
      )
  ) |>
  ungroup()

# Summarize overtime exposure

player_overtime_summary <- nba_player_games |>
  summarise(
    observations = n(),
    
    overtime_appearances = sum(
      player_overtime_appearance == 1L,
      na.rm = TRUE
    ),
    
    overtime_appearance_share = mean(
      player_overtime_appearance[played == 1L],
      na.rm = TRUE
    ),
    
    maximum_overtime_periods = max(
      game_overtime_periods,
      na.rm = TRUE
    ),
    
    mean_ot_exposure_7d = mean(
      player_ot_exposure_last_7d,
      na.rm = TRUE
    ),
    
    maximum_ot_exposure_7d = max(
      player_ot_exposure_last_7d,
      na.rm = TRUE
    ),
    
    maximum_ot_exposure_30d = max(
      player_ot_exposure_last_30d,
      na.rm = TRUE
    ),
    
    recent_ot_exposure_records = sum(
      player_ot_exposure_last_7d > 0,
      na.rm = TRUE
    )
  )

print(player_overtime_summary, width = Inf)

# Validate overtime exposure

player_overtime_validation <- nba_player_games |>
  summarise(
    negative_overtime = sum(
      game_overtime_minutes < 0,
      na.rm = TRUE
    ),
    
    invalid_overtime_duration = sum(
      game_overtime_minutes %% 5 != 0,
      na.rm = TRUE
    ),
    
    nonparticipant_exposure_errors = sum(
      played == 0L &
        player_overtime_exposure != 0,
      na.rm = TRUE
    ),
    
    exposure_3d_violations = sum(
      player_ot_exposure_last_3d >
        player_ot_exposure_last_7d,
      na.rm = TRUE
    ),
    
    exposure_7d_violations = sum(
      player_ot_exposure_last_7d >
        player_ot_exposure_last_14d,
      na.rm = TRUE
    ),
    
    exposure_14d_violations = sum(
      player_ot_exposure_last_14d >
        player_ot_exposure_last_30d,
      na.rm = TRUE
    ),
    
    overtime_appearance_errors = sum(
      player_ot_games_last_7d >
        player_appearances_last_7d |
        player_ot_games_last_14d >
        player_appearances_last_14d,
      na.rm = TRUE
    ),
    
    negative_dynamic_exposure = sum(
      player_ot_fatigue_hl2 < 0,
      na.rm = TRUE
    ),
    
    duplicate_player_games = sum(
      duplicated(
        pick(game_id, team_id, athlete_id)
      )
    )
  )

print(
  player_overtime_validation,
  width = Inf
)

stopifnot(
  all(unlist(player_overtime_validation) == 0),
  nrow(nba_player_games) == 689498L
)

message("Individual overtime exposure features constructed.")

# ============================================================
# 25. Rotation depth and workload concentration
# ============================================================

calculate_minutes_hhi <- function(minutes) {
  
  if (anyNA(minutes)) {
    return(NA_real_)
  }
  
  total_minutes <- sum(minutes)
  
  if (total_minutes <= 0) {
    return(NA_real_)
  }
  
  shares <- minutes / total_minutes
  
  sum(shares^2)
}

calculate_top_minutes_share <- function(
    minutes, top_n
) {
  
  if (anyNA(minutes)) {
    return(NA_real_)
  }
  
  total_minutes <- sum(minutes)
  
  if (total_minutes <= 0) {
    return(NA_real_)
  }
  
  ranked_minutes <- sort(
    minutes,
    decreasing = TRUE
  )
  
  sum(head(ranked_minutes, top_n)) /
    total_minutes
}

nba_rotation_history <- nba_player_games |>
  group_by(game_id, team_id) |>
  summarise(
    roster_records = n(),
    
    players_used = if (
      anyNA(minutes)
    ) {
      NA_integer_
    } else {
      sum(minutes > 0)
    },
    
    players_10plus_minutes = if (
      anyNA(minutes)
    ) {
      NA_integer_
    } else {
      sum(minutes >= 10)
    },
    
    players_30plus_minutes = if (
      anyNA(minutes)
    ) {
      NA_integer_
    } else {
      sum(minutes >= 30)
    },
    
    total_player_minutes = sum(minutes),
    
    maximum_player_minutes = max(minutes),
    
    starter_minutes = if (
      anyNA(minutes) || anyNA(starter)
    ) {
      NA_real_
    } else {
      sum(minutes[starter == 1L])
    },
    
    bench_minutes = if (
      anyNA(minutes) || anyNA(starter)
    ) {
      NA_real_
    } else {
      sum(minutes[starter == 0L])
    },
    
    minutes_hhi = calculate_minutes_hhi(
      minutes
    ),
    
    top3_minutes_share =
      calculate_top_minutes_share(
        minutes, 3
      ),
    
    top5_minutes_share =
      calculate_top_minutes_share(
        minutes, 5
      ),
    
    .groups = "drop"
  ) |>
  mutate(
    effective_rotation_size = if_else(
      minutes_hhi > 0,
      1 / minutes_hhi,
      NA_real_
    ),
    
    starter_minutes_share = if_else(
      total_player_minutes > 0,
      starter_minutes / total_player_minutes,
      NA_real_
    ),
    
    bench_minutes_share = if_else(
      total_player_minutes > 0,
      bench_minutes / total_player_minutes,
      NA_real_
    )
  ) |>
  left_join(
    nba_team_games |>
      select(
        game_id,
        team_id,
        season,
        season_type,
        game_date,
        game_date_time,
        status_period
      ),
    by = c("game_id", "team_id"),
    relationship = "one-to-one"
  ) |>
  arrange(
    season,
    team_id,
    game_date_time
  )

# Summarize rotation characteristics

rotation_summary <- nba_rotation_history |>
  select(
    players_used,
    players_10plus_minutes,
    players_30plus_minutes,
    maximum_player_minutes,
    minutes_hhi,
    effective_rotation_size,
    top3_minutes_share,
    top5_minutes_share,
    starter_minutes_share,
    bench_minutes_share
  ) |>
  pivot_longer(
    everything(),
    names_to = "feature",
    values_to = "value"
  ) |>
  group_by(feature) |>
  summarise(
    observations = sum(!is.na(value)),
    
    missing = sum(is.na(value)),
    
    mean = mean(value, na.rm = TRUE),
    
    median = median(value, na.rm = TRUE),
    
    sd = sd(value, na.rm = TRUE),
    
    minimum = min(value, na.rm = TRUE),
    
    maximum = max(value, na.rm = TRUE),
    
    .groups = "drop"
  )

print(
  rotation_summary,
  n = Inf,
  width = Inf
)

# Controlled mathematical tests

stopifnot(
  isTRUE(all.equal(
    calculate_minutes_hhi(rep(24, 10)),
    0.10
  )),
  
  isTRUE(all.equal(
    1 / calculate_minutes_hhi(rep(24, 10)),
    10
  )),
  
  isTRUE(all.equal(
    calculate_top_minutes_share(
      rep(24, 10), 5
    ),
    0.50
  )),
  
  is.na(
    calculate_minutes_hhi(
      c(30, 25, NA_real_)
    )
  )
)

# Validate rotation statistics

rotation_validation <- nba_rotation_history |>
  summarise(
    duplicate_team_games = sum(
      duplicated(pick(game_id, team_id))
    ),
    
    invalid_hhi = sum(
      minutes_hhi <= 0 |
        minutes_hhi > 1,
      na.rm = TRUE
    ),
    
    effective_rotation_violations = sum(
      effective_rotation_size >
        players_used + 1e-8,
      na.rm = TRUE
    ),
    
    invalid_effective_rotation = sum(
      effective_rotation_size < 1 - 1e-8,
      na.rm = TRUE
    ),
    
    top_minutes_share_violations = sum(
      top3_minutes_share >
        top5_minutes_share + 1e-8,
      na.rm = TRUE
    ),
    
    invalid_top_minutes_shares = sum(
      top3_minutes_share < 0 |
        top3_minutes_share > 1 + 1e-8 |
        top5_minutes_share < 0 |
        top5_minutes_share > 1 + 1e-8,
      na.rm = TRUE
    ),
    
    starter_bench_share_errors = sum(
      abs(
        starter_minutes_share +
          bench_minutes_share - 1
      ) > 1e-8,
      na.rm = TRUE
    ),
    
    invalid_rotation_counts = sum(
      players_30plus_minutes >
        players_10plus_minutes |
        players_10plus_minutes >
        players_used |
        players_used > roster_records,
      na.rm = TRUE
    )
  )

print(rotation_validation, width = Inf)

# Assess team-game coverage

rotation_coverage <- tibble(
  expected_team_games = nrow(nba_team_games),
  
  available_rotation_records = nrow(
    nba_rotation_history
  ),
  
  missing_rotation_records =
    nrow(nba_team_games) -
    nrow(nba_rotation_history),
  
  complete_minutes_records = sum(
    !is.na(
      nba_rotation_history$total_player_minutes
    )
  )
)

print(rotation_coverage, width = Inf)

stopifnot(
  all(unlist(rotation_validation) == 0)
)

message("Team rotation history constructed.") 

# ============================================================
# 26. Historical team rotation characteristics
# ============================================================

calculate_prior_rolling_mean <- function(
    values,
    window_games,
    minimum_observations = ceiling(window_games / 2)
) {
  
  result <- rep(NA_real_, length(values))
  
  if (length(values) > 1L) {
    
    for (i in seq.int(2L, length(values))) {
      
      idx <- seq.int(
        max(1L, i - window_games),
        i - 1L
      )
      
      history <- values[idx]
      
      if (sum(!is.na(history)) >=
          minimum_observations) {
        
        result[i] <- mean(
          history,
          na.rm = TRUE
        )
      }
    }
  }
  
  result
}

rotation_metrics <- c(
  "players_used",
  "players_10plus_minutes",
  "players_30plus_minutes",
  "maximum_player_minutes",
  "minutes_hhi",
  "effective_rotation_size",
  "top3_minutes_share",
  "top5_minutes_share",
  "starter_minutes_share",
  "bench_minutes_share"
)

# Construct complete team-game rotation timeline

nba_pregame_rotation <- nba_team_games |>
  select(
    season,
    team_id,
    game_id,
    game_date_time
  ) |>
  left_join(
    nba_rotation_history |>
      select(
        game_id,
        team_id,
        all_of(rotation_metrics)
      ),
    by = c("game_id", "team_id"),
    relationship = "one-to-one"
  ) |>
  group_by(season, team_id) |>
  arrange(game_date_time, .by_group = TRUE) |>
  mutate(
    across(
      all_of(rotation_metrics),
      list(
        previous = ~ lag(.x),
        
        last_5g = ~ calculate_prior_rolling_mean(
          .x, 5L
        ),
        
        last_10g = ~ calculate_prior_rolling_mean(
          .x, 10L
        )
      ),
      .names = "{.col}_{.fn}"
    )
  ) |>
  ungroup() |>
  select(
    game_id,
    team_id,
    ends_with("_previous"),
    ends_with("_last_5g"),
    ends_with("_last_10g")
  )

# Controlled mathematical tests

test_rotation_values <- c(
  8, 9, 10, NA_real_, 12, 9
)

stopifnot(
  isTRUE(all.equal(
    calculate_prior_rolling_mean(
      test_rotation_values,
      window_games = 3L,
      minimum_observations = 2L
    ),
    c(NA, NA, 8.5, 9, 9.5, 11)
  ))
)

# Verify that current-game information is excluded

test_modified_rotation <- test_rotation_values

test_modified_rotation[6] <- 15

stopifnot(
  identical(
    calculate_prior_rolling_mean(
      test_rotation_values, 3L
    ),
    calculate_prior_rolling_mean(
      test_modified_rotation, 3L
    )
  )
)

# Summarize historical rotation features

pregame_rotation_summary <- nba_pregame_rotation |>
  select(-game_id, -team_id) |>
  pivot_longer(
    everything(),
    names_to = "feature",
    values_to = "value"
  ) |>
  group_by(feature) |>
  summarise(
    observations = sum(!is.na(value)),
    
    missing = sum(is.na(value)),
    
    coverage = mean(!is.na(value)),
    
    mean = mean(value, na.rm = TRUE),
    
    sd = sd(value, na.rm = TRUE),
    
    minimum = min(value, na.rm = TRUE),
    
    maximum = max(value, na.rm = TRUE),
    
    .groups = "drop"
  )

print(
  pregame_rotation_summary,
  n = Inf,
  width = Inf
)

# Validate historical rotation features

pregame_rotation_validation <- nba_pregame_rotation |>
  summarise(
    observations = n(),
    
    duplicate_team_games = sum(
      duplicated(pick(game_id, team_id))
    ),
    
    invalid_hhi = sum(
      minutes_hhi_last_5g <= 0 |
        minutes_hhi_last_5g > 1 |
        minutes_hhi_last_10g <= 0 |
        minutes_hhi_last_10g > 1,
      na.rm = TRUE
    ),
    
    invalid_rotation_size = sum(
      effective_rotation_size_last_5g < 1 |
        effective_rotation_size_last_10g < 1,
      na.rm = TRUE
    ),
    
    invalid_top5_share = sum(
      top5_minutes_share_last_5g < 0 |
        top5_minutes_share_last_5g > 1 + 1e-8 |
        top5_minutes_share_last_10g < 0 |
        top5_minutes_share_last_10g > 1 + 1e-8,
      na.rm = TRUE
    )
  )

print(
  pregame_rotation_validation,
  width = Inf
)

# Verify season-opening missingness

opening_rotation_errors <- nba_team_games |>
  filter(is.na(previous_game_id)) |>
  select(game_id, team_id) |>
  left_join(
    nba_pregame_rotation,
    by = c("game_id", "team_id"),
    relationship = "one-to-one"
  ) |>
  select(-game_id, -team_id) |>
  summarise(
    across(
      everything(),
      ~ sum(!is.na(.x))
    )
  )

stopifnot(
  pregame_rotation_validation$observations == 51492L,
  
  pregame_rotation_validation$duplicate_team_games == 0,
  
  pregame_rotation_validation$invalid_hhi == 0,
  
  pregame_rotation_validation$invalid_rotation_size == 0,
  
  pregame_rotation_validation$invalid_top5_share == 0,
  
  all(unlist(opening_rotation_errors) == 0),
  
  ncol(nba_pregame_rotation) == 32L
)

# Integrate historical rotation features

nba_team_games <- nba_team_games |>
  left_join(
    nba_pregame_rotation,
    by = c("game_id", "team_id"),
    relationship = "one-to-one"
  )

print(dim(nba_team_games))

message("Historical team rotation features constructed.")

# ============================================================
# 27. Pregame expected player rotation
# ============================================================

rotation_window_games <- 5L
minimum_rotation_games <- 3L

# Identify historical games with complete recorded minutes

eligible_rotation_games <- nba_rotation_history |>
  filter(
    !is.na(total_player_minutes),
    total_player_minutes > 0
  ) |>
  select(game_id, team_id)

# Historical player minutes available for estimation

historical_rotation_minutes <- nba_player_games |>
  semi_join(
    eligible_rotation_games,
    by = c("game_id", "team_id")
  ) |>
  select(
    game_id,
    team_id,
    athlete_id,
    minutes
  )

# Construct chronological team-game indices

team_rotation_timeline <- nba_team_games |>
  select(
    season,
    team_id,
    game_id,
    game_date_time
  ) |>
  group_by(season, team_id) |>
  arrange(game_date_time, .by_group = TRUE) |>
  mutate(
    team_game_number = row_number()
  ) |>
  ungroup()

# Link each target game to its previous five team-games

rotation_history_links <- map_dfr(
  seq_len(rotation_window_games),
  function(k) {
    
    team_rotation_timeline |>
      transmute(
        season,
        team_id,
        target_game_id = game_id,
        target_game_time = game_date_time,
        historical_game_number =
          team_game_number - k
      ) |>
      filter(historical_game_number > 0L)
  }
) |>
  inner_join(
    team_rotation_timeline |>
      transmute(
        season,
        team_id,
        historical_game_number = team_game_number,
        historical_game_id = game_id,
        historical_game_time = game_date_time
      ),
    by = c(
      "season",
      "team_id",
      "historical_game_number"
    ),
    relationship = "many-to-one"
  ) |>
  semi_join(
    eligible_rotation_games,
    by = c(
      "historical_game_id" = "game_id",
      "team_id"
    )
  )

# Determine available historical games per target game

rotation_history_counts <- rotation_history_links |>
  count(
    target_game_id,
    team_id,
    name = "historical_games_available"
  ) |>
  filter(
    historical_games_available >=
      minimum_rotation_games
  )

# Estimate expected minutes from historical participants

nba_expected_rotation <- rotation_history_links |>
  inner_join(
    rotation_history_counts,
    by = c("target_game_id", "team_id"),
    relationship = "many-to-one"
  ) |>
  inner_join(
    historical_rotation_minutes,
    by = c(
      "historical_game_id" = "game_id",
      "team_id"
    ),
    relationship = "many-to-many"
  ) |>
  group_by(
    season,
    team_id,
    target_game_id,
    target_game_time,
    athlete_id
  ) |>
  summarise(
    historical_games_available = first(
      historical_games_available
    ),
    
    historical_minutes = sum(minutes),
    
    historical_appearances = sum(minutes > 0),
    
    latest_source_time = max(
      historical_game_time
    ),
    
    .groups = "drop"
  ) |>
  mutate(
    expected_minutes =
      historical_minutes /
      historical_games_available
  ) |>
  filter(expected_minutes > 0) |>
  group_by(target_game_id, team_id) |>
  mutate(
    expected_rotation_weight =
      expected_minutes / sum(expected_minutes)
  ) |>
  ungroup() |>
  rename(
    game_id = target_game_id,
    game_date_time = target_game_time
  )

# Summarize expected rotation coverage

expected_rotation_team_summary <-
  nba_expected_rotation |>
  group_by(game_id, team_id) |>
  summarise(
    expected_rotation_players = n(),
    
    total_expected_minutes = sum(
      expected_minutes
    ),
    
    total_rotation_weight = sum(
      expected_rotation_weight
    ),
    
    expected_effective_rotation =
      1 / sum(expected_rotation_weight^2),
    
    .groups = "drop"
  )

expected_rotation_inventory <- tibble(
  candidate_player_games = nrow(
    nba_expected_rotation
  ),
  
  covered_team_games = nrow(
    expected_rotation_team_summary
  ),
  
  uncovered_team_games =
    nrow(nba_team_games) -
    nrow(expected_rotation_team_summary),
  
  coverage = nrow(
    expected_rotation_team_summary
  ) / nrow(nba_team_games),
  
  mean_rotation_players = mean(
    expected_rotation_team_summary$
      expected_rotation_players
  ),
  
  mean_expected_minutes = mean(
    expected_rotation_team_summary$
      total_expected_minutes
  ),
  
  mean_effective_rotation = mean(
    expected_rotation_team_summary$
      expected_effective_rotation
  )
)

print(
  expected_rotation_inventory,
  width = Inf
)

# Validate expected rotation estimates

expected_rotation_validation <- tibble(
  future_information_errors = sum(
    nba_expected_rotation$latest_source_time >=
      nba_expected_rotation$game_date_time
  ),
  
  duplicate_player_candidates = sum(
    duplicated(
      nba_expected_rotation |>
        select(game_id, team_id, athlete_id)
    )
  ),
  
  invalid_expected_minutes = sum(
    nba_expected_rotation$expected_minutes <= 0 |
      !is.finite(
        nba_expected_rotation$expected_minutes
      )
  ),
  
  invalid_weights = sum(
    nba_expected_rotation$
      expected_rotation_weight <= 0 |
      nba_expected_rotation$
      expected_rotation_weight > 1
  ),
  
  weight_sum_errors = sum(
    abs(
      expected_rotation_team_summary$
        total_rotation_weight - 1
    ) > 1e-8
  ),
  
  insufficient_history_errors = sum(
    nba_expected_rotation$
      historical_games_available <
      minimum_rotation_games
  ),
  
  excessive_history_errors = sum(
    nba_expected_rotation$
      historical_games_available >
      rotation_window_games
  )
)

print(
  expected_rotation_validation,
  width = Inf
)

stopifnot(
  all(
    unlist(expected_rotation_validation) == 0
  )
)

message("Pregame expected rotation candidates constructed.")

# ============================================================
# 28. Evaluate expected player workloads at target tipoff
# Optimized vectorized implementation
# ============================================================

evaluate_candidate_workload_fast <- function(
    target_times,
    history_times,
    history_minutes,
    history_overtime
) {
  
  targets <- as.numeric(target_times)
  history <- as.numeric(history_times)
  
  n <- length(targets)
  
  # Strictly historical observations
  
  upper <- findInterval(
    targets,
    history,
    left.open = TRUE
  )
  
  # Vectorized rolling sums with missing-value propagation
  
  rolling_sum <- function(values, window_days) {
    
    lower <- findInterval(
      targets - window_days * 86400,
      history,
      left.open = TRUE
    )
    
    cumulative_values <- c(
      0,
      cumsum(replace(values, is.na(values), 0))
    )
    
    cumulative_missing <- c(
      0,
      cumsum(is.na(values))
    )
    
    output <-
      cumulative_values[upper + 1L] -
      cumulative_values[lower + 1L]
    
    missing_count <-
      cumulative_missing[upper + 1L] -
      cumulative_missing[lower + 1L]
    
    output[missing_count > 0] <- NA_real_
    
    output
  }
  
  # Calculate elapsed days simultaneously
  
  elapsed_days <- outer(
    targets,
    history,
    "-"
  ) / 86400
  
  eligible <- elapsed_days > 0 &
    elapsed_days <= 30
  
  # Vectorized exponential workload
  
  decayed_sum <- function(values, half_life) {
    
    weights <- 2^(
      -pmax(elapsed_days, 0) / half_life
    )
    
    weights[!eligible] <- 0
    
    clean_values <- replace(
      values,
      is.na(values),
      0
    )
    
    output <- as.numeric(
      weights %*% clean_values
    )
    
    missing_count <- as.numeric(
      eligible %*% as.integer(is.na(values))
    )
    
    output[missing_count > 0] <- NA_real_
    
    output
  }
  
  # Determine most recent confirmed appearance
  
  event_indices <- seq_along(history)
  
  appearance_indices <- cummax(
    ifelse(
      !is.na(history_minutes) &
        history_minutes > 0,
      event_indices,
      0L
    )
  )
  
  unknown_indices <- cummax(
    ifelse(
      is.na(history_minutes),
      event_indices,
      0L
    )
  )
  
  latest_appearance <- c(
    0L, appearance_indices
  )[upper + 1L]
  
  latest_unknown <- c(
    0L, unknown_indices
  )[upper + 1L]
  
  valid_appearance <-
    latest_appearance > latest_unknown &
    latest_appearance > 0L
  
  previous_times <- rep(NA_real_, n)
  
  previous_times[valid_appearance] <-
    history[latest_appearance[valid_appearance]]
  
  recovery_hours <-
    (targets - previous_times) / 3600
  
  target_dates <- as.Date(
    as.POSIXct(
      targets,
      origin = "1970-01-01",
      tz = "America/New_York"
    ),
    tz = "America/New_York"
  )
  
  previous_dates <- as.Date(
    as.POSIXct(
      previous_times,
      origin = "1970-01-01",
      tz = "America/New_York"
    ),
    tz = "America/New_York"
  )
  
  tibble(
    expected_player_minutes_3d =
      rolling_sum(history_minutes, 3),
    
    expected_player_minutes_7d =
      rolling_sum(history_minutes, 7),
    
    expected_player_minutes_14d =
      rolling_sum(history_minutes, 14),
    
    expected_player_minutes_30d =
      rolling_sum(history_minutes, 30),
    
    expected_player_fatigue_hl1 =
      decayed_sum(history_minutes, 1),
    
    expected_player_fatigue_hl2 =
      decayed_sum(history_minutes, 2),
    
    expected_player_fatigue_hl3 =
      decayed_sum(history_minutes, 3),
    
    expected_player_ot_exposure_7d =
      rolling_sum(history_overtime, 7),
    
    expected_player_ot_fatigue_hl2 =
      decayed_sum(history_overtime, 2),
    
    expected_player_recovery_hours =
      recovery_hours,
    
    expected_player_b2b =
      as.numeric(target_dates - previous_dates == 1)
  )
}

# ------------------------------------------------------------
# Controlled mathematical tests
# ------------------------------------------------------------

candidate_test_times <- as.POSIXct(
  c(
    "2025-01-01 19:00:00",
    "2025-01-02 19:00:00",
    "2025-01-03 19:00:00"
  ),
  tz = "America/New_York"
)

candidate_test <- evaluate_candidate_workload_fast(
  target_times = candidate_test_times[3],
  history_times = candidate_test_times,
  history_minutes = c(40, 30, 48),
  history_overtime = c(0, 5, 10)
)

stopifnot(
  isTRUE(all.equal(
    candidate_test$expected_player_minutes_3d,
    70
  )),
  
  isTRUE(all.equal(
    candidate_test$expected_player_fatigue_hl1,
    25
  )),
  
  candidate_test$expected_player_recovery_hours == 24,
  
  candidate_test$expected_player_b2b == 1,
  
  candidate_test$expected_player_ot_exposure_7d == 5
)

# Verify exclusion of current-game minutes

current_game_test <- evaluate_candidate_workload_fast(
  target_times = candidate_test_times[3],
  history_times = candidate_test_times,
  history_minutes = c(40, 30, NA_real_),
  history_overtime = c(0, 5, NA_real_)
)

stopifnot(
  isTRUE(all.equal(
    candidate_test,
    current_game_test,
    tolerance = 1e-8
  ))
)

# Verify exact rolling-window boundaries

boundary_times <- as.POSIXct(
  c(
    "2025-01-01 19:00:00",
    "2025-01-02 19:00:00",
    "2025-01-04 19:00:00",
    "2025-01-05 19:00:00"
  ),
  tz = "America/New_York"
)

boundary_test <- evaluate_candidate_workload_fast(
  target_times = boundary_times[3],
  history_times = boundary_times,
  history_minutes = c(30, 40, 48, 35),
  history_overtime = c(0, 5, 10, 0)
)

stopifnot(
  boundary_test$expected_player_minutes_3d == 70,
  
  boundary_test$expected_player_recovery_hours == 48
)

# Verify historical missing-minute propagation

missing_history_test <- evaluate_candidate_workload_fast(
  target_times = candidate_test_times[3],
  history_times = candidate_test_times,
  history_minutes = c(40, NA_real_, 48),
  history_overtime = c(0, NA_real_, 10)
)

stopifnot(
  is.na(
    missing_history_test$expected_player_minutes_3d
  ),
  
  is.na(
    missing_history_test$expected_player_fatigue_hl2
  ),
  
  is.na(
    missing_history_test$expected_player_recovery_hours
  )
)

# Verify zero-workload initialization

opening_workload_test <- evaluate_candidate_workload_fast(
  target_times = candidate_test_times[1],
  history_times = candidate_test_times,
  history_minutes = c(40, 30, 48),
  history_overtime = c(0, 5, 10)
)

stopifnot(
  all(unlist(opening_workload_test[1:9]) == 0),
  
  is.na(
    opening_workload_test$expected_player_recovery_hours
  )
)

message("Controlled workload tests passed.")

# ------------------------------------------------------------
# Organize historical player workload records
# ------------------------------------------------------------

player_history_lookup <- nba_player_games |>
  select(
    season,
    athlete_id,
    game_date_time,
    minutes,
    player_overtime_exposure
  ) |>
  arrange(
    season,
    athlete_id,
    game_date_time
  ) |>
  tidyr::nest(
    .by = c(season, athlete_id),
    .key = "history"
  )

# Organize expected player candidates

candidate_workload_groups <- nba_expected_rotation |>
  tidyr::nest(
    .by = c(season, athlete_id),
    .key = "targets"
  ) |>
  left_join(
    player_history_lookup,
    by = c("season", "athlete_id"),
    relationship = "one-to-one"
  )

# Verify historical coverage and chronological ordering

stopifnot(
  all(
    map_lgl(
      candidate_workload_groups$history,
      ~ is.data.frame(.x) && nrow(.x) > 0L
    )
  ),
  
  all(
    map_lgl(
      candidate_workload_groups$history,
      ~ !is.unsorted(
        as.numeric(.x$game_date_time)
      )
    )
  )
)

message(
  "Prepared ",
  nrow(candidate_workload_groups),
  " player-season workload groups."
)

# ------------------------------------------------------------
# Evaluate workload using optimized implementation
# ------------------------------------------------------------

message("Evaluating expected player workloads...")

optimized_workload_runtime <- system.time({
  
  nba_expected_player_workload <-
    candidate_workload_groups |>
    mutate(
      evaluated = map2(
        targets,
        history,
        function(targets, historical) {
          
          workload <- evaluate_candidate_workload_fast(
            target_times = targets$game_date_time,
            
            history_times = historical$game_date_time,
            
            history_minutes = historical$minutes,
            
            history_overtime =
              historical$player_overtime_exposure
          )
          
          bind_cols(targets, workload)
        }
      )
    ) |>
    select(
      season,
      athlete_id,
      evaluated
    ) |>
    unnest(evaluated)
})

print(optimized_workload_runtime)

message("Expected player workload computation complete.")

# Release temporary intermediate objects

rm(
  candidate_workload_groups,
  player_history_lookup
)

gc()

# ------------------------------------------------------------
# Summarize expected player workload distributions
# ------------------------------------------------------------

expected_player_workload_summary <-
  nba_expected_player_workload |>
  select(starts_with("expected_player_")) |>
  pivot_longer(
    everything(),
    names_to = "feature",
    values_to = "value"
  ) |>
  group_by(feature) |>
  summarise(
    observations = sum(!is.na(value)),
    
    missing = sum(is.na(value)),
    
    coverage = mean(!is.na(value)),
    
    mean = mean(value, na.rm = TRUE),
    
    median = median(value, na.rm = TRUE),
    
    sd = sd(value, na.rm = TRUE),
    
    p95 = quantile(
      value, 0.95, na.rm = TRUE
    ),
    
    maximum = max(value, na.rm = TRUE),
    
    .groups = "drop"
  )

print(
  expected_player_workload_summary,
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# Validate full expected player workload dataset
# ------------------------------------------------------------

expected_player_workload_validation <-
  nba_expected_player_workload |>
  summarise(
    candidate_records = n(),
    
    duplicate_candidates = sum(
      duplicated(
        pick(game_id, team_id, athlete_id)
      )
    ),
    
    minutes_3d_violations = sum(
      expected_player_minutes_3d >
        expected_player_minutes_7d,
      na.rm = TRUE
    ),
    
    minutes_7d_violations = sum(
      expected_player_minutes_7d >
        expected_player_minutes_14d,
      na.rm = TRUE
    ),
    
    minutes_14d_violations = sum(
      expected_player_minutes_14d >
        expected_player_minutes_30d,
      na.rm = TRUE
    ),
    
    fatigue_hl1_violations = sum(
      expected_player_fatigue_hl1 >
        expected_player_fatigue_hl2 + 1e-8,
      na.rm = TRUE
    ),
    
    fatigue_hl2_violations = sum(
      expected_player_fatigue_hl2 >
        expected_player_fatigue_hl3 + 1e-8,
      na.rm = TRUE
    ),
    
    nonpositive_recovery = sum(
      expected_player_recovery_hours <= 0,
      na.rm = TRUE
    ),
    
    negative_workload = sum(
      expected_player_minutes_3d < 0 |
        expected_player_minutes_7d < 0 |
        expected_player_minutes_14d < 0 |
        expected_player_minutes_30d < 0 |
        expected_player_fatigue_hl1 < 0 |
        expected_player_fatigue_hl2 < 0 |
        expected_player_fatigue_hl3 < 0,
      na.rm = TRUE
    ),
    
    future_information_errors = sum(
      latest_source_time >= game_date_time
    ),
    
    invalid_back_to_back = sum(
      !is.na(expected_player_b2b) &
        !expected_player_b2b %in% c(0, 1)
    ),
    
    infinite_workload = sum(
      if_any(
        starts_with("expected_player_"),
        ~ is.infinite(.x)
      )
    )
  )

print(
  expected_player_workload_validation,
  width = Inf
)

stopifnot(
  expected_player_workload_validation$
    candidate_records == nrow(nba_expected_rotation),
  
  all(
    unlist(
      expected_player_workload_validation |>
        select(-candidate_records)
    ) == 0
  )
)

# ------------------------------------------------------------
# Record computational performance
# ------------------------------------------------------------

expected_workload_runtime_summary <- tibble(
  candidate_records = nrow(
    nba_expected_player_workload
  ),
  
  elapsed_seconds = unname(
    optimized_workload_runtime["elapsed"]
  ),
  
  elapsed_minutes = elapsed_seconds / 60,
  
  records_per_second =
    candidate_records / elapsed_seconds
)

print(
  expected_workload_runtime_summary,
  width = Inf
)

# Final dataset dimensions

print(dim(nba_expected_player_workload))

gc()

message(
  "Optimized expected player workloads constructed."
)

# ============================================================
# 29. Expected minutes-weighted team workload
# ============================================================

minimum_workload_coverage <- 0.90

calculate_weighted_workload <- function(
    values,
    weights,
    minimum_coverage = 0.90
) {
  
  valid <- !is.na(values) &
    is.finite(values) &
    !is.na(weights) &
    is.finite(weights)
  
  observed_weight <- sum(weights[valid])
  
  if (
    observed_weight < minimum_coverage - 1e-8 ||
    observed_weight <= 0
  ) {
    return(NA_real_)
  }
  
  sum(
    values[valid] * weights[valid]
  ) / observed_weight
}

# ------------------------------------------------------------
# Aggregate expected individual workloads
# ------------------------------------------------------------

nba_team_player_workload <-
  nba_expected_player_workload |>
  group_by(game_id, team_id) |>
  summarise(
    expected_rotation_players = n(),
    
    expected_rotation_minutes = sum(
      expected_minutes
    ),
    
    expected_rotation_hhi = sum(
      expected_rotation_weight^2
    ),
    
    expected_effective_rotation_size =
      1 / expected_rotation_hhi,
    
    across(
      starts_with("expected_player_"),
      ~ calculate_weighted_workload(
        values = .x,
        weights = expected_rotation_weight,
        minimum_coverage =
          minimum_workload_coverage
      ),
      .names = "team_{.col}"
    ),
    
    .groups = "drop"
  )

# ------------------------------------------------------------
# Controlled mathematical tests
# ------------------------------------------------------------

stopifnot(
  isTRUE(all.equal(
    calculate_weighted_workload(
      c(40, 20),
      c(0.75, 0.25)
    ),
    35
  )),
  
  isTRUE(all.equal(
    calculate_weighted_workload(
      c(40, 20, NA_real_),
      c(0.60, 0.35, 0.05)
    ),
    31 / 0.95
  )),
  
  is.na(
    calculate_weighted_workload(
      c(40, 20, NA_real_),
      c(0.50, 0.30, 0.20)
    )
  ),
  
  is.na(
    calculate_weighted_workload(
      c(NA_real_, NA_real_),
      c(0.50, 0.50)
    )
  )
)

# ------------------------------------------------------------
# Summarize team-level workload distributions
# ------------------------------------------------------------

team_player_workload_summary <-
  nba_team_player_workload |>
  select(-game_id, -team_id) |>
  pivot_longer(
    everything(),
    names_to = "feature",
    values_to = "value"
  ) |>
  group_by(feature) |>
  summarise(
    observations = sum(!is.na(value)),
    
    missing = sum(is.na(value)),
    
    mean = mean(value, na.rm = TRUE),
    
    median = median(value, na.rm = TRUE),
    
    sd = sd(value, na.rm = TRUE),
    
    p95 = quantile(
      value, 0.95, na.rm = TRUE
    ),
    
    maximum = max(value, na.rm = TRUE),
    
    .groups = "drop"
  )

print(
  team_player_workload_summary,
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# Validate aggregated workload features
# ------------------------------------------------------------

team_player_workload_validation <-
  nba_team_player_workload |>
  summarise(
    duplicate_team_games = sum(
      duplicated(pick(game_id, team_id))
    ),
    
    invalid_rotation_hhi = sum(
      expected_rotation_hhi <= 0 |
        expected_rotation_hhi > 1 + 1e-8
    ),
    
    invalid_rotation_size = sum(
      expected_effective_rotation_size >
        expected_rotation_players + 1e-8
    ),
    
    invalid_b2b_share = sum(
      team_expected_player_b2b < 0 |
        team_expected_player_b2b > 1 + 1e-8,
      na.rm = TRUE
    ),
    
    negative_workload = sum(
      if_any(
        starts_with("team_expected_player_"),
        ~ .x < -1e-8
      ),
      na.rm = TRUE
    ),
    
    infinite_workload = sum(
      if_any(
        starts_with("team_expected_player_"),
        ~ is.infinite(.x)
      )
    ),
    
    invalid_recovery = sum(
      team_expected_player_recovery_hours <= 0,
      na.rm = TRUE
    )
  )

print(
  team_player_workload_validation,
  width = Inf
)

stopifnot(
  all(
    unlist(team_player_workload_validation) == 0
  ),
  
  nrow(nba_team_player_workload) ==
    nrow(expected_rotation_team_summary),
  
  ncol(nba_team_player_workload) == 17L
)

# ------------------------------------------------------------
# Integrate into primary team-game dataset
# ------------------------------------------------------------

nba_team_games <- nba_team_games |>
  left_join(
    nba_team_player_workload,
    by = c("game_id", "team_id"),
    relationship = "one-to-one"
  )

# Assess final workload feature coverage

team_workload_coverage <- tibble(
  total_team_games = nrow(nba_team_games),
  
  expected_rotation_available = sum(
    !is.na(
      nba_team_games$expected_rotation_players
    )
  ),
  
  weighted_minutes_7d_available = sum(
    !is.na(
      nba_team_games$
        team_expected_player_minutes_7d
    )
  ),
  
  weighted_fatigue_hl2_available = sum(
    !is.na(
      nba_team_games$
        team_expected_player_fatigue_hl2
    )
  ),
  
  weighted_recovery_available = sum(
    !is.na(
      nba_team_games$
        team_expected_player_recovery_hours
    )
  )
)

print(team_workload_coverage, width = Inf)

stopifnot(
  nrow(nba_team_games) == 51492L,
  ncol(nba_team_games) == 170L
)

print(dim(nba_team_games))

message(
  "Expected minutes-weighted team workload constructed."
)

# ============================================================
# 30. Expected rotation accuracy assessment
# ============================================================

# Identify games eligible for rotation evaluation

rotation_evaluation_keys <- expected_rotation_team_summary |>
  select(game_id, team_id) |>
  inner_join(
    eligible_rotation_games,
    by = c("game_id", "team_id"),
    relationship = "one-to-one"
  )

# Construct realized player rotation weights

actual_rotation_minutes <- nba_player_games |>
  semi_join(
    rotation_evaluation_keys,
    by = c("game_id", "team_id")
  ) |>
  filter(minutes > 0) |>
  group_by(game_id, team_id) |>
  mutate(
    actual_rotation_weight =
      minutes / sum(minutes)
  ) |>
  ungroup() |>
  transmute(
    game_id,
    team_id,
    athlete_id,
    actual_minutes = minutes,
    actual_rotation_weight
  )

# Construct expected rotation evaluation records

expected_rotation_evaluation <- nba_expected_rotation |>
  semi_join(
    rotation_evaluation_keys,
    by = c("game_id", "team_id")
  ) |>
  select(
    game_id,
    team_id,
    athlete_id,
    expected_minutes,
    expected_rotation_weight
  )

# Compare expected and realized rotations

rotation_comparison <- expected_rotation_evaluation |>
  full_join(
    actual_rotation_minutes,
    by = c(
      "game_id",
      "team_id",
      "athlete_id"
    ),
    relationship = "one-to-one"
  ) |>
  mutate(
    across(
      c(
        expected_minutes,
        expected_rotation_weight,
        actual_minutes,
        actual_rotation_weight
      ),
      ~ replace_na(.x, 0)
    ),
    
    absolute_minutes_error = abs(
      expected_minutes - actual_minutes
    ),
    
    squared_minutes_error = (
      expected_minutes - actual_minutes
    )^2,
    
    rotation_overlap = pmin(
      expected_rotation_weight,
      actual_rotation_weight
    )
  )

# ------------------------------------------------------------
# Team-game rotation accuracy
# ------------------------------------------------------------

nba_rotation_accuracy <- rotation_comparison |>
  group_by(game_id, team_id) |>
  summarise(
    expected_players = sum(
      expected_minutes > 0
    ),
    
    actual_players = sum(
      actual_minutes > 0
    ),
    
    correctly_expected_players = sum(
      expected_minutes > 0 &
        actual_minutes > 0
    ),
    
    unexpected_players = sum(
      expected_minutes == 0 &
        actual_minutes > 0
    ),
    
    expected_nonparticipants = sum(
      expected_minutes > 0 &
        actual_minutes == 0
    ),
    
    actual_minutes_coverage = sum(
      actual_rotation_weight[
        expected_minutes > 0
      ]
    ),
    
    expected_minutes_utilization = sum(
      expected_rotation_weight[
        actual_minutes > 0
      ]
    ),
    
    rotation_overlap_score = sum(
      rotation_overlap
    ),
    
    rotation_allocation_error =
      0.5 * sum(
        abs(
          expected_rotation_weight -
            actual_rotation_weight
        )
      ),
    
    player_minutes_mae = mean(
      absolute_minutes_error
    ),
    
    player_minutes_rmse = sqrt(
      mean(squared_minutes_error)
    ),
    
    expected_effective_rotation =
      1 / sum(expected_rotation_weight^2),
    
    actual_effective_rotation =
      1 / sum(actual_rotation_weight^2),
    
    expected_weight_sum = sum(
      expected_rotation_weight
    ),
    
    actual_weight_sum = sum(
      actual_rotation_weight
    ),
    
    .groups = "drop"
  ) |>
  mutate(
    effective_rotation_error =
      expected_effective_rotation -
      actual_effective_rotation
  ) |>
  left_join(
    nba_team_games |>
      select(
        game_id,
        team_id,
        season,
        game_date,
        back_to_back,
        rest_days
      ),
    by = c("game_id", "team_id"),
    relationship = "one-to-one"
  )

# ------------------------------------------------------------
# Overall rotation estimation performance
# ------------------------------------------------------------

rotation_accuracy_summary <- nba_rotation_accuracy |>
  summarise(
    evaluated_team_games = n(),
    
    mean_expected_players = mean(
      expected_players
    ),
    
    mean_actual_players = mean(
      actual_players
    ),
    
    mean_unexpected_players = mean(
      unexpected_players
    ),
    
    mean_expected_nonparticipants = mean(
      expected_nonparticipants
    ),
    
    mean_actual_minutes_coverage = mean(
      actual_minutes_coverage
    ),
    
    mean_expected_utilization = mean(
      expected_minutes_utilization
    ),
    
    mean_rotation_overlap = mean(
      rotation_overlap_score
    ),
    
    median_rotation_overlap = median(
      rotation_overlap_score
    ),
    
    p05_rotation_overlap = quantile(
      rotation_overlap_score, 0.05
    ),
    
    mean_player_minutes_mae = mean(
      player_minutes_mae
    ),
    
    mean_player_minutes_rmse = mean(
      player_minutes_rmse
    ),
    
    effective_rotation_bias = mean(
      effective_rotation_error
    ),
    
    effective_rotation_mae = mean(
      abs(effective_rotation_error)
    )
  )

print(rotation_accuracy_summary, width = Inf)

# ------------------------------------------------------------
# Rotation accuracy by scheduling conditions
# ------------------------------------------------------------

rotation_accuracy_by_rest <- nba_rotation_accuracy |>
  filter(!is.na(back_to_back)) |>
  group_by(back_to_back) |>
  summarise(
    team_games = n(),
    
    mean_actual_minutes_coverage = mean(
      actual_minutes_coverage
    ),
    
    mean_rotation_overlap = mean(
      rotation_overlap_score
    ),
    
    mean_minutes_mae = mean(
      player_minutes_mae
    ),
    
    mean_unexpected_players = mean(
      unexpected_players
    ),
    
    mean_effective_rotation_error = mean(
      effective_rotation_error
    ),
    
    .groups = "drop"
  )

print(rotation_accuracy_by_rest, width = Inf)

# ------------------------------------------------------------
# Validate rotation evaluation
# ------------------------------------------------------------

rotation_accuracy_validation <- nba_rotation_accuracy |>
  summarise(
    duplicate_team_games = sum(
      duplicated(pick(game_id, team_id))
    ),
    
    expected_weight_errors = sum(
      abs(expected_weight_sum - 1) > 1e-8
    ),
    
    actual_weight_errors = sum(
      abs(actual_weight_sum - 1) > 1e-8
    ),
    
    invalid_overlap = sum(
      rotation_overlap_score < -1e-8 |
        rotation_overlap_score > 1 + 1e-8
    ),
    
    invalid_coverage = sum(
      actual_minutes_coverage < -1e-8 |
        actual_minutes_coverage > 1 + 1e-8
    ),
    
    overlap_identity_errors = sum(
      abs(
        rotation_overlap_score +
          rotation_allocation_error - 1
      ) > 1e-8
    ),
    
    invalid_minutes_errors = sum(
      player_minutes_mae < 0 |
        player_minutes_rmse < 0
    ),
    
    rotation_count_errors = sum(
      correctly_expected_players +
        unexpected_players != actual_players |
        
        correctly_expected_players +
        expected_nonparticipants !=
        expected_players
    )
  )

print(
  rotation_accuracy_validation,
  width = Inf
)

stopifnot(
  all(
    unlist(rotation_accuracy_validation) == 0
  ),
  
  nrow(nba_rotation_accuracy) ==
    nrow(rotation_evaluation_keys)
)

# Release intermediate evaluation records

rm(
  rotation_comparison,
  expected_rotation_evaluation,
  actual_rotation_minutes
)

gc()

message("Expected rotation accuracy assessment completed.")


# ============================================================
# 31. Final player workload validation and audit
# ============================================================

# Identify integrated pregame workload features

integrated_workload_features <- c(
  "expected_rotation_players",
  "expected_rotation_minutes",
  "expected_rotation_hhi",
  "expected_effective_rotation_size",
  grep(
    "^team_expected_player_",
    names(nba_team_games),
    value = TRUE
  )
)

# Identify retrospective evaluation variables

prohibited_rotation_predictors <- c(
  "actual_minutes",
  "actual_rotation_weight",
  "actual_minutes_coverage",
  "expected_minutes_utilization",
  "rotation_overlap_score",
  "rotation_allocation_error",
  "player_minutes_mae",
  "player_minutes_rmse",
  "actual_effective_rotation",
  "effective_rotation_error",
  "unexpected_players",
  "expected_nonparticipants"
)

# Validate temporal source ordering

workload_temporal_validation <-
  nba_expected_player_workload |>
  summarise(
    candidate_records = n(),
    
    future_source_errors = sum(
      latest_source_time >= game_date_time
    ),
    
    missing_source_times = sum(
      is.na(latest_source_time)
    ),
    
    duplicate_candidates = sum(
      duplicated(
        pick(game_id, team_id, athlete_id)
      )
    )
  )

print(
  workload_temporal_validation,
  width = Inf
)

# Verify integrated workload coverage

final_workload_coverage <- nba_team_games |>
  select(
    all_of(integrated_workload_features)
  ) |>
  pivot_longer(
    everything(),
    names_to = "feature",
    values_to = "value"
  ) |>
  group_by(feature) |>
  summarise(
    observations = sum(!is.na(value)),
    
    missing = sum(is.na(value)),
    
    coverage = mean(!is.na(value)),
    
    mean = mean(value, na.rm = TRUE),
    
    sd = sd(value, na.rm = TRUE),
    
    .groups = "drop"
  )

print(
  final_workload_coverage,
  n = Inf,
  width = Inf
)

# Check season-opening workload availability

opening_workload_errors <- nba_team_games |>
  filter(is.na(previous_game_id)) |>
  summarise(
    across(
      all_of(integrated_workload_features),
      ~ sum(!is.na(.x))
    )
  )

# Final integrated workload checks

final_workload_validation <- tibble(
  team_game_records = nrow(nba_team_games),
  
  total_variables = ncol(nba_team_games),
  
  integrated_workload_variables =
    length(integrated_workload_features),
  
  duplicate_team_games = sum(
    duplicated(
      nba_team_games |>
        select(game_id, team_id)
    )
  ),
  
  prohibited_predictors = sum(
    prohibited_rotation_predictors %in%
      names(nba_team_games)
  ),
  
  future_source_errors =
    workload_temporal_validation$
    future_source_errors,
  
  missing_source_times =
    workload_temporal_validation$
    missing_source_times,
  
  opening_workload_errors = sum(
    unlist(opening_workload_errors)
  )
)

print(
  final_workload_validation,
  width = Inf
)

stopifnot(
  final_workload_validation$
    team_game_records == 51492L,
  
  final_workload_validation$
    total_variables == 170L,
  
  final_workload_validation$
    integrated_workload_variables == 15L,
  
  final_workload_validation$
    duplicate_team_games == 0,
  
  final_workload_validation$
    prohibited_predictors == 0,
  
  final_workload_validation$
    future_source_errors == 0,
  
  final_workload_validation$
    missing_source_times == 0,
  
  final_workload_validation$
    opening_workload_errors == 0
)

# ------------------------------------------------------------
# Save player workload audit reports
# ------------------------------------------------------------

player_workload_audit_dir <- file.path(
  "results",
  "validation",
  "nba",
  "player_workload"
)

dir.create(
  player_workload_audit_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

workload_audit_reports <- list(
  player_recovery_validation =
    player_recovery_validation,
  
  rolling_workload_validation =
    player_rolling_workload_validation,
  
  dynamic_workload_validation =
    player_dynamic_workload_validation,
  
  overtime_validation =
    player_overtime_validation,
  
  rotation_coverage =
    rotation_coverage,
  
  expected_rotation_validation =
    expected_rotation_validation,
  
  expected_player_workload_validation =
    expected_player_workload_validation,
  
  team_player_workload_validation =
    team_player_workload_validation,
  
  rotation_accuracy_summary =
    rotation_accuracy_summary,
  
  rotation_accuracy_by_rest =
    rotation_accuracy_by_rest,
  
  workload_runtime_summary =
    expected_workload_runtime_summary,
  
  final_workload_coverage =
    final_workload_coverage,
  
  final_workload_validation =
    final_workload_validation
)

iwalk(
  workload_audit_reports,
  function(report, report_name) {
    
    write_csv(
      report,
      file.path(
        player_workload_audit_dir,
        paste0(report_name, ".csv")
      )
    )
  }
)

# Save benchmark if available in current session

if (exists("benchmark_summary")) {
  
  write_csv(
    benchmark_summary,
    file.path(
      player_workload_audit_dir,
      "optimization_benchmark.csv"
    )
  )
}

print(
  list.files(player_workload_audit_dir)
)

message(
  "Final player workload validation and audit completed."
)

# ============================================================
# 32. Opponent scheduling features
# ============================================================

opponent_schedule_features <- c(
  
  # Rest and recovery
  
  "days_between_games",
  "hours_between_games",
  "rest_days",
  "back_to_back",
  
  # Schedule congestion
  
  "games_last_3d",
  "games_last_5d",
  "games_last_7d",
  "games_last_14d",
  "games_last_30d",
  "three_in_four",
  "four_in_five",
  "four_in_six",
  "five_in_seven",
  "consecutive_playing_days",
  
  # Home and road sequences
  
  "consecutive_home_games",
  "consecutive_road_games",
  "consecutive_neutral_games",
  "home_games_last_7d",
  "road_games_last_7d",
  "home_games_last_14d",
  "road_games_last_14d",
  
  # Travel distance and direction
  
  "travel_distance_miles",
  "venue_change",
  "longitude_change",
  "latitude_change",
  "eastward_travel",
  "westward_travel",
  "northward_travel",
  "southward_travel",
  
  # Time-zone displacement
  
  "timezone_change_hours",
  "absolute_timezone_change",
  "clock_advance_hours",
  "clock_delay_hours",
  "timezone_crossing",
  
  # Body-clock proxies
  
  "previous_zone_tipoff_hour",
  "body_clock_sin",
  "body_clock_cos",
  
  # Recovery-adjusted travel
  
  "travel_miles_per_recovery_day",
  "timezone_hours_per_recovery_day",
  "eastward_miles_per_recovery_day",
  "westward_miles_per_recovery_day",
  "clock_advance_per_recovery_day",
  "clock_delay_per_recovery_day",
  
  # Cumulative travel exposure
  
  "travel_miles_last_3d",
  "travel_miles_last_7d",
  "travel_miles_last_14d",
  "travel_miles_last_30d",
  "timezone_hours_last_3d",
  "timezone_hours_last_7d",
  "timezone_hours_last_14d",
  "timezone_hours_last_30d",
  
  # Dynamic scheduling fatigue
  
  "travel_fatigue_hl1",
  "travel_fatigue_hl2",
  "travel_fatigue_hl3",
  "game_fatigue_hl1",
  "game_fatigue_hl2",
  "game_fatigue_hl3",
  
  # Dynamic circadian adaptation
  
  "circadian_symmetric",
  "circadian_moderate",
  "circadian_strong",
  "circadian_absolute_symmetric",
  "circadian_absolute_moderate",
  "circadian_absolute_strong",
  "circadian_advance_burden",
  "circadian_delay_burden",
  "adjusted_body_clock_hour",
  "adjusted_body_clock_sin",
  "adjusted_body_clock_cos",
  
  # Home-base displacement
  
  "distance_from_home_miles",
  "home_timezone_difference",
  "absolute_home_timezone_difference",
  "at_home_base",
  "consecutive_games_away_from_base",
  
  # Historical rotation characteristics
  
  names(nba_pregame_rotation)[
    !names(nba_pregame_rotation) %in%
      c("game_id", "team_id")
  ],
  
  # Expected rotation and player workload
  
  integrated_workload_features
)

# ------------------------------------------------------------
# Verify feature availability
# ------------------------------------------------------------

stopifnot(
  all(
    opponent_schedule_features %in%
      names(nba_team_games)
  ),
  
  !anyDuplicated(opponent_schedule_features),
  
  length(opponent_schedule_features) == 118L
)

# ------------------------------------------------------------
# Remove previously integrated opponent scheduling features
# Allows this section to be executed repeatedly
# ------------------------------------------------------------

opponent_feature_names <- paste0(
  "opp_",
  opponent_schedule_features
)

existing_opponent_features <- intersect(
  opponent_feature_names,
  names(nba_team_games)
)

if (length(existing_opponent_features) > 0L) {
  
  nba_team_games <- nba_team_games |>
    select(
      -all_of(existing_opponent_features)
    )
  
  message(
    "Removed ",
    length(existing_opponent_features),
    " previously integrated opponent features."
  )
}

# Record dimensions before integration

team_games_before_opponent_join <- nrow(
  nba_team_games
)

variables_before_opponent_join <- ncol(
  nba_team_games
)

stopifnot(
  team_games_before_opponent_join == 51492L,
  variables_before_opponent_join == 170L
)

# ------------------------------------------------------------
# Construct opponent scheduling lookup
# ------------------------------------------------------------

nba_opponent_schedule <- nba_team_games |>
  select(
    game_id,
    team_id,
    all_of(opponent_schedule_features)
  ) |>
  rename(
    opponent_id = team_id
  ) |>
  rename_with(
    ~ paste0("opp_", .x),
    all_of(opponent_schedule_features)
  )

# Verify opponent lookup uniqueness

stopifnot(
  !anyDuplicated(
    nba_opponent_schedule |>
      select(game_id, opponent_id)
  )
)

# ------------------------------------------------------------
# Integrate opponent scheduling features
# ------------------------------------------------------------

nba_team_games <- nba_team_games |>
  left_join(
    nba_opponent_schedule,
    by = c("game_id", "opponent_id"),
    relationship = "one-to-one"
  )

message("Opponent scheduling lookup integrated.")

# ------------------------------------------------------------
# Validate opponent matching
# Corrected reciprocal matching implementation
# ------------------------------------------------------------

opponent_key_validation <- nba_team_games |>
  select(
    game_id,
    team_id,
    opponent_id
  ) |>
  left_join(
    nba_team_games |>
      select(
        game_id,
        team_id,
        opponent_id
      ) |>
      rename(
        reciprocal_team_id = opponent_id,
        opponent_id = team_id
      ),
    by = c("game_id", "opponent_id"),
    relationship = "one-to-one"
  ) |>
  summarise(
    missing_opponents = sum(
      is.na(reciprocal_team_id)
    ),
    
    self_opponent_errors = sum(
      team_id == opponent_id
    ),
    
    reciprocal_matching_errors = sum(
      team_id != reciprocal_team_id,
      na.rm = TRUE
    )
  )

print(
  opponent_key_validation,
  width = Inf
)

stopifnot(
  all(unlist(opponent_key_validation) == 0)
)

# ------------------------------------------------------------
# Verify feature values against opposing observations
# ------------------------------------------------------------

opponent_row_index <- match(
  paste(
    nba_team_games$game_id,
    nba_team_games$opponent_id,
    sep = "_"
  ),
  
  paste(
    nba_team_games$game_id,
    nba_team_games$team_id,
    sep = "_"
  )
)

stopifnot(
  !anyNA(opponent_row_index)
)

opponent_feature_validation <- map_dfr(
  opponent_schedule_features,
  
  function(feature) {
    
    expected_values <-
      nba_team_games[[feature]][
        opponent_row_index
      ]
    
    actual_values <-
      nba_team_games[[
        paste0("opp_", feature)
      ]]
    
    tibble(
      feature = feature,
      
      missingness_errors = sum(
        is.na(expected_values) !=
          is.na(actual_values)
      ),
      
      value_errors = sum(
        expected_values != actual_values,
        na.rm = TRUE
      )
    )
  }
)

# Inspect any feature-level validation errors

opponent_feature_errors <- 
  opponent_feature_validation |>
  filter(
    missingness_errors > 0 |
      value_errors > 0
  )

print(
  opponent_feature_errors,
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# Summarize opponent feature integration
# ------------------------------------------------------------

opponent_integration_summary <- tibble(
  original_observations =
    team_games_before_opponent_join,
  
  final_observations = nrow(
    nba_team_games
  ),
  
  original_variables =
    variables_before_opponent_join,
  
  opponent_variables_added = length(
    opponent_schedule_features
  ),
  
  final_variables = ncol(
    nba_team_games
  ),
  
  missingness_errors = sum(
    opponent_feature_validation$
      missingness_errors
  ),
  
  value_errors = sum(
    opponent_feature_validation$
      value_errors
  ),
  
  duplicate_team_games = sum(
    duplicated(
      nba_team_games |>
        select(game_id, team_id)
    )
  )
)

print(
  opponent_integration_summary,
  width = Inf
)

# ------------------------------------------------------------
# Final opponent integration validation
# ------------------------------------------------------------

stopifnot(
  all(
    unlist(opponent_key_validation) == 0
  ),
  
  opponent_integration_summary$
    missingness_errors == 0,
  
  opponent_integration_summary$
    value_errors == 0,
  
  opponent_integration_summary$
    duplicate_team_games == 0,
  
  nrow(opponent_feature_errors) == 0L,
  
  nrow(nba_team_games) ==
    team_games_before_opponent_join,
  
  ncol(nba_team_games) ==
    variables_before_opponent_join +
    length(opponent_schedule_features),
  
  nrow(nba_team_games) == 51492L,
  
  ncol(nba_team_games) == 288L
)

# Final dataset dimensions

print(dim(nba_team_games))

message("Opponent scheduling features constructed.")

# ============================================================
# 33. Relative scheduling advantages
# ============================================================

relative_schedule_features <- c(
  
  # Rest and recovery
  
  "days_between_games",
  "hours_between_games",
  "rest_days",
  
  # Schedule congestion
  
  "games_last_3d",
  "games_last_5d",
  "games_last_7d",
  "games_last_14d",
  "games_last_30d",
  "consecutive_playing_days",
  
  # Home and road sequences
  
  "consecutive_road_games",
  "road_games_last_7d",
  "road_games_last_14d",
  
  # Travel distance and direction
  
  "travel_distance_miles",
  "longitude_change",
  "latitude_change",
  
  # Time-zone displacement
  
  "timezone_change_hours",
  "absolute_timezone_change",
  "clock_advance_hours",
  "clock_delay_hours",
  
  # Recovery-adjusted travel
  
  "travel_miles_per_recovery_day",
  "timezone_hours_per_recovery_day",
  "eastward_miles_per_recovery_day",
  "westward_miles_per_recovery_day",
  "clock_advance_per_recovery_day",
  "clock_delay_per_recovery_day",
  
  # Cumulative travel
  
  "travel_miles_last_3d",
  "travel_miles_last_7d",
  "travel_miles_last_14d",
  "travel_miles_last_30d",
  "timezone_hours_last_3d",
  "timezone_hours_last_7d",
  "timezone_hours_last_14d",
  "timezone_hours_last_30d",
  
  # Dynamic fatigue
  
  "travel_fatigue_hl1",
  "travel_fatigue_hl2",
  "travel_fatigue_hl3",
  "game_fatigue_hl1",
  "game_fatigue_hl2",
  "game_fatigue_hl3",
  
  # Circadian adaptation
  
  "circadian_moderate",
  "circadian_absolute_symmetric",
  "circadian_absolute_moderate",
  "circadian_absolute_strong",
  "circadian_advance_burden",
  "circadian_delay_burden",
  
  # Home-base displacement
  
  "distance_from_home_miles",
  "absolute_home_timezone_difference",
  "consecutive_games_away_from_base",
  
  # Historical rotation characteristics
  
  "effective_rotation_size_last_5g",
  "effective_rotation_size_last_10g",
  "minutes_hhi_last_5g",
  "top5_minutes_share_last_5g",
  "bench_minutes_share_last_5g",
  
  # Expected rotation and player workload
  
  integrated_workload_features
)

# Verify feature availability

stopifnot(
  !anyDuplicated(relative_schedule_features),
  
  all(
    relative_schedule_features %in%
      names(nba_team_games)
  ),
  
  all(
    paste0("opp_", relative_schedule_features) %in%
      names(nba_team_games)
  )
)

# ------------------------------------------------------------
# Construct continuous relative scheduling features
# ------------------------------------------------------------

relative_feature_names <- paste0(
  "diff_",
  relative_schedule_features
)

for (feature in relative_schedule_features) {
  
  nba_team_games[[
    paste0("diff_", feature)
  ]] <-
    nba_team_games[[feature]] -
    nba_team_games[[paste0("opp_", feature)]]
}

# ------------------------------------------------------------
# Construct joint scheduling conditions
# ------------------------------------------------------------

nba_team_games <- nba_team_games |>
  mutate(
    
    # Relative rest conditions
    
    rest_advantage = as.integer(
      diff_rest_days > 0
    ),
    
    rest_disadvantage = as.integer(
      diff_rest_days < 0
    ),
    
    equal_rest = as.integer(
      diff_rest_days == 0
    ),
    
    rest_matchup = case_when(
      diff_rest_days > 0 ~ "More rest",
      diff_rest_days < 0 ~ "Less rest",
      diff_rest_days == 0 ~ "Equal rest",
      TRUE ~ NA_character_
    ),
    
    # Joint back-to-back conditions
    
    both_back_to_back = as.integer(
      back_to_back == 1L &
        opp_back_to_back == 1L
    ),
    
    neither_back_to_back = as.integer(
      back_to_back == 0L &
        opp_back_to_back == 0L
    ),
    
    own_only_back_to_back = as.integer(
      back_to_back == 1L &
        opp_back_to_back == 0L
    ),
    
    opponent_only_back_to_back = as.integer(
      back_to_back == 0L &
        opp_back_to_back == 1L
    ),
    
    back_to_back_matchup = case_when(
      is.na(back_to_back) |
        is.na(opp_back_to_back) ~ NA_character_,
      
      both_back_to_back == 1L ~ "Both",
      
      neither_back_to_back == 1L ~ "Neither",
      
      own_only_back_to_back == 1L ~ "Own only",
      
      opponent_only_back_to_back == 1L ~ "Opponent only"
    ),
    
    # Joint congestion
    
    both_three_in_four = as.integer(
      three_in_four == 1L &
        opp_three_in_four == 1L
    ),
    
    both_four_in_six = as.integer(
      four_in_six == 1L &
        opp_four_in_six == 1L
    ),
    
    # Relative travel conditions
    
    greater_travel_distance = as.integer(
      diff_travel_distance_miles > 1e-8
    ),
    
    greater_travel_burden = as.integer(
      diff_travel_miles_per_recovery_day > 1e-8
    ),
    
    greater_circadian_burden = as.integer(
      diff_circadian_absolute_moderate > 1e-8
    ),
    
    greater_player_fatigue = as.integer(
      diff_team_expected_player_fatigue_hl2 > 1e-8
    )
  ) |>
  mutate(
    across(
      c(
        both_back_to_back,
        neither_back_to_back,
        own_only_back_to_back,
        opponent_only_back_to_back
      ),
      ~ if_else(
        is.na(back_to_back) |
          is.na(opp_back_to_back),
        NA_integer_,
        .x
      )
    )
  )

# ------------------------------------------------------------
# Validate reciprocal difference identities
# ------------------------------------------------------------

opponent_row_index <- match(
  paste(
    nba_team_games$game_id,
    nba_team_games$opponent_id,
    sep = "_"
  ),
  
  paste(
    nba_team_games$game_id,
    nba_team_games$team_id,
    sep = "_"
  )
)

stopifnot(!anyNA(opponent_row_index))

relative_feature_validation <- map_dfr(
  relative_feature_names,
  function(feature) {
    
    own_difference <- nba_team_games[[feature]]
    
    opponent_difference <-
      own_difference[opponent_row_index]
    
    tibble(
      feature = feature,
      
      missingness_errors = sum(
        is.na(own_difference) !=
          is.na(opponent_difference)
      ),
      
      antisymmetry_errors = sum(
        abs(
          own_difference +
            opponent_difference
        ) > 1e-8,
        na.rm = TRUE
      ),
      
      infinite_values = sum(
        is.infinite(own_difference)
      )
    )
  }
)

# ------------------------------------------------------------
# Validate categorical matchup conditions
# ------------------------------------------------------------

relative_matchup_validation <- nba_team_games |>
  summarise(
    rest_partition_errors = sum(
      rest_advantage +
        rest_disadvantage +
        equal_rest != 1L,
      na.rm = TRUE
    ),
    
    back_to_back_partition_errors = sum(
      both_back_to_back +
        neither_back_to_back +
        own_only_back_to_back +
        opponent_only_back_to_back != 1L,
      na.rm = TRUE
    ),
    
    reciprocal_rest_errors = sum(
      rest_advantage !=
        rest_disadvantage[opponent_row_index],
      na.rm = TRUE
    ),
    
    reciprocal_b2b_errors = sum(
      own_only_back_to_back !=
        opponent_only_back_to_back[
          opponent_row_index
        ],
      na.rm = TRUE
    ),
    
    duplicate_team_games = sum(
      duplicated(pick(game_id, team_id))
    )
  )

print(
  relative_matchup_validation,
  width = Inf
)

# ------------------------------------------------------------
# Summarize relative scheduling conditions
# ------------------------------------------------------------

rest_matchup_summary <- nba_team_games |>
  count(
    rest_matchup,
    name = "observations"
  ) |>
  mutate(
    proportion = observations / sum(observations)
  )

print(
  rest_matchup_summary,
  n = Inf,
  width = Inf
)

back_to_back_matchup_summary <- nba_team_games |>
  count(
    back_to_back_matchup,
    name = "observations"
  ) |>
  mutate(
    proportion = observations / sum(observations)
  )

print(
  back_to_back_matchup_summary,
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# Summarize selected relative scheduling distributions
# ------------------------------------------------------------

relative_schedule_summary <- nba_team_games |>
  select(
    diff_rest_days,
    diff_hours_between_games,
    diff_travel_distance_miles,
    diff_travel_miles_per_recovery_day,
    diff_travel_fatigue_hl2,
    diff_circadian_absolute_moderate,
    diff_team_expected_player_fatigue_hl2
  ) |>
  pivot_longer(
    everything(),
    names_to = "feature",
    values_to = "difference"
  ) |>
  group_by(feature) |>
  summarise(
    observations = sum(!is.na(difference)),
    
    missing = sum(is.na(difference)),
    
    mean = mean(difference, na.rm = TRUE),
    
    sd = sd(difference, na.rm = TRUE),
    
    mean_absolute_difference = mean(
      abs(difference),
      na.rm = TRUE
    ),
    
    minimum = min(difference, na.rm = TRUE),
    
    maximum = max(difference, na.rm = TRUE),
    
    .groups = "drop"
  )

print(
  relative_schedule_summary,
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# Final relative scheduling validation
# ------------------------------------------------------------

relative_integration_summary <- tibble(
  team_game_records = nrow(nba_team_games),
  
  continuous_differences = length(
    relative_schedule_features
  ),
  
  joint_condition_variables = 15L,
  
  total_variables = ncol(nba_team_games),
  
  missingness_errors = sum(
    relative_feature_validation$
      missingness_errors
  ),
  
  antisymmetry_errors = sum(
    relative_feature_validation$
      antisymmetry_errors
  ),
  
  infinite_values = sum(
    relative_feature_validation$
      infinite_values
  )
)

print(
  relative_integration_summary,
  width = Inf
)

stopifnot(
  all(
    unlist(relative_matchup_validation) == 0
  ),
  
  relative_integration_summary$
    missingness_errors == 0,
  
  relative_integration_summary$
    antisymmetry_errors == 0,
  
  relative_integration_summary$
    infinite_values == 0,
  
  nrow(nba_team_games) == 51492L,
  
  ncol(nba_team_games) ==
    288L + length(relative_schedule_features) + 15L
)

print(dim(nba_team_games))

message("Relative scheduling advantage features constructed.")

# ============================================================
# 34. Team performance feature preparation
# ============================================================

# Inspect available team-box variables

team_box_columns <- colnames(nba_team_box)

team_box_schema <- tibble(
  column_number = seq_along(team_box_columns),
  variable = team_box_columns
)

print(
  team_box_schema,
  n = Inf,
  width = Inf
)

# Retrieve representative team-box observations

team_box_preview <- nba_team_box |>
  head(5L) |>
  collect()

glimpse(team_box_preview)

# Assess team-box coverage by season

team_performance_coverage <- nba_team_games |>
  select(
    season,
    game_id,
    team_id
  ) |>
  left_join(
    nba_team_box |>
      select(game_id, team_id) |>
      collect() |>
      mutate(box_available = TRUE),
    by = c("game_id", "team_id"),
    relationship = "one-to-one"
  ) |>
  mutate(
    box_available = coalesce(
      box_available,
      FALSE
    )
  ) |>
  group_by(season) |>
  summarise(
    expected_team_games = n(),
    
    available_team_boxes = sum(
      box_available
    ),
    
    missing_team_boxes = sum(
      !box_available
    ),
    
    coverage = mean(
      box_available
    ),
    
    .groups = "drop"
  )

print(
  team_performance_coverage,
  n = Inf,
  width = Inf
)

# Overall performance data coverage

team_performance_inventory <- 
  team_performance_coverage |>
  summarise(
    expected_team_games = sum(
      expected_team_games
    ),
    
    available_team_boxes = sum(
      available_team_boxes
    ),
    
    missing_team_boxes = sum(
      missing_team_boxes
    ),
    
    overall_coverage =
      available_team_boxes /
      expected_team_games
  )

print(
  team_performance_inventory,
  width = Inf
)

message("Team performance data inventory completed.")


# ============================================================
# 35. Team performance metrics
# ============================================================

# ------------------------------------------------------------
# Safe division helper
# ------------------------------------------------------------

safe_ratio <- function(numerator, denominator) {
  
  if_else(
    !is.na(denominator) &
      is.finite(denominator) &
      denominator > 0,
    
    numerator / denominator,
    
    NA_real_
  )
}

# ------------------------------------------------------------
# Extract realized team performance statistics
# ------------------------------------------------------------

team_box_performance_columns <- c(
  "team_score",
  "field_goals_made",
  "field_goals_attempted",
  "three_point_field_goals_made",
  "three_point_field_goals_attempted",
  "free_throws_made",
  "free_throws_attempted",
  "offensive_rebounds",
  "defensive_rebounds",
  "total_rebounds",
  "turnovers",
  "assists",
  "steals",
  "blocks",
  "fouls",
  "fast_break_points",
  "points_in_paint",
  "turnover_points"
)

nba_realized_team_performance <- nba_team_box |>
  select(
    game_id,
    team_id,
    all_of(team_box_performance_columns)
  ) |>
  collect() |>
  mutate(
    across(
      all_of(team_box_performance_columns),
      as.numeric
    )
  ) |>
  rename_with(
    ~ paste0("actual_", .x),
    all_of(team_box_performance_columns)
  )

stopifnot(
  !anyDuplicated(
    nba_realized_team_performance |>
      select(game_id, team_id)
  )
)

# ------------------------------------------------------------
# Construct individual team possession estimates
# ------------------------------------------------------------

nba_realized_team_performance <-
  nba_realized_team_performance |>
  mutate(
    estimated_team_possessions =
      actual_field_goals_attempted -
      actual_offensive_rebounds +
      actual_turnovers +
      0.44 * actual_free_throws_attempted,
    
    estimated_team_possessions = if_else(
      estimated_team_possessions > 0,
      estimated_team_possessions,
      NA_real_
    )
  )

# ------------------------------------------------------------
# Construct opponent performance lookup
# ------------------------------------------------------------

nba_opponent_performance <-
  nba_realized_team_performance |>
  select(
    game_id,
    team_id,
    estimated_team_possessions,
    actual_offensive_rebounds,
    actual_defensive_rebounds
  ) |>
  rename(
    opponent_id = team_id,
    
    opponent_estimated_possessions =
      estimated_team_possessions,
    
    opponent_actual_offensive_rebounds =
      actual_offensive_rebounds,
    
    opponent_actual_defensive_rebounds =
      actual_defensive_rebounds
  )

# ------------------------------------------------------------
# Integrate realized performance into team-game dataset
# ------------------------------------------------------------

performance_variables_before <- ncol(nba_team_games)

nba_team_games <- nba_team_games |>
  left_join(
    nba_realized_team_performance,
    by = c("game_id", "team_id"),
    relationship = "one-to-one"
  ) |>
  left_join(
    nba_opponent_performance,
    by = c("game_id", "opponent_id"),
    relationship = "one-to-one"
  )

# ------------------------------------------------------------
# Calculate possession-adjusted performance
# ------------------------------------------------------------

nba_team_games <- nba_team_games |>
  mutate(
    
    # Game duration in regulation-equivalent minutes
    
    actual_game_minutes =
      48 + 5 * pmax(status_period - 4, 0),
    
    # Symmetric game-level possession estimate
    
    estimated_game_possessions =
      (
        estimated_team_possessions +
          opponent_estimated_possessions
      ) / 2,
    
    # Offensive and defensive efficiency
    
    offensive_rating = 100 * safe_ratio(
      points,
      estimated_game_possessions
    ),
    
    defensive_rating = 100 * safe_ratio(
      points_allowed,
      estimated_game_possessions
    ),
    
    net_rating =
      offensive_rating - defensive_rating,
    
    points_per_possession = safe_ratio(
      points,
      estimated_game_possessions
    ),
    
    # Regulation-adjusted pace
    
    pace = 48 * safe_ratio(
      estimated_game_possessions,
      actual_game_minutes
    ),
    
    # Shooting efficiency
    
    effective_field_goal_pct = safe_ratio(
      actual_field_goals_made +
        0.5 * actual_three_point_field_goals_made,
      
      actual_field_goals_attempted
    ),
    
    true_shooting_pct = safe_ratio(
      points,
      
      2 * (
        actual_field_goals_attempted +
          0.44 * actual_free_throws_attempted
      )
    ),
    
    field_goal_efficiency = safe_ratio(
      actual_field_goals_made,
      actual_field_goals_attempted
    ),
    
    three_point_efficiency = safe_ratio(
      actual_three_point_field_goals_made,
      actual_three_point_field_goals_attempted
    ),
    
    free_throw_efficiency = safe_ratio(
      actual_free_throws_made,
      actual_free_throws_attempted
    ),
    
    # Shot selection and free-throw generation
    
    three_point_attempt_rate = safe_ratio(
      actual_three_point_field_goals_attempted,
      actual_field_goals_attempted
    ),
    
    free_throw_attempt_rate = safe_ratio(
      actual_free_throws_attempted,
      actual_field_goals_attempted
    ),
    
    free_throw_rate = safe_ratio(
      actual_free_throws_made,
      actual_field_goals_attempted
    ),
    
    # Turnover efficiency
    
    turnover_rate = safe_ratio(
      actual_turnovers,
      
      actual_field_goals_attempted +
        0.44 * actual_free_throws_attempted +
        actual_turnovers
    ),
    
    # Rebounding efficiency
    
    offensive_rebound_rate = safe_ratio(
      actual_offensive_rebounds,
      
      actual_offensive_rebounds +
        opponent_actual_defensive_rebounds
    ),
    
    defensive_rebound_rate = safe_ratio(
      actual_defensive_rebounds,
      
      actual_defensive_rebounds +
        opponent_actual_offensive_rebounds
    ),
    
    # Ball movement
    
    assist_rate = safe_ratio(
      actual_assists,
      actual_field_goals_made
    ),
    
    assist_turnover_ratio = safe_ratio(
      actual_assists,
      actual_turnovers
    ),
    
    # Possession-adjusted defensive activity
    
    steals_per_100_possessions = 100 * safe_ratio(
      actual_steals,
      estimated_game_possessions
    ),
    
    blocks_per_100_possessions = 100 * safe_ratio(
      actual_blocks,
      estimated_game_possessions
    ),
    
    fouls_per_100_possessions = 100 * safe_ratio(
      actual_fouls,
      estimated_game_possessions
    ),
    
    # Scoring composition
    
    fast_break_point_share = safe_ratio(
      actual_fast_break_points,
      points
    ),
    
    paint_point_share = safe_ratio(
      actual_points_in_paint,
      points
    ),
    
    turnover_point_share = safe_ratio(
      actual_turnover_points,
      points
    ),
    
    three_point_scoring_share = safe_ratio(
      3 * actual_three_point_field_goals_made,
      points
    ),
    
    free_throw_scoring_share = safe_ratio(
      actual_free_throws_made,
      points
    )
  )

# ------------------------------------------------------------
# Identify all newly integrated performance variables
# ------------------------------------------------------------

realized_performance_features <- names(nba_team_games)[
  seq.int(
    performance_variables_before + 1L,
    ncol(nba_team_games)
  )
]

# ------------------------------------------------------------
# Performance outcome inventory
# ------------------------------------------------------------

primary_performance_outcomes <- c(
  "points",
  "points_allowed",
  "point_margin",
  "win",
  "estimated_game_possessions",
  "offensive_rating",
  "defensive_rating",
  "net_rating",
  "pace",
  "effective_field_goal_pct",
  "true_shooting_pct",
  "turnover_rate",
  "offensive_rebound_rate",
  "defensive_rebound_rate",
  "free_throw_rate",
  "free_throw_attempt_rate",
  "three_point_attempt_rate",
  "assist_rate"
)

team_performance_summary <- nba_team_games |>
  select(
    all_of(primary_performance_outcomes)
  ) |>
  pivot_longer(
    everything(),
    names_to = "metric",
    values_to = "value"
  ) |>
  group_by(metric) |>
  summarise(
    observations = sum(!is.na(value)),
    
    missing = sum(is.na(value)),
    
    coverage = mean(!is.na(value)),
    
    mean = mean(value, na.rm = TRUE),
    
    sd = sd(value, na.rm = TRUE),
    
    median = median(value, na.rm = TRUE),
    
    minimum = min(value, na.rm = TRUE),
    
    maximum = max(value, na.rm = TRUE),
    
    .groups = "drop"
  )

print(
  team_performance_summary,
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# Validate reciprocal performance identities
# ------------------------------------------------------------

opponent_row_index <- match(
  paste(
    nba_team_games$game_id,
    nba_team_games$opponent_id,
    sep = "_"
  ),
  
  paste(
    nba_team_games$game_id,
    nba_team_games$team_id,
    sep = "_"
  )
)

stopifnot(!anyNA(opponent_row_index))

team_performance_validation <- nba_team_games |>
  summarise(
    
    duplicate_team_games = sum(
      duplicated(pick(game_id, team_id))
    ),
    
    score_disagreements = sum(
      points != actual_team_score,
      na.rm = TRUE
    ),
    
    possession_symmetry_errors = sum(
      abs(
        estimated_game_possessions -
          estimated_game_possessions[
            opponent_row_index
          ]
      ) > 1e-8,
      na.rm = TRUE
    ),
    
    rating_reciprocity_errors = sum(
      abs(
        offensive_rating -
          defensive_rating[opponent_row_index]
      ) > 1e-8,
      na.rm = TRUE
    ),
    
    net_rating_antisymmetry_errors = sum(
      abs(
        net_rating +
          net_rating[opponent_row_index]
      ) > 1e-8,
      na.rm = TRUE
    ),
    
    pace_symmetry_errors = sum(
      abs(
        pace - pace[opponent_row_index]
      ) > 1e-8,
      na.rm = TRUE
    ),
    
    nonpositive_game_possessions = sum(
      estimated_game_possessions <= 0,
      na.rm = TRUE
    ),
    
    negative_offensive_ratings = sum(
      offensive_rating < 0,
      na.rm = TRUE
    ),
    
    negative_defensive_ratings = sum(
      defensive_rating < 0,
      na.rm = TRUE
    )
  )

print(
  team_performance_validation,
  width = Inf
)

# ------------------------------------------------------------
# Audit percentage and efficiency anomalies
# Do not modify original observations
# ------------------------------------------------------------

bounded_performance_metrics <- c(
  "field_goal_efficiency",
  "three_point_efficiency",
  "free_throw_efficiency",
  "three_point_attempt_rate",
  "turnover_rate",
  "offensive_rebound_rate",
  "defensive_rebound_rate",
  "assist_rate",
  "fast_break_point_share",
  "paint_point_share",
  "turnover_point_share",
  "three_point_scoring_share",
  "free_throw_scoring_share"
)

performance_range_audit <- map_dfr(
  bounded_performance_metrics,
  
  function(metric) {
    
    values <- nba_team_games[[metric]]
    
    tibble(
      metric = metric,
      
      below_zero = sum(
        values < 0,
        na.rm = TRUE
      ),
      
      above_one = sum(
        values > 1 + 1e-8,
        na.rm = TRUE
      ),
      
      infinite = sum(
        is.infinite(values)
      )
    )
  }
)

print(
  performance_range_audit,
  n = Inf,
  width = Inf
)

# Save anomalous observations separately

performance_range_anomalies <- nba_team_games |>
  select(
    game_id,
    team_id,
    season,
    game_date,
    all_of(bounded_performance_metrics)
  ) |>
  pivot_longer(
    all_of(bounded_performance_metrics),
    names_to = "metric",
    values_to = "value"
  ) |>
  filter(
    value < 0 |
      value > 1 + 1e-8 |
      is.infinite(value)
  )

# ------------------------------------------------------------
# Save performance audit reports
# ------------------------------------------------------------

team_performance_audit_dir <- file.path(
  "results",
  "validation",
  "nba",
  "team_performance"
)

dir.create(
  team_performance_audit_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

write_csv(
  team_performance_summary,
  file.path(
    team_performance_audit_dir,
    "performance_summary.csv"
  )
)

write_csv(
  team_performance_validation,
  file.path(
    team_performance_audit_dir,
    "performance_validation.csv"
  )
)

write_csv(
  performance_range_audit,
  file.path(
    team_performance_audit_dir,
    "performance_range_audit.csv"
  )
)

write_csv(
  performance_range_anomalies,
  file.path(
    team_performance_audit_dir,
    "performance_range_anomalies.csv"
  )
)

# ------------------------------------------------------------
# Final structural validation
# ------------------------------------------------------------

team_performance_integration_summary <- tibble(
  team_game_records = nrow(nba_team_games),
  
  previous_variables = performance_variables_before,
  
  performance_variables_added = length(
    realized_performance_features
  ),
  
  total_variables = ncol(nba_team_games),
  
  missing_offensive_rating = sum(
    is.na(nba_team_games$offensive_rating)
  ),
  
  missing_defensive_rating = sum(
    is.na(nba_team_games$defensive_rating)
  ),
  
  missing_pace = sum(
    is.na(nba_team_games$pace)
  )
)

print(
  team_performance_integration_summary,
  width = Inf
)

stopifnot(
  nrow(nba_team_games) == 51492L,
  
  performance_variables_before == 371L,
  
  team_performance_validation$
    duplicate_team_games == 0,
  
  team_performance_validation$
    possession_symmetry_errors == 0,
  
  team_performance_validation$
    rating_reciprocity_errors == 0,
  
  team_performance_validation$
    net_rating_antisymmetry_errors == 0,
  
  team_performance_validation$
    pace_symmetry_errors == 0,
  
  team_performance_validation$
    nonpositive_game_possessions == 0,
  
  all(performance_range_audit$infinite == 0)
)

print(dim(nba_team_games))

message("Team performance metrics constructed.")


# ============================================================
# 36. Historical team performance baselines
# ============================================================

# ------------------------------------------------------------
# Select historical performance metrics
# ------------------------------------------------------------

historical_performance_metrics <- c(
  
  # Overall production
  
  "points",
  "points_allowed",
  "point_margin",
  "win",
  
  # Possession-adjusted performance
  
  "offensive_rating",
  "defensive_rating",
  "net_rating",
  "pace",
  
  # Shooting efficiency
  
  "effective_field_goal_pct",
  "true_shooting_pct",
  "three_point_efficiency",
  "free_throw_efficiency",
  
  # Four Factors and related metrics
  
  "turnover_rate",
  "offensive_rebound_rate",
  "defensive_rebound_rate",
  "free_throw_rate",
  "free_throw_attempt_rate",
  
  # Playing style
  
  "three_point_attempt_rate",
  "assist_rate",
  "steals_per_100_possessions",
  "blocks_per_100_possessions",
  "fouls_per_100_possessions"
)

stopifnot(
  all(
    historical_performance_metrics %in%
      names(nba_team_games)
  ),
  
  !anyDuplicated(historical_performance_metrics)
)

# ------------------------------------------------------------
# Historical expanding mean helper
# Excludes current observation
# ------------------------------------------------------------

calculate_prior_expanding_mean <- function(
    values,
    minimum_observations = 3L
) {
  
  valid <- !is.na(values) & is.finite(values)
  
  cumulative_sum <- cumsum(
    ifelse(valid, values, 0)
  )
  
  cumulative_count <- cumsum(valid)
  
  prior_sum <- lag(
    cumulative_sum,
    default = 0
  )
  
  prior_count <- lag(
    cumulative_count,
    default = 0L
  )
  
  if_else(
    prior_count >= minimum_observations,
    prior_sum / prior_count,
    NA_real_
  )
}

# ------------------------------------------------------------
# Construct historical performance source
# ------------------------------------------------------------

historical_replay_game_id <- "271219001"

nba_performance_history <- nba_team_games |>
  select(
    season,
    team_id,
    game_id,
    game_date_time,
    all_of(historical_performance_metrics)
  ) |>
  arrange(
    season,
    team_id,
    game_date_time,
    game_id
  ) |>
  mutate(
    across(
      all_of(historical_performance_metrics),
      ~ if_else(
        as.character(game_id) ==
          historical_replay_game_id,
        
        NA_real_,
        
        as.numeric(.x)
      )
    )
  )

# Document historical replay exclusion separately

historical_performance_exclusions <- nba_team_games |>
  filter(
    as.character(game_id) ==
      historical_replay_game_id
  ) |>
  select(
    game_id,
    team_id,
    season,
    game_date,
    game_date_time,
    points,
    points_allowed,
    win
  ) |>
  mutate(
    exclusion_reason = paste(
      "Final outcome unavailable at original game date;",
      "historical performance update excluded."
    )
  )

print(
  historical_performance_exclusions,
  width = Inf
)

stopifnot(
  nrow(historical_performance_exclusions) == 2L
)

# ------------------------------------------------------------
# Validate strict historical ordering
# ------------------------------------------------------------

performance_timeline_validation <-
  nba_performance_history |>
  group_by(
    season,
    team_id
  ) |>
  summarise(
    chronology_errors = sum(
      game_date_time <= lag(game_date_time),
      na.rm = TRUE
    ),
    
    .groups = "drop"
  )

stopifnot(
  sum(
    performance_timeline_validation$
      chronology_errors
  ) == 0
)

# ------------------------------------------------------------
# Compute historical team performance
# ------------------------------------------------------------

nba_historical_performance <-
  nba_performance_history |>
  group_by(
    season,
    team_id
  ) |>
  mutate(
    
    # Number of prior games with eligible final results
    
    prior_performance_games = lag(
      cumsum(!is.na(win)),
      default = 0L
    ),
    
    # Last five games
    
    across(
      all_of(historical_performance_metrics),
      ~ calculate_prior_rolling_mean(
        .x,
        window_games = 5L,
        minimum_observations = 3L
      ),
      .names = "prior_{.col}_last_5g"
    ),
    
    # Last ten games
    
    across(
      all_of(historical_performance_metrics),
      ~ calculate_prior_rolling_mean(
        .x,
        window_games = 10L,
        minimum_observations = 5L
      ),
      .names = "prior_{.col}_last_10g"
    ),
    
    # Season-to-date performance
    
    across(
      all_of(historical_performance_metrics),
      ~ calculate_prior_expanding_mean(
        .x,
        minimum_observations = 3L
      ),
      .names = "prior_{.col}_season"
    )
  ) |>
  ungroup() |>
  select(
    game_id,
    team_id,
    starts_with("prior_")
  )

historical_performance_features <- setdiff(
  names(nba_historical_performance),
  c("game_id", "team_id")
)

# ------------------------------------------------------------
# Integrate historical performance features
# ------------------------------------------------------------

historical_variables_before <- ncol(
  nba_team_games
)

nba_team_games <- nba_team_games |>
  left_join(
    nba_historical_performance,
    by = c("game_id", "team_id"),
    relationship = "one-to-one"
  )

# ------------------------------------------------------------
# Validate historical performance features
# ------------------------------------------------------------

historical_performance_validation <- 
  nba_team_games |>
  summarise(
    
    duplicate_team_games = sum(
      duplicated(pick(game_id, team_id))
    ),
    
    invalid_prior_game_counts = sum(
      prior_performance_games < 0
    ),
    
    opening_prior_game_count_errors = sum(
      prior_performance_games != 0 &
        is.na(previous_game_id),
      na.rm = TRUE
    ),
    
    invalid_season_win_rates = sum(
      prior_win_season < 0 |
        prior_win_season > 1,
      na.rm = TRUE
    ),
    
    invalid_5g_win_rates = sum(
      prior_win_last_5g < 0 |
        prior_win_last_5g > 1,
      na.rm = TRUE
    ),
    
    invalid_10g_win_rates = sum(
      prior_win_last_10g < 0 |
        prior_win_last_10g > 1,
      na.rm = TRUE
    ),
    
    historical_margin_identity_errors = sum(
      abs(
        prior_points_season -
          prior_points_allowed_season -
          prior_point_margin_season
      ) > 1e-8,
      na.rm = TRUE
    )
  )

print(
  historical_performance_validation,
  width = Inf
)

# ------------------------------------------------------------
# Validate opening-game missingness
# ------------------------------------------------------------

historical_mean_features <- setdiff(
  historical_performance_features,
  "prior_performance_games"
)

historical_opening_validation <- nba_team_games |>
  filter(
    is.na(previous_game_id)
  ) |>
  summarise(
    across(
      all_of(historical_mean_features),
      ~ sum(!is.na(.x))
    )
  )

opening_performance_errors <- sum(
  unlist(historical_opening_validation)
)

# ------------------------------------------------------------
# Check historical replay exclusion
# ------------------------------------------------------------

replay_history_validation <- 
  nba_performance_history |>
  filter(
    as.character(game_id) ==
      historical_replay_game_id
  ) |>
  summarise(
    across(
      all_of(historical_performance_metrics),
      ~ sum(!is.na(.x))
    )
  )

replay_performance_errors <- sum(
  unlist(replay_history_validation)
)

# ------------------------------------------------------------
# Historical feature coverage
# ------------------------------------------------------------

historical_performance_coverage <- nba_team_games |>
  select(
    all_of(historical_performance_features)
  ) |>
  pivot_longer(
    everything(),
    names_to = "feature",
    values_to = "value"
  ) |>
  group_by(feature) |>
  summarise(
    observations = sum(!is.na(value)),
    
    missing = sum(is.na(value)),
    
    coverage = mean(!is.na(value)),
    
    mean = mean(value, na.rm = TRUE),
    
    sd = sd(value, na.rm = TRUE),
    
    infinite_values = sum(is.infinite(value)),
    
    .groups = "drop"
  )

# Inspect selected historical baselines

print(
  historical_performance_coverage |>
    filter(
      feature %in% c(
        "prior_performance_games",
        "prior_points_last_5g",
        "prior_points_last_10g",
        "prior_points_season",
        "prior_points_allowed_season",
        "prior_offensive_rating_season",
        "prior_defensive_rating_season",
        "prior_net_rating_season",
        "prior_win_season"
      )
    ),
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# Final historical integration summary
# ------------------------------------------------------------

historical_performance_integration_summary <- tibble(
  
  team_game_records = nrow(nba_team_games),
  
  previous_variables = historical_variables_before,
  
  historical_metrics = length(
    historical_performance_metrics
  ),
  
  historical_features_added = length(
    historical_performance_features
  ),
  
  total_variables = ncol(nba_team_games),
  
  chronology_errors = sum(
    performance_timeline_validation$
      chronology_errors
  ),
  
  opening_performance_errors =
    opening_performance_errors,
  
  replay_performance_errors =
    replay_performance_errors,
  
  infinite_values = sum(
    historical_performance_coverage$
      infinite_values
  )
)

print(
  historical_performance_integration_summary,
  width = Inf
)

stopifnot(
  all(
    unlist(historical_performance_validation) == 0
  ),
  
  opening_performance_errors == 0,
  
  replay_performance_errors == 0,
  
  all(
    historical_performance_coverage$
      infinite_values == 0
  ),
  
  nrow(nba_team_games) == 51492L,
  
  historical_variables_before == 421L,
  
  length(historical_performance_features) == 67L,
  
  ncol(nba_team_games) == 488L
)

# ------------------------------------------------------------
# Save historical performance audits
# ------------------------------------------------------------

historical_performance_audit_dir <- file.path(
  "results",
  "validation",
  "nba",
  "historical_performance"
)

dir.create(
  historical_performance_audit_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

historical_performance_reports <- list(
  historical_performance_exclusions =
    historical_performance_exclusions,
  
  performance_timeline_validation =
    performance_timeline_validation,
  
  historical_performance_validation =
    historical_performance_validation,
  
  historical_performance_coverage =
    historical_performance_coverage,
  
  historical_performance_integration_summary =
    historical_performance_integration_summary
)

iwalk(
  historical_performance_reports,
  function(report, report_name) {
    
    write_csv(
      report,
      file.path(
        historical_performance_audit_dir,
        paste0(report_name, ".csv")
      )
    )
  }
)

print(dim(nba_team_games))

message("Historical team performance baselines constructed.")

# ============================================================
# 37. Opponent historical performance baselines
# ============================================================

# ------------------------------------------------------------
# Identify historical performance features
# ------------------------------------------------------------

stopifnot(
  length(historical_performance_features) == 67L,
  
  all(
    historical_performance_features %in%
      names(nba_team_games)
  )
)

# Select relative team-quality measures

relative_quality_metrics <- c(
  "points",
  "points_allowed",
  "point_margin",
  "win",
  "offensive_rating",
  "defensive_rating",
  "net_rating"
)

relative_quality_features <- unlist(
  lapply(
    c("last_5g", "last_10g", "season"),
    function(window) {
      paste0(
        "prior_",
        relative_quality_metrics,
        "_",
        window
      )
    }
  ),
  use.names = FALSE
)

stopifnot(
  all(
    relative_quality_features %in%
      historical_performance_features
  )
)

# ------------------------------------------------------------
# Remove previously integrated features if rerunning
# ------------------------------------------------------------

opponent_historical_feature_names <- paste0(
  "opp_",
  historical_performance_features
)

relative_quality_feature_names <- paste0(
  "diff_",
  relative_quality_features
)

nba_team_games <- nba_team_games |>
  select(
    -any_of(
      c(
        opponent_historical_feature_names,
        relative_quality_feature_names
      )
    )
  )

historical_opponent_variables_before <- ncol(
  nba_team_games
)

stopifnot(
  historical_opponent_variables_before == 488L
)

# ------------------------------------------------------------
# Construct opponent historical lookup
# ------------------------------------------------------------

nba_opponent_historical_performance <-
  nba_team_games |>
  select(
    game_id,
    team_id,
    all_of(historical_performance_features)
  ) |>
  rename(
    opponent_id = team_id
  ) |>
  rename_with(
    ~ paste0("opp_", .x),
    all_of(historical_performance_features)
  )

# ------------------------------------------------------------
# Integrate opponent historical performance
# ------------------------------------------------------------

nba_team_games <- nba_team_games |>
  left_join(
    nba_opponent_historical_performance,
    by = c("game_id", "opponent_id"),
    relationship = "one-to-one"
  )

# ------------------------------------------------------------
# Construct relative historical team quality
# ------------------------------------------------------------

for (feature in relative_quality_features) {
  
  nba_team_games[[
    paste0("diff_", feature)
  ]] <-
    nba_team_games[[feature]] -
    nba_team_games[[paste0("opp_", feature)]]
}

# ------------------------------------------------------------
# Identify reciprocal opponent observations
# ------------------------------------------------------------

opponent_row_index <- match(
  paste(
    nba_team_games$game_id,
    nba_team_games$opponent_id,
    sep = "_"
  ),
  
  paste(
    nba_team_games$game_id,
    nba_team_games$team_id,
    sep = "_"
  )
)

stopifnot(
  !anyNA(opponent_row_index)
)

# ------------------------------------------------------------
# Validate opponent historical features
# ------------------------------------------------------------

opponent_historical_validation <- map_dfr(
  historical_performance_features,
  
  function(feature) {
    
    expected_values <-
      nba_team_games[[feature]][
        opponent_row_index
      ]
    
    actual_values <-
      nba_team_games[[
        paste0("opp_", feature)
      ]]
    
    tibble(
      feature = feature,
      
      missingness_errors = sum(
        is.na(expected_values) !=
          is.na(actual_values)
      ),
      
      value_errors = sum(
        abs(expected_values - actual_values) > 1e-8,
        na.rm = TRUE
      ),
      
      infinite_values = sum(
        is.infinite(actual_values)
      )
    )
  }
)

# ------------------------------------------------------------
# Validate relative team-quality features
# ------------------------------------------------------------

relative_quality_validation <- map_dfr(
  relative_quality_feature_names,
  
  function(feature) {
    
    values <- nba_team_games[[feature]]
    
    opposing_values <- values[
      opponent_row_index
    ]
    
    tibble(
      feature = feature,
      
      missingness_errors = sum(
        is.na(values) !=
          is.na(opposing_values)
      ),
      
      antisymmetry_errors = sum(
        abs(values + opposing_values) > 1e-8,
        na.rm = TRUE
      ),
      
      infinite_values = sum(
        is.infinite(values)
      )
    )
  }
)

# ------------------------------------------------------------
# Summarize selected team-quality features
# ------------------------------------------------------------

historical_quality_summary <- nba_team_games |>
  select(
    prior_points_season,
    opp_prior_points_season,
    prior_offensive_rating_season,
    opp_prior_defensive_rating_season,
    diff_prior_point_margin_season,
    diff_prior_net_rating_season,
    diff_prior_win_season
  ) |>
  pivot_longer(
    everything(),
    names_to = "feature",
    values_to = "value"
  ) |>
  group_by(feature) |>
  summarise(
    observations = sum(!is.na(value)),
    
    missing = sum(is.na(value)),
    
    coverage = mean(!is.na(value)),
    
    mean = mean(value, na.rm = TRUE),
    
    sd = sd(value, na.rm = TRUE),
    
    minimum = min(value, na.rm = TRUE),
    
    maximum = max(value, na.rm = TRUE),
    
    .groups = "drop"
  )

print(
  historical_quality_summary,
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# Final integration summary
# ------------------------------------------------------------

opponent_historical_integration_summary <- tibble(
  
  team_game_records = nrow(nba_team_games),
  
  previous_variables =
    historical_opponent_variables_before,
  
  opponent_historical_variables = length(
    opponent_historical_feature_names
  ),
  
  relative_quality_variables = length(
    relative_quality_feature_names
  ),
  
  total_variables = ncol(nba_team_games),
  
  opponent_missingness_errors = sum(
    opponent_historical_validation$
      missingness_errors
  ),
  
  opponent_value_errors = sum(
    opponent_historical_validation$
      value_errors
  ),
  
  relative_missingness_errors = sum(
    relative_quality_validation$
      missingness_errors
  ),
  
  relative_antisymmetry_errors = sum(
    relative_quality_validation$
      antisymmetry_errors
  ),
  
  infinite_values = sum(
    opponent_historical_validation$
      infinite_values,
    relative_quality_validation$
      infinite_values
  ),
  
  duplicate_team_games = sum(
    duplicated(
      nba_team_games |>
        select(game_id, team_id)
    )
  )
)

print(
  opponent_historical_integration_summary,
  width = Inf
)

# ------------------------------------------------------------
# Final validation
# ------------------------------------------------------------

stopifnot(
  opponent_historical_integration_summary$
    opponent_missingness_errors == 0,
  
  opponent_historical_integration_summary$
    opponent_value_errors == 0,
  
  opponent_historical_integration_summary$
    relative_missingness_errors == 0,
  
  opponent_historical_integration_summary$
    relative_antisymmetry_errors == 0,
  
  opponent_historical_integration_summary$
    infinite_values == 0,
  
  opponent_historical_integration_summary$
    duplicate_team_games == 0,
  
  length(opponent_historical_feature_names) == 67L,
  
  length(relative_quality_feature_names) == 21L,
  
  nrow(nba_team_games) == 51492L,
  
  ncol(nba_team_games) == 576L
)

# ------------------------------------------------------------
# Save historical opponent performance audits
# ------------------------------------------------------------

opponent_historical_reports <- list(
  opponent_historical_validation =
    opponent_historical_validation,
  
  relative_quality_validation =
    relative_quality_validation,
  
  historical_quality_summary =
    historical_quality_summary,
  
  opponent_historical_integration_summary =
    opponent_historical_integration_summary
)

iwalk(
  opponent_historical_reports,
  function(report, report_name) {
    
    write_csv(
      report,
      file.path(
        historical_performance_audit_dir,
        paste0(report_name, ".csv")
      )
    )
  }
)

print(dim(nba_team_games))

message(
  "Opponent historical performance baselines constructed."
)



# ============================================================
# 38. Feature dictionary and predictor classification
# ============================================================

# ------------------------------------------------------------
# Define foundational variable groups
# ------------------------------------------------------------

identifier_features <- c(
  "game_id",
  "team_id",
  "opponent_id",
  "team_name",
  "opponent_name",
  "previous_game_id",
  "venue_id",
  "physical_venue_id",
  "previous_venue_id",
  "home_base_venue_id"
)

metadata_features <- c(
  "game_date",
  "game_date_time",
  "previous_game_date",
  "previous_game_date_time",
  "venue_full_name",
  "canonical_venue_name",
  "venue_address_city",
  "venue_address_state",
  "country",
  "timezone",
  "previous_timezone",
  "home_base_timezone"
)

context_features <- c(
  "season",
  "season_type",
  "is_home",
  "neutral_site"
)

target_features <- c(
  "points",
  "points_allowed",
  "point_margin",
  "win"
)

postgame_features <- unique(
  c(
    "status_period",
    realized_performance_features
  )
)

joint_schedule_features <- c(
  "rest_advantage",
  "rest_disadvantage",
  "equal_rest",
  "rest_matchup",
  "both_back_to_back",
  "neither_back_to_back",
  "own_only_back_to_back",
  "opponent_only_back_to_back",
  "back_to_back_matchup",
  "both_three_in_four",
  "both_four_in_six",
  "greater_travel_distance",
  "greater_travel_burden",
  "greater_circadian_burden",
  "greater_player_fatigue"
)

historical_rotation_features <- setdiff(
  names(nba_pregame_rotation),
  c("game_id", "team_id")
)

# ------------------------------------------------------------
# Construct feature dictionary
# ------------------------------------------------------------

feature_dictionary <- tibble(
  feature = names(nba_team_games),
  
  column_number = seq_along(
    names(nba_team_games)
  ),
  
  data_type = map_chr(
    nba_team_games,
    ~ paste(class(.x), collapse = ", ")
  )
) |>
  mutate(
    
    feature_family = case_when(
      
      feature %in% identifier_features ~
        "Identifier",
      
      feature %in% metadata_features ~
        "Metadata",
      
      feature %in% context_features ~
        "Game context",
      
      feature %in% target_features ~
        "Primary outcome",
      
      feature %in% postgame_features ~
        "Realized performance",
      
      feature %in% historical_performance_features ~
        "Historical performance",
      
      feature %in% opponent_historical_feature_names ~
        "Opponent historical performance",
      
      feature %in% relative_quality_feature_names ~
        "Relative historical quality",
      
      feature %in% opponent_feature_names ~
        "Opponent scheduling",
      
      feature %in% relative_feature_names ~
        "Relative scheduling",
      
      feature %in% joint_schedule_features ~
        "Joint scheduling conditions",
      
      feature %in% integrated_workload_features ~
        "Expected player workload",
      
      feature %in% historical_rotation_features ~
        "Historical rotation",
      
      feature == "game_location" |
        feature == "previous_game_location" |
        feature == "location_transition" |
        str_detect(
          feature,
          "^(location_streak|consecutive_(home|road|neutral)|home_games_last|road_games_last)"
        ) ~
        "Home and road sequences",
      
      str_detect(
        feature,
        "^(home_base_|distance_from_home|home_timezone|absolute_home_timezone|at_home_base|consecutive_games_away)"
      ) ~
        "Home-base displacement",
      
      str_detect(
        feature,
        "^(circadian_|adjusted_body_clock)"
      ) ~
        "Dynamic circadian adaptation",
      
      str_detect(
        feature,
        "^(travel_fatigue_|game_fatigue_)"
      ) ~
        "Dynamic scheduling fatigue",
      
      str_detect(
        feature,
        "^(travel_miles_last_|timezone_hours_last_)"
      ) ~
        "Cumulative travel exposure",
      
      str_detect(
        feature,
        "_per_recovery_day$"
      ) ~
        "Recovery-adjusted travel",
      
      str_detect(
        feature,
        "^(local_tipoff|previous_zone_tipoff|early_tipoff|afternoon_tipoff|evening_tipoff|local_time_|body_clock_)"
      ) ~
        "Tipoff and body-clock timing",
      
      str_detect(
        feature,
        "^(timezone_|absolute_timezone_|clock_advance|clock_delay|utc_offset|previous_zone_utc_offset)"
      ) ~
        "Time-zone displacement",
      
      str_detect(
        feature,
        "^(latitude|longitude|previous_latitude|previous_longitude|travel_distance|travel_bearing|venue_change|eastward|westward|northward|southward)"
      ) ~
        "Travel and geography",
      
      str_detect(
        feature,
        "^(games_last_|three_in_four|four_in_five|four_in_six|five_in_seven|consecutive_playing_days)"
      ) ~
        "Schedule congestion",
      
      feature %in% c(
        "days_between_games",
        "hours_between_games",
        "rest_days",
        "back_to_back",
        "recovery_interval_days"
      ) ~
        "Rest and recovery",
      
      TRUE ~ "Unclassified"
    ),
    
    analytical_role = case_when(
      
      feature_family == "Identifier" ~
        "identifier",
      
      feature_family == "Metadata" ~
        "metadata",
      
      feature_family == "Primary outcome" ~
        "outcome",
      
      feature_family == "Realized performance" ~
        "postgame",
      
      feature_family == "Unclassified" ~
        "requires_review",
      
      TRUE ~ "candidate_predictor"
    ),
    
    pregame_eligible =
      analytical_role == "candidate_predictor"
  )

# ------------------------------------------------------------
# Calculate feature-level coverage and data characteristics
# ------------------------------------------------------------

feature_statistics <- map_dfr(
  names(nba_team_games),
  
  function(feature_name) {
    
    values <- nba_team_games[[feature_name]]
    
    tibble(
      feature = feature_name,
      
      observations = length(values),
      
      nonmissing = sum(!is.na(values)),
      
      missing = sum(is.na(values)),
      
      coverage = mean(!is.na(values)),
      
      unique_nonmissing_values = n_distinct(
        values,
        na.rm = TRUE
      ),
      
      infinite_values = if (
        is.numeric(values)
      ) {
        sum(is.infinite(values))
      } else {
        0L
      }
    )
  }
)

feature_dictionary <- feature_dictionary |>
  left_join(
    feature_statistics,
    by = "feature",
    relationship = "one-to-one"
  )

# ------------------------------------------------------------
# Generate construction descriptions
# ------------------------------------------------------------

feature_dictionary <- feature_dictionary |>
  mutate(
    description = case_when(
      
      feature == "rest_days" ~
        "Calendar days between games minus one.",
      
      feature == "hours_between_games" ~
        "Elapsed hours between consecutive team tipoffs.",
      
      feature == "back_to_back" ~
        "Indicator of games on consecutive calendar dates.",
      
      feature == "travel_distance_miles" ~
        "Great-circle displacement between consecutive venues in miles.",
      
      feature == "travel_miles_per_recovery_day" ~
        "Venue displacement divided by elapsed recovery days.",
      
      feature == "distance_from_home_miles" ~
        "Distance between current venue and estimated historical home base.",
      
      feature == "expected_rotation_players" ~
        "Number of players with positive historically estimated minutes.",
      
      feature == "expected_rotation_hhi" ~
        "Concentration of estimated pregame player-minute weights.",
      
      feature == "expected_effective_rotation_size" ~
        "Inverse Herfindahl index of expected player-minute weights.",
      
      feature == "prior_performance_games" ~
        "Number of preceding eligible games with known outcomes.",
      
      feature == "point_margin" ~
        "Realized points scored minus points allowed.",
      
      feature == "offensive_rating" ~
        "Realized points scored per 100 estimated game possessions.",
      
      feature == "defensive_rating" ~
        "Realized points allowed per 100 estimated game possessions.",
      
      feature == "net_rating" ~
        "Realized offensive rating minus defensive rating.",
      
      feature == "pace" ~
        "Estimated game possessions normalized to 48 minutes.",
      
      str_starts(feature, "diff_") ~
        paste(
          "Focal team minus opponent:",
          str_remove(feature, "^diff_")
        ),
      
      str_starts(feature, "opp_") ~
        paste(
          "Opponent value of:",
          str_remove(feature, "^opp_")
        ),
      
      feature_family == "Historical performance" &
        str_ends(feature, "_last_5g") ~
        paste(
          "Historical mean over preceding five games:",
          str_remove_all(
            feature,
            "^prior_|_last_5g$"
          )
        ),
      
      feature_family == "Historical performance" &
        str_ends(feature, "_last_10g") ~
        paste(
          "Historical mean over preceding ten games:",
          str_remove_all(
            feature,
            "^prior_|_last_10g$"
          )
        ),
      
      feature_family == "Historical performance" &
        str_ends(feature, "_season") ~
        paste(
          "Historical season-to-date mean excluding current game:",
          str_remove_all(
            feature,
            "^prior_|_season$"
          )
        ),
      
      str_starts(feature, "team_expected_player_") ~
        paste(
          "Pregame expected-minute-weighted player workload:",
          str_remove(
            feature,
            "^team_expected_player_"
          )
        ),
      
      feature_family == "Dynamic scheduling fatigue" ~
        "Exponentially decaying historical scheduling burden.",
      
      feature_family == "Dynamic circadian adaptation" ~
        "Estimated residual time-zone displacement or adjusted body-clock measure.",
      
      feature_family == "Realized performance" ~
        "Current-game realized statistic; excluded from pregame predictors.",
      
      feature_family == "Unclassified" ~
        "Requires explicit classification.",
      
      TRUE ~ str_replace_all(
        feature,
        "_",
        " "
      )
    )
  )

# ------------------------------------------------------------
# Inspect classification completeness
# ------------------------------------------------------------

unclassified_features <- feature_dictionary |>
  filter(
    feature_family == "Unclassified"
  )

print(
  unclassified_features |>
    select(
      feature,
      data_type,
      coverage
    ),
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# Summarize analytical roles
# ------------------------------------------------------------

feature_role_summary <- feature_dictionary |>
  count(
    analytical_role,
    name = "variables"
  )

print(
  feature_role_summary,
  n = Inf,
  width = Inf
)

feature_family_summary <- feature_dictionary |>
  group_by(
    feature_family,
    pregame_eligible
  ) |>
  summarise(
    variables = n(),
    
    mean_coverage = mean(coverage),
    
    minimum_coverage = min(coverage),
    
    .groups = "drop"
  )

print(
  feature_family_summary,
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# Generate provisional predictor and outcome lists
# ------------------------------------------------------------

pregame_predictor_features <- feature_dictionary |>
  filter(pregame_eligible) |>
  pull(feature)

excluded_predictor_features <- feature_dictionary |>
  filter(!pregame_eligible) |>
  pull(feature)

# ------------------------------------------------------------
# Validate dictionary structure and predictor exclusions
# ------------------------------------------------------------

feature_dictionary_validation <- tibble(
  
  dataset_variables = ncol(nba_team_games),
  
  documented_variables = nrow(feature_dictionary),
  
  candidate_predictors = length(
    pregame_predictor_features
  ),
  
  excluded_predictors = length(
    excluded_predictor_features
  ),
  
  unclassified_variables = nrow(
    unclassified_features
  ),
  
  duplicate_dictionary_entries = sum(
    duplicated(feature_dictionary$feature)
  ),
  
  outcome_leakage_errors = sum(
    target_features %in%
      pregame_predictor_features
  ),
  
  postgame_leakage_errors = sum(
    postgame_features %in%
      pregame_predictor_features
  ),
  
  missing_dictionary_entries = sum(
    !names(nba_team_games) %in%
      feature_dictionary$feature
  )
)

print(
  feature_dictionary_validation,
  width = Inf
)

stopifnot(
  nrow(feature_dictionary) == 576L,
  
  feature_dictionary_validation$
    duplicate_dictionary_entries == 0,
  
  feature_dictionary_validation$
    outcome_leakage_errors == 0,
  
  feature_dictionary_validation$
    postgame_leakage_errors == 0,
  
  feature_dictionary_validation$
    missing_dictionary_entries == 0,
  
  length(
    intersect(
      pregame_predictor_features,
      excluded_predictor_features
    )
  ) == 0L,
  
  length(pregame_predictor_features) +
    length(excluded_predictor_features) ==
    ncol(nba_team_games)
)

message(
  "Preliminary feature dictionary constructed."
)

# ============================================================
# 39. Finalize feature dictionary and predictor allowlist
# ============================================================

# ------------------------------------------------------------
# Resolve remaining unclassified variable
# ------------------------------------------------------------

metadata_features <- union(
  metadata_features,
  "previous_game_time"
)

feature_dictionary <- feature_dictionary |>
  mutate(
    feature_family = if_else(
      feature == "previous_game_time",
      "Metadata",
      feature_family
    ),
    
    analytical_role = if_else(
      feature == "previous_game_time",
      "metadata",
      analytical_role
    ),
    
    description = if_else(
      feature == "previous_game_time",
      "Timestamp associated with the preceding team game.",
      description
    ),
    
    pregame_eligible =
      analytical_role == "candidate_predictor"
  )

# ------------------------------------------------------------
# Rebuild predictor and exclusion lists
# ------------------------------------------------------------

pregame_predictor_features <- feature_dictionary |>
  filter(pregame_eligible) |>
  pull(feature)

excluded_predictor_features <- feature_dictionary |>
  filter(!pregame_eligible) |>
  pull(feature)

unclassified_features <- feature_dictionary |>
  filter(feature_family == "Unclassified")

# ------------------------------------------------------------
# Rebuild feature classification summaries
# ------------------------------------------------------------

feature_role_summary <- feature_dictionary |>
  count(
    analytical_role,
    name = "variables"
  )

feature_family_summary <- feature_dictionary |>
  group_by(
    feature_family,
    pregame_eligible
  ) |>
  summarise(
    variables = n(),
    
    mean_coverage = mean(coverage),
    
    minimum_coverage = min(coverage),
    
    .groups = "drop"
  )

print(
  feature_role_summary,
  n = Inf
)

print(
  feature_family_summary,
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# Final predictor exclusion validation
# ------------------------------------------------------------

prohibited_predictor_features <- unique(
  c(
    identifier_features,
    metadata_features,
    target_features,
    postgame_features
  )
)

feature_dictionary_validation <- tibble(
  dataset_variables = ncol(nba_team_games),
  
  documented_variables = nrow(feature_dictionary),
  
  candidate_predictors = length(
    pregame_predictor_features
  ),
  
  excluded_predictors = length(
    excluded_predictor_features
  ),
  
  unclassified_variables = nrow(
    unclassified_features
  ),
  
  duplicate_dictionary_entries = sum(
    duplicated(feature_dictionary$feature)
  ),
  
  prohibited_predictor_errors = sum(
    prohibited_predictor_features %in%
      pregame_predictor_features
  ),
  
  missing_dictionary_entries = sum(
    !names(nba_team_games) %in%
      feature_dictionary$feature
  ),
  
  unexpected_dictionary_entries = sum(
    !feature_dictionary$feature %in%
      names(nba_team_games)
  )
)

print(
  feature_dictionary_validation,
  width = Inf
)

stopifnot(
  nrow(feature_dictionary) == 576L,
  
  length(pregame_predictor_features) == 499L,
  
  length(excluded_predictor_features) == 77L,
  
  nrow(unclassified_features) == 0L,
  
  feature_dictionary_validation$
    duplicate_dictionary_entries == 0,
  
  feature_dictionary_validation$
    prohibited_predictor_errors == 0,
  
  feature_dictionary_validation$
    missing_dictionary_entries == 0,
  
  feature_dictionary_validation$
    unexpected_dictionary_entries == 0,
  
  identical(
    feature_dictionary$feature,
    names(nba_team_games)
  ),
  
  length(
    intersect(
      pregame_predictor_features,
      excluded_predictor_features
    )
  ) == 0L
)

# ------------------------------------------------------------
# Create feature documentation directory
# ------------------------------------------------------------

feature_documentation_dir <- file.path(
  "data",
  "processed",
  "reference"
)

dir.create(
  feature_documentation_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# ------------------------------------------------------------
# Save feature documentation
# ------------------------------------------------------------

feature_documentation_reports <- list(
  nba_feature_dictionary =
    feature_dictionary,
  
  nba_feature_role_summary =
    feature_role_summary,
  
  nba_feature_family_summary =
    feature_family_summary,
  
  nba_feature_dictionary_validation =
    feature_dictionary_validation,
  
  nba_pregame_predictor_allowlist =
    feature_dictionary |>
    filter(pregame_eligible) |>
    select(
      feature,
      feature_family,
      data_type,
      coverage,
      description
    ),
  
  nba_excluded_predictors =
    feature_dictionary |>
    filter(!pregame_eligible) |>
    select(
      feature,
      analytical_role,
      description
    )
)

iwalk(
  feature_documentation_reports,
  function(report, report_name) {
    
    write_csv(
      report,
      file.path(
        feature_documentation_dir,
        paste0(report_name, ".csv")
      )
    )
  }
)

# Save predictor vectors for downstream R models

saveRDS(
  pregame_predictor_features,
  file.path(
    feature_documentation_dir,
    "nba_pregame_predictors.rds"
  )
)

saveRDS(
  excluded_predictor_features,
  file.path(
    feature_documentation_dir,
    "nba_excluded_predictors.rds"
  )
)

print(
  list.files(
    feature_documentation_dir,
    pattern = "^nba_"
  )
)

message(
  "Final feature dictionary and predictor allowlist completed."
)

# ============================================================
# 40. Comprehensive final dataset validation
# ============================================================

# ------------------------------------------------------------
# Validate game-level structural integrity
# ------------------------------------------------------------

final_game_integrity <- nba_team_games |>
  group_by(game_id) |>
  summarise(
    team_records = n(),
    
    distinct_teams = n_distinct(team_id),
    
    distinct_seasons = n_distinct(season),
    
    distinct_tipoffs = n_distinct(game_date_time),
    
    home_teams = sum(is_home),
    
    total_wins = sum(win),
    
    combined_margin = sum(point_margin),
    
    .groups = "drop"
  )

final_game_validation <- final_game_integrity |>
  summarise(
    unique_games = n(),
    
    incorrect_team_counts = sum(
      team_records != 2L
    ),
    
    incorrect_distinct_teams = sum(
      distinct_teams != 2L
    ),
    
    season_disagreements = sum(
      distinct_seasons != 1L
    ),
    
    tipoff_disagreements = sum(
      distinct_tipoffs != 1L
    ),
    
    home_assignment_errors = sum(
      home_teams != 1L
    ),
    
    incorrect_win_totals = sum(
      total_wins != 1L
    ),
    
    margin_antisymmetry_errors = sum(
      abs(combined_margin) > 1e-8
    )
  )

print(
  final_game_validation,
  width = Inf
)

# ------------------------------------------------------------
# Validate final chronological ordering
# ------------------------------------------------------------

final_chronology_validation <- nba_team_games |>
  select(
    season,
    team_id,
    game_id,
    game_date_time,
    previous_game_id,
    hours_between_games,
    rest_days,
    back_to_back
  ) |>
  arrange(
    season,
    team_id,
    game_date_time,
    game_id
  ) |>
  group_by(
    season,
    team_id
  ) |>
  summarise(
    chronology_errors = sum(
      game_date_time <= lag(game_date_time),
      na.rm = TRUE
    ),
    
    incorrect_opening_records = sum(
      is.na(previous_game_id) !=
        (row_number() == 1L)
    ),
    
    nonpositive_recovery_intervals = sum(
      hours_between_games <= 0,
      na.rm = TRUE
    ),
    
    negative_rest_days = sum(
      rest_days < 0,
      na.rm = TRUE
    ),
    
    back_to_back_errors = sum(
      back_to_back != as.integer(rest_days == 0),
      na.rm = TRUE
    ),
    
    .groups = "drop"
  )

final_chronology_summary <-
  final_chronology_validation |>
  summarise(
    team_seasons = n(),
    
    across(
      -c(season, team_id),
      sum
    )
  )

print(
  final_chronology_summary,
  width = Inf
)

# ------------------------------------------------------------
# Validate reciprocal team and opponent outcomes
# ------------------------------------------------------------

final_opponent_index <- match(
  paste(
    nba_team_games$game_id,
    nba_team_games$opponent_id,
    sep = "_"
  ),
  
  paste(
    nba_team_games$game_id,
    nba_team_games$team_id,
    sep = "_"
  )
)

stopifnot(
  !anyNA(final_opponent_index)
)

final_outcome_validation <- nba_team_games |>
  summarise(
    missing_points = sum(
      is.na(points)
    ),
    
    missing_points_allowed = sum(
      is.na(points_allowed)
    ),
    
    missing_win = sum(
      is.na(win)
    ),
    
    missing_point_margin = sum(
      is.na(point_margin)
    ),
    
    scoring_reciprocity_errors = sum(
      points !=
        points_allowed[final_opponent_index],
      na.rm = TRUE
    ),
    
    point_margin_errors = sum(
      point_margin != points - points_allowed,
      na.rm = TRUE
    ),
    
    win_definition_errors = sum(
      win != as.integer(points > points_allowed),
      na.rm = TRUE
    )
  )

print(
  final_outcome_validation,
  width = Inf
)

# ------------------------------------------------------------
# Validate all numerical variables
# ------------------------------------------------------------

final_numeric_features <- names(
  nba_team_games
)[
  vapply(
    nba_team_games,
    is.numeric,
    logical(1)
  )
]

final_numeric_validation <- map_dfr(
  final_numeric_features,
  
  function(feature) {
    
    values <- nba_team_games[[feature]]
    
    tibble(
      feature = feature,
      
      infinite_values = sum(
        is.infinite(values)
      ),
      
      nan_values = sum(
        is.nan(values)
      )
    )
  }
)

final_numeric_anomalies <- final_numeric_validation |>
  filter(
    infinite_values > 0 |
      nan_values > 0
  )

print(
  final_numeric_anomalies,
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# Assess predictor coverage
# ------------------------------------------------------------

final_predictor_coverage <- feature_dictionary |>
  filter(pregame_eligible) |>
  arrange(coverage)

final_predictor_coverage_summary <-
  final_predictor_coverage |>
  summarise(
    candidate_predictors = n(),
    
    completely_observed = sum(
      coverage == 1
    ),
    
    coverage_at_least_95pct = sum(
      coverage >= 0.95
    ),
    
    coverage_at_least_90pct = sum(
      coverage >= 0.90
    ),
    
    coverage_below_90pct = sum(
      coverage < 0.90
    ),
    
    coverage_below_50pct = sum(
      coverage < 0.50
    ),
    
    entirely_missing = sum(
      nonmissing == 0
    ),
    
    constant_predictors = sum(
      unique_nonmissing_values <= 1
    ),
    
    average_coverage = mean(coverage)
  )

print(
  final_predictor_coverage_summary,
  width = Inf
)

# Inspect predictors with lowest coverage

print(
  final_predictor_coverage |>
    select(
      feature,
      feature_family,
      coverage,
      unique_nonmissing_values
    ) |>
    slice_head(n = 15L),
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# Season-level analytical dataset inventory
# ------------------------------------------------------------

final_season_inventory <- nba_team_games |>
  group_by(season) |>
  summarise(
    games = n_distinct(game_id),
    
    team_games = n(),
    
    franchises = n_distinct(team_id),
    
    first_game = min(game_date),
    
    final_game = max(game_date),
    
    back_to_back_games = sum(
      back_to_back == 1L,
      na.rm = TRUE
    ),
    
    neutral_team_games = sum(
      neutral_site,
      na.rm = TRUE
    ),
    
    mean_points = mean(points),
    
    mean_rest_days = mean(
      rest_days,
      na.rm = TRUE
    ),
    
    mean_travel_miles = mean(
      travel_distance_miles,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  )

print(
  final_season_inventory,
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# Comprehensive final validation summary
# ------------------------------------------------------------

final_dataset_validation <- tibble(
  
  observations = nrow(nba_team_games),
  
  variables = ncol(nba_team_games),
  
  unique_games = n_distinct(
    nba_team_games$game_id
  ),
  
  seasons = n_distinct(
    nba_team_games$season
  ),
  
  franchises = n_distinct(
    nba_team_games$team_id
  ),
  
  candidate_predictors = length(
    pregame_predictor_features
  ),
  
  excluded_variables = length(
    excluded_predictor_features
  ),
  
  duplicate_team_games = sum(
    duplicated(
      nba_team_games |>
        select(game_id, team_id)
    )
  ),
  
  duplicate_column_names = sum(
    duplicated(names(nba_team_games))
  ),
  
  game_integrity_errors = sum(
    unlist(
      final_game_validation |>
        select(-unique_games)
    )
  ),
  
  chronology_errors = sum(
    unlist(
      final_chronology_summary |>
        select(-team_seasons)
    )
  ),
  
  outcome_errors = sum(
    unlist(final_outcome_validation)
  ),
  
  infinite_values = sum(
    final_numeric_validation$infinite_values
  ),
  
  nan_values = sum(
    final_numeric_validation$nan_values
  ),
  
  entirely_missing_predictors =
    final_predictor_coverage_summary$
    entirely_missing,
  
  prohibited_predictor_errors = sum(
    prohibited_predictor_features %in%
      pregame_predictor_features
  ),
  
  unclassified_variables = nrow(
    unclassified_features
  ),
  
  historical_replay_records = sum(
    as.character(nba_team_games$game_id) ==
      historical_replay_game_id
  )
)

print(
  final_dataset_validation,
  width = Inf
)

# ------------------------------------------------------------
# Enforce structural validation requirements
# ------------------------------------------------------------

stopifnot(
  final_dataset_validation$observations == 51492L,
  
  final_dataset_validation$variables == 576L,
  
  final_dataset_validation$unique_games == 25746L,
  
  final_dataset_validation$seasons == 20L,
  
  final_dataset_validation$franchises == 30L,
  
  final_dataset_validation$candidate_predictors == 499L,
  
  final_dataset_validation$excluded_variables == 77L,
  
  final_dataset_validation$duplicate_team_games == 0,
  
  final_dataset_validation$duplicate_column_names == 0,
  
  final_dataset_validation$game_integrity_errors == 0,
  
  final_dataset_validation$chronology_errors == 0,
  
  final_dataset_validation$outcome_errors == 0,
  
  final_dataset_validation$infinite_values == 0,
  
  final_dataset_validation$nan_values == 0,
  
  final_dataset_validation$entirely_missing_predictors == 0,
  
  final_dataset_validation$prohibited_predictor_errors == 0,
  
  final_dataset_validation$unclassified_variables == 0,
  
  final_dataset_validation$historical_replay_records == 2L
)

# ------------------------------------------------------------
# Save final validation reports
# ------------------------------------------------------------

final_feature_audit_dir <- file.path(
  "results",
  "validation",
  "nba",
  "feature_engineering"
)

dir.create(
  final_feature_audit_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

final_feature_audit_reports <- list(
  game_validation =
    final_game_validation,
  
  chronology_validation =
    final_chronology_validation,
  
  chronology_summary =
    final_chronology_summary,
  
  outcome_validation =
    final_outcome_validation,
  
  numeric_validation =
    final_numeric_validation,
  
  predictor_coverage =
    final_predictor_coverage,
  
  predictor_coverage_summary =
    final_predictor_coverage_summary,
  
  season_inventory =
    final_season_inventory,
  
  opponent_feature_validation =
    opponent_feature_validation,
  
  relative_feature_validation =
    relative_feature_validation,
  
  relative_matchup_validation =
    relative_matchup_validation,
  
  rest_matchup_summary =
    rest_matchup_summary,
  
  back_to_back_matchup_summary =
    back_to_back_matchup_summary,
  
  relative_schedule_summary =
    relative_schedule_summary,
  
  final_dataset_validation =
    final_dataset_validation
)

iwalk(
  final_feature_audit_reports,
  function(report, report_name) {
    
    write_csv(
      report,
      file.path(
        final_feature_audit_dir,
        paste0(report_name, ".csv")
      )
    )
  }
)

print(
  list.files(final_feature_audit_dir)
)

message(
  "Comprehensive final dataset validation completed."
)

# ============================================================
# 41. Save final analytical datasets
# ============================================================

# ------------------------------------------------------------
# Create analytical dataset storage directory
# ------------------------------------------------------------

nba_analytical_dir <- file.path(
  "data",
  "processed",
  "nba"
)

dir.create(
  nba_analytical_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# ------------------------------------------------------------
# Define analytical datasets
# ------------------------------------------------------------

nba_analytical_datasets <- list(
  
  nba_team_games =
    nba_team_games,
  
  nba_player_games =
    nba_player_games,
  
  nba_expected_rotation =
    nba_expected_rotation,
  
  nba_expected_player_workload =
    nba_expected_player_workload,
  
  nba_rotation_history =
    nba_rotation_history,
  
  nba_rotation_accuracy =
    nba_rotation_accuracy,
  
  nba_feature_dictionary =
    feature_dictionary
)

stopifnot(
  length(nba_analytical_datasets) == 7L,
  
  all(
    vapply(
      nba_analytical_datasets,
      is.data.frame,
      logical(1)
    )
  )
)

# ------------------------------------------------------------
# Save datasets and record storage performance
# ------------------------------------------------------------

analytical_storage_summary <- imap_dfr(
  nba_analytical_datasets,
  
  function(data_object, dataset_name) {
    
    output_path <- file.path(
      nba_analytical_dir,
      paste0(dataset_name, ".rds")
    )
    
    # Calculate dimensions and memory before constructing tibble
    
    object_rows <- nrow(data_object)
    
    object_columns <- ncol(data_object)
    
    object_memory_mb <- as.numeric(
      object.size(data_object)
    ) / 1024^2
    
    message(
      "Saving ",
      dataset_name,
      "..."
    )
    
    start_time <- Sys.time()
    
    saveRDS(
      data_object,
      file = output_path,
      compress = "gzip"
    )
    
    elapsed_seconds <- as.numeric(
      difftime(
        Sys.time(),
        start_time,
        units = "secs"
      )
    )
    
    tibble(
      dataset = dataset_name,
      
      file_path = output_path,
      
      observations = object_rows,
      
      variables = object_columns,
      
      memory_mb = object_memory_mb,
      
      stored_mb = file.info(
        output_path
      )$size / 1024^2,
      
      save_seconds = elapsed_seconds,
      
      file_exists = file.exists(
        output_path
      )
    )
  }
)

# Calculate storage compression

analytical_storage_summary <-
  analytical_storage_summary |>
  mutate(
    compression_ratio =
      memory_mb / stored_mb,
    
    storage_reduction_pct =
      100 * (1 - stored_mb / memory_mb)
  )

print(
  analytical_storage_summary,
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# Validate storage summary before proceeding
# ------------------------------------------------------------

stopifnot(
  nrow(analytical_storage_summary) == 7L,
  
  all(
    c(
      "observations",
      "variables",
      "memory_mb",
      "stored_mb"
    ) %in% names(analytical_storage_summary)
  ),
  
  all(analytical_storage_summary$observations > 0),
  
  all(analytical_storage_summary$variables > 0),
  
  all(analytical_storage_summary$memory_mb > 0),
  
  all(analytical_storage_summary$stored_mb > 0),
  
  all(analytical_storage_summary$file_exists)
)

# ------------------------------------------------------------
# Validate saved datasets through round-trip loading
# ------------------------------------------------------------

analytical_storage_validation <- imap_dfr(
  nba_analytical_datasets,
  
  function(data_object, dataset_name) {
    
    message(
      "Verifying ",
      dataset_name,
      "..."
    )
    
    input_path <- file.path(
      nba_analytical_dir,
      paste0(dataset_name, ".rds")
    )
    
    restored_dataset <- readRDS(
      input_path
    )
    
    # Perform comparisons before constructing tibble
    
    rows_match <- identical(
      nrow(data_object),
      nrow(restored_dataset)
    )
    
    columns_match <- identical(
      ncol(data_object),
      ncol(restored_dataset)
    )
    
    names_match <- identical(
      names(data_object),
      names(restored_dataset)
    )
    
    types_match <- identical(
      lapply(data_object, class),
      lapply(restored_dataset, class)
    )
    
    contents_match <- identical(
      data_object,
      restored_dataset
    )
    
    validation_result <- tibble(
      dataset = dataset_name,
      
      observations_match = rows_match,
      
      variables_match = columns_match,
      
      column_names_match = names_match,
      
      data_types_match = types_match,
      
      exact_data_match = contents_match
    )
    
    rm(restored_dataset)
    
    gc(verbose = FALSE)
    
    validation_result
  }
)

print(
  analytical_storage_validation,
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# Validate all stored analytical datasets
# ------------------------------------------------------------

stopifnot(
  
  # Prevent empty validation tables from passing
  
  nrow(analytical_storage_validation) == 7L,
  
  !anyDuplicated(
    analytical_storage_validation$dataset
  ),
  
  identical(
    analytical_storage_validation$dataset,
    names(nba_analytical_datasets)
  ),
  
  all(
    analytical_storage_validation$
      observations_match
  ),
  
  all(
    analytical_storage_validation$
      variables_match
  ),
  
  all(
    analytical_storage_validation$
      column_names_match
  ),
  
  all(
    analytical_storage_validation$
      data_types_match
  ),
  
  all(
    analytical_storage_validation$
      exact_data_match
  )
)

# ------------------------------------------------------------
# Summarize analytical storage requirements
# ------------------------------------------------------------

analytical_storage_totals <-
  analytical_storage_summary |>
  summarise(
    datasets_saved = n(),
    
    total_observations = sum(
      observations
    ),
    
    total_memory_mb = sum(
      memory_mb
    ),
    
    total_stored_mb = sum(
      stored_mb
    ),
    
    overall_compression_ratio =
      total_memory_mb / total_stored_mb,
    
    overall_storage_reduction_pct =
      100 * (
        1 - total_stored_mb /
          total_memory_mb
      ),
    
    total_save_seconds = sum(
      save_seconds
    )
  )

print(
  analytical_storage_totals,
  width = Inf
)

# ------------------------------------------------------------
# Verify primary analytical dataset dimensions
# ------------------------------------------------------------

primary_dataset_manifest <-
  analytical_storage_summary |>
  filter(dataset == "nba_team_games")

stopifnot(
  nrow(primary_dataset_manifest) == 1L,
  
  primary_dataset_manifest$observations == 51492L,
  
  primary_dataset_manifest$variables == 576L
)

# ------------------------------------------------------------
# Save analytical dataset manifest
# ------------------------------------------------------------

write_csv(
  analytical_storage_summary,
  file.path(
    nba_analytical_dir,
    "dataset_manifest.csv"
  )
)

write_csv(
  analytical_storage_validation,
  file.path(
    final_feature_audit_dir,
    "analytical_storage_validation.csv"
  )
)

write_csv(
  analytical_storage_totals,
  file.path(
    final_feature_audit_dir,
    "analytical_storage_summary.csv"
  )
)

# Record reproducibility environment

writeLines(
  capture.output(sessionInfo()),
  file.path(
    final_feature_audit_dir,
    "session_info.txt"
  )
)

# ------------------------------------------------------------
# Final analytical storage inventory
# ------------------------------------------------------------

print(
  list.files(
    nba_analytical_dir
  )
)

# Release temporary storage references

rm(nba_analytical_datasets)

gc()

message(
  "Final analytical datasets saved and verified."
)

# ============================================================
# 42. Final feature engineering completion
# ============================================================

# ------------------------------------------------------------
# Close read-only database connection
# ------------------------------------------------------------

if (DBI::dbIsValid(con)) {
  
  DBI::dbDisconnect(con)
  
  message("SQLite database connection closed.")
}

# ------------------------------------------------------------
# Final feature engineering completion summary
# ------------------------------------------------------------

feature_engineering_completion <- tibble(
  sport = "NBA",
  
  first_season = min(nba_team_games$season),
  
  final_season = max(nba_team_games$season),
  
  seasons = n_distinct(nba_team_games$season),
  
  franchises = n_distinct(nba_team_games$team_id),
  
  unique_games = n_distinct(nba_team_games$game_id),
  
  team_game_observations = nrow(nba_team_games),
  
  player_game_observations = nrow(nba_player_games),
  
  total_variables = ncol(nba_team_games),
  
  candidate_predictors = length(
    pregame_predictor_features
  ),
  
  excluded_variables = length(
    excluded_predictor_features
  ),
  
  analytical_datasets_saved = nrow(
    analytical_storage_validation
  ),
  
  all_storage_checks_passed = all(
    analytical_storage_validation$exact_data_match
  ),
  
  database_connection_closed = !DBI::dbIsValid(con),
  
  completed_at = as.character(Sys.time())
)

print(
  feature_engineering_completion,
  width = Inf
)

stopifnot(
  feature_engineering_completion$
    database_connection_closed,
  
  feature_engineering_completion$
    all_storage_checks_passed,
  
  feature_engineering_completion$
    analytical_datasets_saved == 7L,
  
  feature_engineering_completion$
    total_variables == 576L
)

# ------------------------------------------------------------
# Save completion summary
# ------------------------------------------------------------

write_csv(
  feature_engineering_completion,
  file.path(
    final_feature_audit_dir,
    "feature_engineering_completion.csv"
  )
)

# ------------------------------------------------------------
# Final completion message
# ------------------------------------------------------------

cat(
  "\n",
  "====================================================\n",
  " NBA FEATURE ENGINEERING COMPLETED\n",
  "====================================================\n",
  " Seasons:                 20\n",
  " Franchises:              30\n",
  " Unique games:            25,746\n",
  " Team-game observations:  51,492\n",
  " Player-game records:     689,498\n",
  " Analytical variables:    576\n",
  " Candidate predictors:    499\n",
  " Analytical datasets:     7\n",
  " Structural validation:   PASSED\n",
  " Storage validation:      PASSED\n",
  " Database connection:     CLOSED\n",
  "====================================================\n",
  sep = ""
)

message(
  "03_feature_engineering.R completed successfully."
)
