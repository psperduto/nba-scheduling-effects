# ============================================================
# 03_feature_engineering.R
# Professional Sports Scheduling Analysis
# NBA Feature Engineering
# ============================================================

source("R/database.R")

con <- connect_database()

nba_schedule <- tbl(con, "nba_clean_schedule")

nba_team_box <- tbl(con, "nba_clean_team_box")

nba_player_box <- tbl(con, "nba_clean_player_box")

nba_pbp <- tbl(con, "nba_clean_pbp")

print(DBI::dbIsValid(con))

print(DBI::dbListTables(con))

# Construct foundational team-game dataset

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

print(dim(nba_team_games))

print(
  head(nba_team_games, 10),
  width = Inf
)

# Validate foundational team-game dataset

team_game_validation <- nba_team_games |>
  group_by(game_id) |>
  summarise(
    team_records = n(),
    
    unique_teams = n_distinct(team_id),
    
    designated_home_teams = sum(is_home),
    
    total_wins = sum(win),
    
    combined_margin = sum(point_margin),
    
    reciprocal_opponents = all(
      team_id %in% opponent_id
    ),
    
    .groups = "drop"
  )

team_game_structure_summary <- tibble(
  total_games = n_distinct(nba_team_games$game_id),
  
  total_team_games = nrow(nba_team_games),
  
  unique_teams = n_distinct(nba_team_games$team_id),
  
  total_variables = ncol(nba_team_games),
  
  invalid_team_counts = sum(
    team_game_validation$team_records != 2 |
      team_game_validation$unique_teams != 2
  ),
  
  invalid_home_assignments = sum(
    team_game_validation$designated_home_teams != 1
  ),
  
  invalid_win_counts = sum(
    team_game_validation$total_wins != 1
  ),
  
  invalid_margins = sum(
    team_game_validation$combined_margin != 0
  ),
  
  invalid_opponent_assignments = sum(
    !team_game_validation$reciprocal_opponents
  )
)

print(team_game_structure_summary, width = Inf)

# Validate rest and recovery features

rest_validation <- nba_team_games |>
  group_by(season) |>
  summarise(
    team_games = n(),
    
    missing_rest = sum(is.na(rest_days)),
    
    negative_rest = sum(
      rest_days < 0, na.rm = TRUE
    ),
    
    nonpositive_hours = sum(
      hours_between_games <= 0,
      na.rm = TRUE
    ),
    
    minimum_hours = min(
      hours_between_games, na.rm = TRUE
    ),
    
    maximum_rest = max(
      rest_days, na.rm = TRUE
    ),
    
    mean_rest = mean(
      rest_days, na.rm = TRUE
    ),
    
    back_to_back_pct = 100 * mean(
      back_to_back, na.rm = TRUE
    ),
    
    .groups = "drop"
  )

print(rest_validation, n = Inf, width = Inf)


# Investigate extreme recovery periods

rest_extremes <- nba_team_games |>
  filter(
    rest_days >= 30 |
      hours_between_games < 22
  ) |>
  select(
    season,
    team_name,
    game_id,
    previous_game_time,
    game_date_time,
    rest_days,
    hours_between_games
  ) |>
  arrange(desc(rest_days), hours_between_games)

print(rest_extremes, n = Inf, width = Inf)

# Construct rolling schedule congestion features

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

congestion_summary <- nba_team_games |>
  select(starts_with("games_last_")) |>
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "games"
  ) |>
  group_by(variable) |>
  summarise(
    minimum = min(games),
    mean = mean(games),
    sd = sd(games),
    median = median(games),
    maximum = max(games),
    missing = sum(is.na(games)),
    .groups = "drop"
  )

print(congestion_summary, width = Inf)

# Validate rolling schedule congestion features

count_prior_games_direct <- function(dates, window_days) {
  
  vapply(
    seq_along(dates),
    function(i) {
      as.integer(sum(
        dates < dates[i] &
          dates >= dates[i] - window_days
      ))
    },
    integer(1)
  )
}

congestion_validation <- nba_team_games |>
  group_by(season, team_id) |>
  arrange(game_date_time, .by_group = TRUE) |>
  summarise(
    negative_counts = sum(
      games_last_3d < 0 |
        games_last_5d < 0 |
        games_last_7d < 0 |
        games_last_14d < 0 |
        games_last_30d < 0
    ),
    
    ordering_violations = sum(
      games_last_3d > games_last_5d |
        games_last_5d > games_last_7d |
        games_last_7d > games_last_14d |
        games_last_14d > games_last_30d
    ),
    
    opening_game_violations = as.integer(
      first(games_last_30d) != 0
    ),
    
    back_to_back_violations = sum(
      back_to_back == 1 & games_last_3d == 0,
      na.rm = TRUE
    ),
    
    mismatches_3d = sum(
      games_last_3d !=
        count_prior_games_direct(game_date, 3)
    ),
    
    mismatches_5d = sum(
      games_last_5d !=
        count_prior_games_direct(game_date, 5)
    ),
    
    mismatches_7d = sum(
      games_last_7d !=
        count_prior_games_direct(game_date, 7)
    ),
    
    mismatches_14d = sum(
      games_last_14d !=
        count_prior_games_direct(game_date, 14)
    ),
    
    mismatches_30d = sum(
      games_last_30d !=
        count_prior_games_direct(game_date, 30)
    ),
    
    .groups = "drop"
  ) |>
  summarise(
    across(
      -c(season, team_id),
      sum
    )
  )

print(congestion_validation, width = Inf)

# Construct high-density scheduling features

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

density_summary <- nba_team_games |>
  select(
    three_in_four,
    four_in_five,
    four_in_six,
    five_in_seven
  ) |>
  pivot_longer(
    everything(),
    names_to = "scheduling_event",
    values_to = "indicator"
  ) |>
  group_by(scheduling_event) |>
  summarise(
    occurrences = sum(indicator),
    frequency_pct = 100 * mean(indicator),
    missing = sum(is.na(indicator)),
    .groups = "drop"
  )

playing_streak_summary <- nba_team_games |>
  count(consecutive_playing_days) |>
  mutate(
    frequency_pct = 100 * n / sum(n)
  )

print(density_summary, width = Inf)

print(playing_streak_summary, n = Inf)

# Validate high-density scheduling features

density_validation <- nba_team_games |>
  summarise(
    missing_indicators = sum(
      is.na(three_in_four) |
        is.na(four_in_five) |
        is.na(four_in_six) |
        is.na(five_in_seven)
    ),
    
    four_in_five_violations = sum(
      four_in_five > four_in_six
    ),
    
    streak_violations = sum(
      (consecutive_playing_days >= 2L) !=
        (back_to_back == 1L),
      na.rm = TRUE
    ),
    
    three_day_violations = sum(
      consecutive_playing_days >= 3L &
        three_in_four == 0L
    ),
    
    invalid_streaks = sum(
      consecutive_playing_days < 1L
    )
  )

# Historical distribution of dense scheduling

seasonal_density_summary <- nba_team_games |>
  group_by(season) |>
  summarise(
    team_games = n(),
    
    three_in_four_pct = 100 * mean(three_in_four),
    
    four_in_five_pct = 100 * mean(four_in_five),
    
    four_in_six_pct = 100 * mean(four_in_six),
    
    five_in_seven_pct = 100 * mean(five_in_seven),
    
    three_consecutive_days = sum(
      consecutive_playing_days == 3L
    ),
    
    maximum_streak = max(consecutive_playing_days),
    
    .groups = "drop"
  )

print(density_validation, width = Inf)

print(seasonal_density_summary, n = Inf, width = Inf)

# Construct home and road scheduling sequence features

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

location_sequence_summary <- nba_team_games |>
  group_by(game_location) |>
  summarise(
    observations = n(),
    
    mean_streak = mean(location_streak),
    
    median_streak = median(location_streak),
    
    maximum_streak = max(location_streak),
    
    .groups = "drop"
  )

location_transition_summary <- nba_team_games |>
  count(location_transition) |>
  mutate(
    frequency_pct = 100 * n / sum(n)
  ) |>
  arrange(desc(n))

print(location_sequence_summary, width = Inf)

print(location_transition_summary, n = Inf)

# Validate home and road scheduling features

location_validation <- nba_team_games |>
  group_by(season, team_id) |>
  arrange(game_date_time, .by_group = TRUE) |>
  summarise(
    invalid_locations = sum(
      !game_location %in% c("Home", "Away", "Neutral")
    ),
    
    neutral_classification_errors = sum(
      (neutral_site == 1L) !=
        (game_location == "Neutral")
    ),
    
    invalid_streaks = sum(
      location_streak < 1L
    ),
    
    opening_streak_errors = as.integer(
      first(location_streak) != 1L
    ),
    
    transition_missing_errors = abs(
      sum(is.na(location_transition)) - 1L
    ),
    
    streak_accounting_errors = sum(
      consecutive_home_games +
        consecutive_road_games +
        consecutive_neutral_games != location_streak
    ),
    
    streak_progression_errors = sum(
      location_streak != if_else(
        game_location == lag(game_location),
        lag(location_streak) + 1L,
        1L
      ),
      na.rm = TRUE
    ),
    
    rolling_7d_errors = sum(
      home_games_last_7d +
        road_games_last_7d > games_last_7d
    ),
    
    rolling_14d_errors = sum(
      home_games_last_14d +
        road_games_last_14d > games_last_14d
    ),
    
    rolling_window_errors = sum(
      home_games_last_7d > home_games_last_14d |
        road_games_last_7d > road_games_last_14d
    ),
    
    .groups = "drop"
  ) |>
  summarise(
    across(-c(season, team_id), sum)
  )

print(location_validation, width = Inf)

# ============================================================
# Geographic reference data assessment
# ============================================================

venue_inventory <- nba_team_games |>
  distinct(game_id, .keep_all = TRUE) |>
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
    
    neutral_games = sum(neutral_site == 1L),
    
    .groups = "drop"
  ) |>
  arrange(desc(games))

venue_inventory_summary <- venue_inventory |>
  summarise(
    unique_venue_records = n(),
    
    unique_venue_ids = n_distinct(
      venue_id, na.rm = TRUE
    ),
    
    unique_venue_names = n_distinct(
      venue_full_name
    ),
    
    unique_city_state_pairs = n_distinct(
      venue_address_city,
      venue_address_state
    ),
    
    missing_venue_ids = sum(is.na(venue_id)),
    
    missing_venue_names = sum(is.na(venue_full_name)),
    
    missing_cities = sum(is.na(venue_address_city)),
    
    total_games = sum(games)
  )

print(venue_inventory_summary, width = Inf)

print(venue_inventory, n = Inf, width = Inf)

# Assess geographic identifier consistency

venue_id_consistency <- venue_inventory |>
  filter(!is.na(venue_id)) |>
  group_by(venue_id) |>
  summarise(
    distinct_names = n_distinct(venue_full_name),
    
    distinct_cities = n_distinct(
      venue_address_city
    ),
    
    distinct_states = n_distinct(
      venue_address_state
    ),
    
    venue_names = paste(
      sort(unique(venue_full_name)),
      collapse = " | "
    ),
    
    cities = paste(
      sort(unique(venue_address_city)),
      collapse = " | "
    ),
    
    total_games = sum(games),
    
    .groups = "drop"
  ) |>
  filter(
    distinct_names > 1 |
      distinct_cities > 1 |
      distinct_states > 1
  ) |>
  arrange(desc(total_games))

# Identify cities containing multiple venue IDs

city_venue_inventory <- venue_inventory |>
  group_by(
    venue_address_city,
    venue_address_state
  ) |>
  summarise(
    distinct_ids = n_distinct(
      venue_id, na.rm = TRUE
    ),
    
    distinct_names = n_distinct(
      venue_full_name
    ),
    
    venue_names = paste(
      sort(unique(venue_full_name)),
      collapse = " | "
    ),
    
    total_games = sum(games),
    
    .groups = "drop"
  ) |>
  filter(distinct_names > 1) |>
  arrange(desc(total_games))

print(venue_id_consistency, n = Inf, width = Inf)

print(city_venue_inventory, n = Inf, width = Inf)

# Construct standardized physical venue identifiers

venue_reference <- venue_inventory |>
  mutate(
    physical_venue_id = case_when(
      
      venue_id %in% c(4008L, 5779L) ~
        "NBA_MEXICO_CITY_ARENA",
      
      venue_id %in% c(6271L, 10660L) ~
        "NBA_PARIS_BERCY_ARENA",
      
      venue_full_name == "Lloyd Noble Center" ~
        "NBA_LLOYD_NOBLE_CENTER",
      
      venue_full_name == "Pete Maravich Assembly Center" ~
        "NBA_PETE_MARAVICH_CENTER",
      
      venue_full_name == "Wachovia Spectrum" ~
        "NBA_PHILADELPHIA_SPECTRUM",
      
      TRUE ~ paste0("NBA_ESPN_", venue_id)
    ),
    
    country = case_when(
      venue_address_city == "London" ~
        "United Kingdom",
      
      venue_address_city == "Paris" ~
        "France",
      
      venue_address_city == "Mexico City" ~
        "Mexico",
      
      venue_address_state == "ON" ~
        "Canada",
      
      !is.na(venue_address_state) ~
        "United States",
      
      TRUE ~ NA_character_
    )
  )

physical_venue_inventory <- venue_reference |>
  group_by(physical_venue_id) |>
  summarise(
    recorded_names = paste(
      sort(unique(venue_full_name)),
      collapse = " | "
    ),
    
    city = first(venue_address_city),
    
    state_region = first(venue_address_state),
    
    country = first(country),
    
    total_games = sum(games),
    
    first_season = min(first_season),
    
    last_season = max(last_season),
    
    .groups = "drop"
  ) |>
  arrange(desc(total_games))

physical_venue_summary <- tibble(
  original_venue_records = nrow(venue_reference),
  
  physical_venues = nrow(physical_venue_inventory),
  
  missing_physical_ids = sum(
    is.na(venue_reference$physical_venue_id)
  ),
  
  missing_countries = sum(
    is.na(venue_reference$country)
  ),
  
  total_games = sum(
    physical_venue_inventory$total_games
  )
)

venue_country_summary <- physical_venue_inventory |>
  group_by(country) |>
  summarise(
    physical_venues = n(),
    games = sum(total_games),
    .groups = "drop"
  )

print(physical_venue_summary, width = Inf)

print(venue_country_summary, width = Inf)

print(physical_venue_inventory, n = Inf, width = Inf) 

# Assign historical venue time zones

venue_geography <- physical_venue_inventory |>
  mutate(
    timezone = case_when(
      
      country == "United Kingdom" ~ "Europe/London",
      
      country == "France" ~ "Europe/Paris",
      
      country == "Mexico" ~ "America/Mexico_City",
      
      country == "Canada" ~ "America/Toronto",
      
      state_region == "AZ" ~ "America/Phoenix",
      
      state_region %in% c(
        "CA", "OR", "WA", "NV"
      ) ~ "America/Los_Angeles",
      
      state_region %in% c(
        "CO", "UT"
      ) ~ "America/Denver",
      
      state_region %in% c(
        "TX", "IL", "TN", "MN",
        "OK", "LA", "WI"
      ) ~ "America/Chicago",
      
      state_region == "MI" ~ "America/Detroit",
      
      state_region == "IN" ~ "America/Indiana/Indianapolis",
      
      state_region %in% c(
        "MA", "FL", "OH", "GA", "PA",
        "NY", "DC", "NC", "NJ"
      ) ~ "America/New_York",
      
      TRUE ~ NA_character_
    )
  )

venue_timezone_summary <- venue_geography |>
  group_by(timezone) |>
  summarise(
    venues = n(),
    
    games = sum(total_games),
    
    .groups = "drop"
  ) |>
  arrange(desc(games))

timezone_validation <- venue_geography |>
  summarise(
    physical_venues = n(),
    
    missing_timezones = sum(is.na(timezone)),
    
    invalid_timezones = sum(
      !timezone %in% OlsonNames()
    ),
    
    distinct_timezones = n_distinct(timezone),
    
    total_games = sum(total_games)
  )

print(venue_timezone_summary, n = Inf, width = Inf)

print(timezone_validation, width = Inf)

# Construct geographic coordinate lookup keys

venue_geography <- venue_geography |>
  mutate(
    wikipedia_title = case_when(
      
      physical_venue_id == "NBA_ESPN_3417" ~
        "Rocket Arena",
      
      physical_venue_id == "NBA_ESPN_780" ~
        "Frost Bank Center",
      
      physical_venue_id == "NBA_ESPN_1949" ~
        "Mortgage Matchup Center",
      
      physical_venue_id == "NBA_ESPN_1845" ~
        "Xfinity Mobile Arena",
      
      physical_venue_id == "NBA_ESPN_3093" ~
        "Delta Center",
      
      physical_venue_id == "NBA_ESPN_3432" ~
        "Kia Center",
      
      physical_venue_id == "NBA_ESPN_1394" ~
        "Toyota Center",
      
      physical_venue_id == "NBA_ESPN_2465" ~
        "Oakland Arena",
      
      physical_venue_id == "NBA_ESPN_2099" ~
        "Bradley Center",
      
      physical_venue_id == "NBA_ESPN_2247" ~
        "Sleep Train Arena",
      
      physical_venue_id == "NBA_ESPN_2184" ~
        "Climate Pledge Arena",
      
      physical_venue_id == "NBA_ESPN_1396" ~
        "Amalie Arena",
      
      physical_venue_id == "NBA_ESPN_2590" ~
        "The O2 Arena",
      
      physical_venue_id == "NBA_ESPN_1983" ~
        "UW–Milwaukee Panther Arena",
      
      physical_venue_id == "NBA_MEXICO_CITY_ARENA" ~
        "Mexico City Arena",
      
      physical_venue_id == "NBA_PARIS_BERCY_ARENA" ~
        "Accor Arena",
      
      physical_venue_id == "NBA_PHILADELPHIA_SPECTRUM" ~
        "Spectrum (arena)",
      
      TRUE ~ recorded_names
    )
  )

coordinate_lookup <- venue_geography |>
  select(
    physical_venue_id,
    recorded_names,
    wikipedia_title,
    city,
    country,
    timezone
  )

print(coordinate_lookup, n = Inf, width = Inf)

print(
  coordinate_lookup |>
    summarise(
      venues = n(),
      unique_lookup_titles = n_distinct(wikipedia_title),
      missing_titles = sum(is.na(wikipedia_title))
    )
)

# Retrieve geographic coordinates from Wikipedia

if (!requireNamespace("httr2", quietly = TRUE)) {
  install.packages("httr2")
}

retrieve_venue_coordinates <- function(title) {
  
  tryCatch({
    
    response <- httr2::request(
      "https://en.wikipedia.org/w/api.php"
    ) |>
      httr2::req_url_query(
        action = "query",
        prop = "coordinates|info",
        inprop = "url",
        titles = title,
        redirects = 1,
        coprimary = "primary",
        format = "json",
        formatversion = 2
      ) |>
      httr2::req_user_agent(
        "SportsSchedulingResearch/1.0 (academic research)"
      ) |>
      httr2::req_timeout(30) |>
      httr2::req_retry(max_tries = 3) |>
      httr2::req_perform()
    
    result <- httr2::resp_body_json(response)
    
    page <- result$query$pages[[1]]
    
    coordinates <- page$coordinates
    
    available <- length(coordinates) > 0
    
    tibble(
      resolved_title = page$title %||% NA_character_,
      
      latitude = if (available) {
        as.numeric(coordinates[[1]]$lat)
      } else {
        NA_real_
      },
      
      longitude = if (available) {
        as.numeric(coordinates[[1]]$lon)
      } else {
        NA_real_
      },
      
      coordinate_source = page$fullurl %||% NA_character_,
      
      retrieval_status = case_when(
        isTRUE(page$missing) ~ "Article not found",
        !available ~ "Coordinates unavailable",
        TRUE ~ "Success"
      )
    )
    
  }, error = function(e) {
    
    tibble(
      resolved_title = NA_character_,
      latitude = NA_real_,
      longitude = NA_real_,
      coordinate_source = NA_character_,
      retrieval_status = paste(
        "Error:", conditionMessage(e)
      )
    )
  })
}

venue_coordinate_results <- map_dfr(
  seq_len(nrow(coordinate_lookup)),
  function(i) {
    
    message(
      "Retrieving venue ",
      i, "/", nrow(coordinate_lookup),
      ": ", coordinate_lookup$wikipedia_title[i]
    )
    
    Sys.sleep(0.5)
    
    bind_cols(
      coordinate_lookup[i, ],
      retrieve_venue_coordinates(
        coordinate_lookup$wikipedia_title[i]
      )
    )
  }
)

coordinate_retrieval_summary <- venue_coordinate_results |>
  count(retrieval_status)

coordinate_failures <- venue_coordinate_results |>
  filter(retrieval_status != "Success") |>
  select(
    physical_venue_id,
    wikipedia_title,
    city,
    retrieval_status
  )

print(coordinate_retrieval_summary, width = Inf)

print(coordinate_failures, n = Inf, width = Inf)

print(
  venue_coordinate_results |>
    select(
      wikipedia_title,
      resolved_title,
      latitude,
      longitude
    ),
  n = Inf,
  width = Inf
)

# Resolve missing Mexico City Arena coordinates

venue_coordinate_results <- venue_coordinate_results |>
  mutate(
    latitude = if_else(
      physical_venue_id == "NBA_MEXICO_CITY_ARENA",
      19.49765,
      latitude
    ),
    
    longitude = if_else(
      physical_venue_id == "NBA_MEXICO_CITY_ARENA",
      -99.17520,
      longitude
    ),
    
    coordinate_source = if_else(
      physical_venue_id == "NBA_MEXICO_CITY_ARENA",
      "https://www.openstreetmap.org/way/284698840",
      coordinate_source
    ),
    
    retrieval_status = if_else(
      physical_venue_id == "NBA_MEXICO_CITY_ARENA",
      "Manually resolved",
      retrieval_status
    )
  )

coordinate_validation <- venue_coordinate_results |>
  summarise(
    total_venues = n(),
    
    unique_venues = n_distinct(physical_venue_id),
    
    missing_latitudes = sum(is.na(latitude)),
    
    missing_longitudes = sum(is.na(longitude)),
    
    invalid_latitudes = sum(
      abs(latitude) > 90, na.rm = TRUE
    ),
    
    invalid_longitudes = sum(
      abs(longitude) > 180, na.rm = TRUE
    ),
    
    missing_sources = sum(
      is.na(coordinate_source)
    ),
    
    unique_coordinate_pairs = n_distinct(
      latitude, longitude
    )
  )

print(coordinate_validation, width = Inf)

print(
  venue_coordinate_results |>
    count(retrieval_status)
)

# Assess geographic coordinate consistency

geographic_assessment <- venue_coordinate_results |>
  mutate(
    country_bounds_valid = case_when(
      
      country == "United States" ~
        between(latitude, 24, 50) &
        between(longitude, -125, -66),
      
      country == "Canada" ~
        between(latitude, 41, 84) &
        between(longitude, -141, -52),
      
      country == "Mexico" ~
        between(latitude, 14, 33) &
        between(longitude, -118, -86),
      
      country == "United Kingdom" ~
        between(latitude, 49, 61) &
        between(longitude, -9, 2),
      
      country == "France" ~
        between(latitude, 41, 52) &
        between(longitude, -6, 10),
      
      TRUE ~ FALSE
    )
  )

duplicate_coordinates <- geographic_assessment |>
  group_by(latitude, longitude) |>
  filter(n() > 1L) |>
  ungroup()

geographic_validation <- geographic_assessment |>
  summarise(
    total_venues = n(),
    
    unique_physical_ids = n_distinct(
      physical_venue_id
    ),
    
    missing_coordinates = sum(
      is.na(latitude) | is.na(longitude)
    ),
    
    invalid_coordinates = sum(
      abs(latitude) > 90 |
        abs(longitude) > 180,
      na.rm = TRUE
    ),
    
    country_bound_violations = sum(
      !country_bounds_valid | is.na(country_bounds_valid)
    ),
    
    duplicate_coordinate_records = nrow(
      duplicate_coordinates
    ),
    
    invalid_timezones = sum(
      !timezone %in% OlsonNames()
    ),
    
    missing_sources = sum(
      is.na(coordinate_source) |
        coordinate_source == ""
    )
  )

print(geographic_validation, width = Inf)

print(
  geographic_assessment |>
    select(
      physical_venue_id,
      resolved_title,
      city,
      latitude,
      longitude,
      country_bounds_valid
    ) |>
    as.data.frame(),
  digits = 8,
  row.names = FALSE
)

print(duplicate_coordinates, width = Inf)

# Save permanent geographic reference tables

nba_venue_aliases <- venue_reference |>
  select(
    venue_id,
    venue_full_name,
    venue_address_city,
    venue_address_state,
    physical_venue_id
  ) |>
  distinct() |>
  arrange(physical_venue_id, venue_full_name)

nba_venue_geography <- geographic_assessment |>
  transmute(
    physical_venue_id,
    canonical_venue_name = resolved_title,
    city,
    country,
    latitude,
    longitude,
    timezone,
    coordinate_source,
    retrieval_status
  ) |>
  arrange(physical_venue_id)

# Validate reference table relationships

stopifnot(
  nrow(nba_venue_aliases) == 60L,
  
  nrow(nba_venue_geography) == 50L,
  
  !anyDuplicated(
    nba_venue_geography$physical_venue_id
  ),
  
  all(
    nba_venue_aliases$physical_venue_id %in%
      nba_venue_geography$physical_venue_id
  ),
  
  all(is.finite(nba_venue_geography$latitude)),
  
  all(is.finite(nba_venue_geography$longitude)),
  
  all(
    nba_venue_geography$timezone %in% OlsonNames()
  )
)

# Create permanent reference directory

reference_dir <- file.path(
  "data", "processed", "reference"
)

dir.create(
  reference_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# Save reference tables

write_csv(
  nba_venue_aliases,
  file.path(reference_dir, "nba_venue_aliases.csv")
)

write_csv(
  nba_venue_geography,
  file.path(reference_dir, "nba_venue_geography.csv")
)

# Verify saved files

reference_storage_summary <- tibble(
  file = c(
    "nba_venue_aliases.csv",
    "nba_venue_geography.csv"
  ),
  
  rows = c(
    nrow(nba_venue_aliases),
    nrow(nba_venue_geography)
  )
) |>
  mutate(
    exists = file.exists(
      file.path(reference_dir, file)
    ),
    
    file_size_bytes = file.size(
      file.path(reference_dir, file)
    )
  )

print(reference_storage_summary, width = Inf)

# Integrate permanent geographic reference data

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

team_games_before_join <- nrow(nba_team_games)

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

# Validate geographic integration

geographic_join_validation <- nba_team_games |>
  summarise(
    rows_before = team_games_before_join,
    
    rows_after = n(),
    
    row_difference = n() - team_games_before_join,
    
    physical_venues = n_distinct(
      physical_venue_id
    ),
    
    missing_physical_ids = sum(
      is.na(physical_venue_id)
    ),
    
    missing_latitudes = sum(
      is.na(latitude)
    ),
    
    missing_longitudes = sum(
      is.na(longitude)
    ),
    
    missing_timezones = sum(
      is.na(timezone)
    ),
    
    duplicate_team_games = sum(
      duplicated(
        pick(game_id, team_id)
      )
    )
  )

print(geographic_join_validation, width = Inf)

print(dim(nba_team_games))

# ============================================================
# Geographic travel distance features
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

travel_distance_summary <- nba_team_games |>
  summarise(
    team_games = n(),
    
    missing_travel = sum(
      is.na(travel_distance_miles)
    ),
    
    zero_distance = sum(
      travel_distance_miles == 0,
      na.rm = TRUE
    ),
    
    venue_changes = sum(
      venue_change, na.rm = TRUE
    ),
    
    mean_miles = mean(
      travel_distance_miles, na.rm = TRUE
    ),
    
    median_miles = median(
      travel_distance_miles, na.rm = TRUE
    ),
    
    sd_miles = sd(
      travel_distance_miles, na.rm = TRUE
    ),
    
    maximum_miles = max(
      travel_distance_miles, na.rm = TRUE
    )
  )

print(travel_distance_summary, width = Inf)

# Validate geographic travel distance features

travel_validation <- nba_team_games |>
  summarise(
    missing_distances = sum(
      is.na(travel_distance_miles)
    ),
    
    negative_distances = sum(
      travel_distance_miles < 0,
      na.rm = TRUE
    ),
    
    same_venue_errors = sum(
      venue_change == 0L &
        travel_distance_miles > 0,
      na.rm = TRUE
    ),
    
    different_venue_errors = sum(
      venue_change == 1L &
        travel_distance_miles == 0,
      na.rm = TRUE
    ),
    
    conversion_errors = sum(
      abs(
        travel_distance_km -
          travel_distance_miles * 1.609344
      ) > 1e-8,
      na.rm = TRUE
    ),
    
    invalid_distances = sum(
      travel_distance_km > pi * 6371.0088,
      na.rm = TRUE
    ),
    
    symmetry_errors = sum(
      abs(
        travel_distance_km -
          haversine_distance(
            latitude,
            longitude,
            previous_latitude,
            previous_longitude
          )
      ) > 1e-8,
      na.rm = TRUE
    )
  )

# Investigate longest geographic travel segments

longest_travel_segments <- nba_team_games |>
  group_by(season, team_id) |>
  arrange(game_date_time, .by_group = TRUE) |>
  mutate(
    previous_city = lag(venue_address_city),
    previous_country = lag(country)
  ) |>
  ungroup() |>
  slice_max(
    travel_distance_miles,
    n = 20,
    with_ties = FALSE
  ) |>
  select(
    season,
    team_name,
    previous_game_date,
    game_date,
    previous_city,
    venue_address_city,
    previous_country,
    country,
    rest_days,
    travel_distance_miles
  )

print(travel_validation, width = Inf)

print(longest_travel_segments, n = Inf, width = Inf)

# Construct directional travel features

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
    
    eastward_travel = as.integer(
      longitude_change > 0
    ),
    
    westward_travel = as.integer(
      longitude_change < 0
    ),
    
    northward_travel = as.integer(
      latitude_change > 0
    ),
    
    southward_travel = as.integer(
      latitude_change < 0
    ),
    
    travel_bearing = calculate_bearing(
      previous_latitude,
      previous_longitude,
      latitude,
      longitude
    )
  )

directional_travel_summary <- nba_team_games |>
  summarise(
    team_games = n(),
    
    eastward_segments = sum(
      eastward_travel, na.rm = TRUE
    ),
    
    westward_segments = sum(
      westward_travel, na.rm = TRUE
    ),
    
    northward_segments = sum(
      northward_travel, na.rm = TRUE
    ),
    
    southward_segments = sum(
      southward_travel, na.rm = TRUE
    ),
    
    mean_eastward_miles = mean(
      travel_distance_miles[eastward_travel == 1L],
      na.rm = TRUE
    ),
    
    mean_westward_miles = mean(
      travel_distance_miles[westward_travel == 1L],
      na.rm = TRUE
    ),
    
    missing_bearings = sum(
      is.na(travel_bearing)
    )
  )

print(directional_travel_summary, width = Inf)

# Validate directional travel features

directional_validation <- nba_team_games |>
  summarise(
    longitude_bound_errors = sum(
      abs(longitude_change) > 180,
      na.rm = TRUE
    ),
    
    latitude_bound_errors = sum(
      abs(latitude_change) > 180,
      na.rm = TRUE
    ),
    
    east_west_conflicts = sum(
      eastward_travel == 1L &
        westward_travel == 1L,
      na.rm = TRUE
    ),
    
    north_south_conflicts = sum(
      northward_travel == 1L &
        southward_travel == 1L,
      na.rm = TRUE
    ),
    
    stationary_displacement_errors = sum(
      venue_change == 0L &
        (longitude_change != 0 |
           latitude_change != 0),
      na.rm = TRUE
    ),
    
    invalid_bearings = sum(
      travel_bearing < 0 |
        travel_bearing >= 360,
      na.rm = TRUE
    ),
    
    missing_moving_bearings = sum(
      venue_change == 1L &
        is.na(travel_bearing),
      na.rm = TRUE
    ),
    
    stationary_bearing_errors = sum(
      venue_change == 0L &
        !is.na(travel_bearing),
      na.rm = TRUE
    ),
    
    missing_direction_errors = sum(
      is.na(longitude_change) !=
        is.na(travel_distance_miles) |
        is.na(latitude_change) !=
        is.na(travel_distance_miles)
    )
  )

print(directional_validation, width = Inf)

# ============================================================
# Time-zone and circadian disruption features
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

timezone_change_summary <- nba_team_games |>
  count(timezone_change_hours) |>
  mutate(
    frequency_pct = 100 * n / sum(n)
  ) |>
  arrange(timezone_change_hours)

circadian_summary <- nba_team_games |>
  summarise(
    team_games = n(),
    
    missing_displacement = sum(
      is.na(timezone_change_hours)
    ),
    
    no_clock_change = sum(
      timezone_change_hours == 0,
      na.rm = TRUE
    ),
    
    clock_advance_segments = sum(
      timezone_change_hours > 0,
      na.rm = TRUE
    ),
    
    clock_delay_segments = sum(
      timezone_change_hours < 0,
      na.rm = TRUE
    ),
    
    mean_absolute_change = mean(
      absolute_timezone_change,
      na.rm = TRUE
    ),
    
    maximum_absolute_change = max(
      absolute_timezone_change,
      na.rm = TRUE
    ),
    
    timezone_crossing_pct = 100 * mean(
      timezone_crossing,
      na.rm = TRUE
    )
  )

print(timezone_change_summary, n = Inf, width = Inf)

print(circadian_summary, width = Inf)

# Validate time-zone displacement features

timezone_displacement_validation <- nba_team_games |>
  summarise(
    missing_current_offsets = sum(
      is.na(utc_offset_hours)
    ),
    
    missing_displacement = sum(
      is.na(timezone_change_hours)
    ),
    
    missing_history_errors = sum(
      is.na(timezone_change_hours) !=
        is.na(previous_game_id)
    ),
    
    stationary_clock_errors = sum(
      venue_change == 0L &
        timezone_change_hours != 0,
      na.rm = TRUE
    ),
    
    same_timezone_errors = sum(
      timezone == previous_timezone &
        timezone_change_hours != 0,
      na.rm = TRUE
    ),
    
    absolute_change_errors = sum(
      absolute_timezone_change !=
        abs(timezone_change_hours),
      na.rm = TRUE
    ),
    
    advance_delay_conflicts = sum(
      clock_advance_hours > 0 &
        clock_delay_hours > 0,
      na.rm = TRUE
    ),
    
    displacement_accounting_errors = sum(
      clock_advance_hours -
        clock_delay_hours != timezone_change_hours,
      na.rm = TRUE
    ),
    
    crossing_indicator_errors = sum(
      timezone_crossing !=
        as.integer(absolute_timezone_change > 0),
      na.rm = TRUE
    )
  )

# Investigate extreme time-zone displacement

extreme_timezone_segments <- nba_team_games |>
  group_by(season, team_id) |>
  arrange(game_date_time, .by_group = TRUE) |>
  mutate(
    previous_city = lag(venue_address_city),
    previous_country = lag(country)
  ) |>
  ungroup() |>
  filter(absolute_timezone_change > 3) |>
  select(
    season,
    team_name,
    game_date,
    previous_city,
    venue_address_city,
    previous_country,
    country,
    previous_timezone,
    timezone,
    timezone_change_hours,
    rest_days,
    travel_distance_miles
  ) |>
  arrange(desc(abs(timezone_change_hours)))

extreme_timezone_summary <- extreme_timezone_segments |>
  group_by(previous_country, country) |>
  summarise(
    observations = n(),
    
    mean_clock_change = mean(
      timezone_change_hours
    ),
    
    mean_rest_days = mean(rest_days),
    
    mean_travel_miles = mean(
      travel_distance_miles
    ),
    
    .groups = "drop"
  )

print(timezone_displacement_validation, width = Inf)

print(extreme_timezone_summary, n = Inf, width = Inf)

# Construct local game time and body-clock features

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

tipoff_summary <- nba_team_games |>
  summarise(
    team_games = n(),
    
    missing_local_hours = sum(
      is.na(local_tipoff_hour)
    ),
    
    missing_body_clock_hours = sum(
      is.na(previous_zone_tipoff_hour)
    ),
    
    earliest_local_tipoff = min(
      local_tipoff_hour, na.rm = TRUE
    ),
    
    latest_local_tipoff = max(
      local_tipoff_hour, na.rm = TRUE
    ),
    
    early_games = sum(early_tipoff),
    
    afternoon_games = sum(afternoon_tipoff),
    
    evening_games = sum(evening_tipoff)
  )

tipoff_distribution <- nba_team_games |>
  count(hour = floor(local_tipoff_hour)) |>
  mutate(
    frequency_pct = 100 * n / sum(n)
  ) |>
  arrange(hour)

print(tipoff_summary, width = Inf)

print(tipoff_distribution, n = Inf, width = Inf)

# Validate local tipoff and body-clock features

tipoff_validation <- nba_team_games |>
  summarise(
    missing_local_times = sum(
      is.na(local_tipoff_hour)
    ),
    
    missing_body_clock_times = sum(
      is.na(previous_zone_tipoff_hour)
    ),
    
    invalid_local_hours = sum(
      local_tipoff_hour < 0 |
        local_tipoff_hour >= 24
    ),
    
    invalid_body_clock_hours = sum(
      previous_zone_tipoff_hour < 0 |
        previous_zone_tipoff_hour >= 24,
      na.rm = TRUE
    ),
    
    classification_errors = sum(
      early_tipoff +
        afternoon_tipoff +
        evening_tipoff != 1L
    ),
    
    local_cyclical_errors = sum(
      abs(
        local_time_sin^2 +
          local_time_cos^2 - 1
      ) > 1e-10
    ),
    
    body_clock_cyclical_errors = sum(
      abs(
        body_clock_sin^2 +
          body_clock_cos^2 - 1
      ) > 1e-10,
      na.rm = TRUE
    ),
    
    clock_displacement_errors = sum(
      abs(
        ((previous_zone_tipoff_hour +
            timezone_change_hours -
            local_tipoff_hour + 12) %% 24) - 12
      ) > 1e-8,
      na.rm = TRUE
    )
  )

# Investigate unusually early tipoff times

unusual_tipoffs <- nba_team_games |>
  filter(local_tipoff_hour < 11) |>
  distinct(game_id, .keep_all = TRUE) |>
  select(
    season,
    game_id,
    game_date,
    game_date_time,
    team_name,
    opponent_name,
    canonical_venue_name,
    timezone,
    utc_offset_hours,
    local_tipoff_hour,
    neutral_site
  ) |>
  arrange(local_tipoff_hour, game_date)

unusual_tipoff_summary <- unusual_tipoffs |>
  count(
    season,
    canonical_venue_name,
    sort = TRUE
  )

print(tipoff_validation, width = Inf)

print(unusual_tipoff_summary, n = Inf, width = Inf)

print(unusual_tipoffs, n = Inf, width = Inf)

# Investigate suspected timestamp and venue discrepancies

suspect_game_ids <- unusual_tipoffs$game_id

timestamp_source_comparison <- union_all(
  
  tbl(con, "nba_raw_schedule") |>
    filter(game_id %in% !!suspect_game_ids) |>
    select(
      season,
      game_id,
      game_date,
      game_date_time,
      home_display_name,
      away_display_name,
      venue_id,
      venue_full_name,
      venue_address_city,
      venue_address_state,
      home_score,
      away_score
    ) |>
    mutate(source = "Raw"),
  
  nba_schedule |>
    filter(game_id %in% !!suspect_game_ids) |>
    select(
      season,
      game_id,
      game_date,
      game_date_time,
      home_display_name,
      away_display_name,
      venue_id,
      venue_full_name,
      venue_address_city,
      venue_address_state,
      home_score,
      away_score
    ) |>
    mutate(source = "Clean")
  
) |>
  collect() |>
  restore_datetime() |>
  arrange(season, game_id, source)

print(
  timestamp_source_comparison |>
    filter(season == 2020),
  n = Inf,
  width = Inf
)

timestamp_source_summary <- timestamp_source_comparison |>
  group_by(season, game_id) |>
  summarise(
    source_records = n(),
    
    distinct_dates = n_distinct(game_date),
    
    distinct_timestamps = n_distinct(game_date_time),
    
    distinct_venues = n_distinct(venue_id),
    
    .groups = "drop"
  ) |>
  group_by(season) |>
  summarise(
    investigated_games = n(),
    
    date_differences = sum(distinct_dates > 1L),
    
    timestamp_differences = sum(
      distinct_timestamps > 1L
    ),
    
    venue_differences = sum(distinct_venues > 1L),
    
    .groups = "drop"
  )

print(timestamp_source_summary, width = Inf)

# Investigate historical timestamp patterns

historical_tipoff_patterns <- nba_team_games |>
  filter(season <= 2012) |>
  distinct(game_id, .keep_all = TRUE) |>
  group_by(season, timezone) |>
  summarise(
    games = n(),
    
    earliest_tipoff = min(local_tipoff_hour),
    
    latest_tipoff = max(local_tipoff_hour),
    
    mean_tipoff = mean(local_tipoff_hour),
    
    median_tipoff = median(local_tipoff_hour),
    
    before_11am = sum(
      local_tipoff_hour < 11
    ),
    
    before_noon = sum(
      local_tipoff_hour < 12
    ),
    
    noon_to_5pm = sum(
      afternoon_tipoff
    ),
    
    after_5pm = sum(
      evening_tipoff
    ),
    
    .groups = "drop"
  ) |>
  arrange(timezone, season)

print(
  historical_tipoff_patterns,
  n = Inf,
  width = Inf
)

# Test historical timestamp correction
# No modifications to the database or team-game dataset

historical_timestamp_test <- nba_team_games |>
  filter(season %in% 2006:2008) |>
  distinct(game_id, .keep_all = TRUE) |>
  select(
    season,
    game_id,
    game_date,
    game_date_time,
    team_name,
    opponent_name,
    timezone,
    local_tipoff_hour
  )

reinterpret_local_timestamp <- function(
    timestamps, timezones
) {
  
  corrected <- timestamps
  
  for (zone in unique(timezones)) {
    
    idx <- which(timezones == zone)
    
    corrected[idx] <- lubridate::with_tz(
      lubridate::force_tz(
        timestamps[idx],
        tzone = zone
      ),
      tzone = "America/New_York"
    )
  }
  
  corrected
}

historical_timestamp_test <- historical_timestamp_test |>
  mutate(
    proposed_timestamp = reinterpret_local_timestamp(
      game_date_time,
      timezone
    ),
    
    correction_hours = as.numeric(
      difftime(
        proposed_timestamp,
        game_date_time,
        units = "hours"
      )
    ),
    
    proposed_local_hour = calculate_local_hour(
      proposed_timestamp,
      timezone
    )
  )

historical_correction_summary <- historical_timestamp_test |>
  group_by(season, timezone) |>
  summarise(
    games = n(),
    
    affected_games = sum(
      correction_hours != 0
    ),
    
    minimum_adjustment = min(correction_hours),
    
    maximum_adjustment = max(correction_hours),
    
    original_median = median(local_tipoff_hour),
    
    corrected_median = median(proposed_local_hour),
    
    corrected_minimum = min(proposed_local_hour),
    
    corrected_maximum = max(proposed_local_hour),
    
    .groups = "drop"
  )

print(
  historical_correction_summary,
  n = Inf,
  width = Inf
)

print(
  historical_timestamp_test |>
    count(correction_hours),
  n = Inf,
  width = Inf
)

# Validate proposed historical timestamp corrections

historical_timestamp_validation <- historical_timestamp_test |>
  mutate(
    original_eastern_date = as.Date(
      game_date_time,
      tz = "America/New_York"
    ),
    
    corrected_eastern_date = as.Date(
      proposed_timestamp,
      tz = "America/New_York"
    )
  ) |>
  summarise(
    total_games = n(),
    
    corrected_games = sum(
      correction_hours != 0
    ),
    
    missing_timestamps = sum(
      is.na(proposed_timestamp)
    ),
    
    negative_adjustments = sum(
      correction_hours < 0
    ),
    
    excessive_adjustments = sum(
      correction_hours > 3
    ),
    
    eastern_date_changes = sum(
      original_eastern_date !=
        corrected_eastern_date
    ),
    
    early_local_tipoffs = sum(
      proposed_local_hour < 11
    ),
    
    late_local_tipoffs = sum(
      proposed_local_hour >= 23
    )
  )

# Test chronological ordering after proposed corrections

historical_chronology_test <- nba_team_games |>
  filter(season %in% 2006:2008) |>
  left_join(
    historical_timestamp_test |>
      select(game_id, proposed_timestamp),
    by = "game_id",
    relationship = "many-to-one"
  ) |>
  group_by(season, team_id) |>
  arrange(game_date_time, .by_group = TRUE) |>
  mutate(
    proposed_hours_between = as.numeric(
      difftime(
        proposed_timestamp,
        lag(proposed_timestamp),
        units = "hours"
      )
    )
  ) |>
  ungroup()

historical_chronology_validation <-
  historical_chronology_test |>
  summarise(
    team_games = n(),
    
    missing_recovery_hours = sum(
      is.na(proposed_hours_between)
    ),
    
    nonpositive_recovery_hours = sum(
      proposed_hours_between <= 0,
      na.rm = TRUE
    ),
    
    minimum_original_hours = min(
      hours_between_games,
      na.rm = TRUE
    ),
    
    minimum_corrected_hours = min(
      proposed_hours_between,
      na.rm = TRUE
    ),
    
    maximum_recovery_adjustment = max(
      abs(
        proposed_hours_between -
          hours_between_games
      ),
      na.rm = TRUE
    )
  )

print(historical_timestamp_validation, width = Inf)

print(historical_chronology_validation, width = Inf)

# Save proposed historical timestamp corrections

historical_timestamp_corrections <-
  historical_timestamp_test |>
  filter(correction_hours != 0) |>
  transmute(
    season,
    game_id,
    game_date,
    timezone,
    
    original_timestamp = game_date_time,
    
    corrected_timestamp = proposed_timestamp,
    
    correction_hours,
    
    correction_reason =
      "Historical local time encoded as Eastern time",
    
    correction_method =
      "Reinterpret wall-clock time using venue IANA timezone",
    
    verification_status =
      "Systematic rule supported by external spot checks"
  ) |>
  arrange(season, game_id)

stopifnot(
  nrow(historical_timestamp_corrections) == 2228L,
  
  !anyDuplicated(
    historical_timestamp_corrections$game_id
  ),
  
  all(
    historical_timestamp_corrections$correction_hours > 0
  ),
  
  all(
    historical_timestamp_corrections$correction_hours <= 3
  )
)

timestamp_audit_dir <- file.path(
  "results",
  "validation",
  "nba",
  "historical",
  "timestamp_corrections"
)

dir.create(
  timestamp_audit_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

write_csv(
  historical_timestamp_corrections,
  file.path(
    timestamp_audit_dir,
    "historical_timestamp_corrections.csv"
  )
)

print(
  historical_timestamp_corrections |>
    count(season, correction_hours),
  n = Inf
)

print(list.files(timestamp_audit_dir))

# Independently verify representative historical timestamps

external_timestamp_checks <- tribble(
  ~game_date, ~venue_city, ~verified_et,
  "2005-11-02", "Chicago", "20:30:00",
  "2005-11-02", "Denver", "22:30:00",
  "2006-11-01", "Phoenix", "22:30:00",
  "2007-11-20", "Dallas", "20:30:00",
  "2007-11-20", "Denver", "21:00:00"
) |>
  mutate(
    game_date = as.Date(game_date),
    
    verified_timestamp = as.POSIXct(
      paste(game_date, verified_et),
      tz = "America/New_York"
    )
  )

external_timestamp_comparison <- historical_timestamp_test |>
  left_join(
    nba_team_games |>
      distinct(game_id, venue_address_city),
    by = "game_id",
    relationship = "many-to-one"
  ) |>
  inner_join(
    external_timestamp_checks,
    by = c(
      "game_date",
      "venue_address_city" = "venue_city"
    )
  ) |>
  mutate(
    original_error_hours = as.numeric(
      difftime(
        game_date_time,
        verified_timestamp,
        units = "hours"
      )
    ),
    
    corrected_error_hours = as.numeric(
      difftime(
        proposed_timestamp,
        verified_timestamp,
        units = "hours"
      )
    ),
    
    correction_verified =
      corrected_error_hours == 0
  ) |>
  select(
    season,
    game_id,
    game_date,
    venue_address_city,
    timezone,
    game_date_time,
    proposed_timestamp,
    verified_timestamp,
    original_error_hours,
    corrected_error_hours,
    correction_verified
  )

print(
  external_timestamp_comparison,
  n = Inf,
  width = Inf
)

# Construct individual 2020 game corrections

individual_game_corrections <- tribble(
  ~game_id, ~corrected_date, ~corrected_et,
  ~corrected_venue_id, ~corrected_venue_name,
  ~corrected_city, ~corrected_state,
  ~expected_home_score, ~expected_away_score,
  
  401161530L, "2020-02-29", "19:30:00",
  1827L, "State Farm Arena",
  "Atlanta", "GA", 129L, 117L,
  
  401161490L, "2020-02-23", "21:00:00",
  3423L, "Moda Center",
  "Portland", "OR", 107L, 104L,
  
  401161528L, "2020-02-28", "22:30:00",
  1841L, "crypto.com Arena",
  "Los Angeles", "CA", 132L, 103L
) |>
  mutate(
    corrected_date = as.Date(corrected_date),
    
    corrected_timestamp = as.POSIXct(
      paste(corrected_date, corrected_et),
      tz = "America/New_York"
    ),
    
    correction_source = case_when(
      game_id == 401161530L ~
        "https://www.basketball-reference.com/boxscores/202002290ATL.html",
      
      game_id == 401161490L ~
        "https://www.basketball-reference.com/boxscores/202002230POR.html",
      
      game_id == 401161528L ~
        "https://www.basketball-reference.com/boxscores/202002280LAC.html"
    )
  )

individual_correction_comparison <-
  timestamp_source_comparison |>
  filter(
    season == 2020,
    source == "Clean"
  ) |>
  inner_join(
    individual_game_corrections,
    by = "game_id",
    relationship = "one-to-one"
  ) |>
  mutate(
    score_identity_verified =
      home_score == expected_home_score &
      away_score == expected_away_score,
    
    timestamp_adjustment_hours = as.numeric(
      difftime(
        corrected_timestamp,
        game_date_time,
        units = "hours"
      )
    )
  )

print(
  individual_correction_comparison |>
    select(
      game_id,
      home_display_name,
      away_display_name,
      game_date_time,
      corrected_timestamp,
      venue_full_name,
      corrected_venue_name,
      timestamp_adjustment_hours,
      score_identity_verified
    ),
  n = Inf,
  width = Inf
)

print(
  individual_correction_comparison |>
    summarise(
      matched_games = n(),
      
      verified_scores = sum(
        score_identity_verified
      ),
      
      date_corrections = sum(
        game_date != corrected_date
      ),
      
      venue_corrections = sum(
        venue_id != corrected_venue_id
      )
    ),
  width = Inf
)

# Save individual game corrections and verification evidence

individual_correction_audit <-
  individual_correction_comparison |>
  transmute(
    season,
    game_id,
    home_display_name,
    away_display_name,
    
    original_date = game_date,
    corrected_date,
    
    original_timestamp = game_date_time,
    corrected_timestamp,
    
    original_venue_id = venue_id,
    corrected_venue_id,
    
    original_venue_name = venue_full_name,
    corrected_venue_name,
    
    original_city = venue_address_city,
    corrected_city,
    
    original_state = venue_address_state,
    corrected_state,
    
    home_score,
    away_score,
    
    timestamp_adjustment_hours,
    score_identity_verified,
    correction_source,
    
    correction_reason =
      "Incorrect source timestamp and venue assignment"
  )

stopifnot(
  nrow(individual_correction_audit) == 3L,
  
  all(
    individual_correction_audit$score_identity_verified
  ),
  
  all(
    external_timestamp_comparison$correction_verified
  )
)

write_csv(
  individual_correction_audit,
  file.path(
    timestamp_audit_dir,
    "individual_game_corrections.csv"
  )
)

write_csv(
  external_timestamp_comparison,
  file.path(
    timestamp_audit_dir,
    "external_timestamp_verification.csv"
  )
)

write_csv(
  historical_timestamp_validation,
  file.path(
    timestamp_audit_dir,
    "historical_timestamp_validation.csv"
  )
)

write_csv(
  historical_chronology_validation,
  file.path(
    timestamp_audit_dir,
    "historical_chronology_validation.csv"
  )
)

timestamp_correction_inventory <- tibble(
  correction_type = c(
    "Historical timezone encoding",
    "Individual timestamp and venue errors"
  ),
  
  affected_games = c(
    nrow(historical_timestamp_corrections),
    nrow(individual_correction_audit)
  )
)

print(timestamp_correction_inventory, width = Inf)

print(list.files(timestamp_audit_dir))

# Assess database records affected by proposed corrections

historical_correction_ids <-
  historical_timestamp_corrections$game_id

individual_correction_ids <-
  individual_correction_audit$game_id

affected_tables <- c(
  "nba_clean_schedule",
  "nba_clean_team_box",
  "nba_clean_player_box",
  "nba_clean_pbp"
)

correction_impact <- map_dfr(
  affected_tables,
  function(table_name) {
    
    table_columns <- DBI::dbListFields(
      con, table_name
    )
    
    table_data <- tbl(con, table_name)
    
    historical_impact <- table_data |>
      filter(game_id %in% !!historical_correction_ids) |>
      summarise(
        affected_rows = n(),
        affected_games = n_distinct(game_id)
      ) |>
      collect()
    
    individual_impact <- table_data |>
      filter(game_id %in% !!individual_correction_ids) |>
      summarise(
        affected_rows = n(),
        affected_games = n_distinct(game_id)
      ) |>
      collect()
    
    tibble(
      table = table_name,
      
      historical_games =
        historical_impact$affected_games,
      
      historical_rows =
        historical_impact$affected_rows,
      
      individual_games =
        individual_impact$affected_games,
      
      individual_rows =
        individual_impact$affected_rows,
      
      has_game_date =
        "game_date" %in% table_columns,
      
      has_game_timestamp =
        "game_date_time" %in% table_columns,
      
      has_venue_id =
        "venue_id" %in% table_columns,
      
      has_venue_name =
        "venue_full_name" %in% table_columns,
      
      has_venue_city =
        "venue_address_city" %in% table_columns,
      
      has_venue_state =
        "venue_address_state" %in% table_columns
    )
  }
)

print(correction_impact, n = Inf, width = Inf)

# Construct unified database correction table

database_corrections <- bind_rows(
  
  historical_timestamp_corrections |>
    transmute(
      game_id,
      
      original_game_date = as.numeric(game_date),
      
      corrected_game_date = as.numeric(game_date),
      
      original_game_date_time =
        as.numeric(original_timestamp),
      
      corrected_game_date_time =
        as.numeric(corrected_timestamp),
      
      correct_venue = 0L,
      
      corrected_venue_id = NA_integer_,
      corrected_venue_name = NA_character_,
      corrected_city = NA_character_,
      corrected_state = NA_character_
    ),
  
  individual_correction_audit |>
    transmute(
      game_id,
      
      original_game_date =
        as.numeric(original_date),
      
      corrected_game_date =
        as.numeric(corrected_date),
      
      original_game_date_time =
        as.numeric(original_timestamp),
      
      corrected_game_date_time =
        as.numeric(corrected_timestamp),
      
      correct_venue = 1L,
      
      corrected_venue_id,
      corrected_venue_name,
      corrected_city,
      corrected_state
    )
  
) |>
  arrange(game_id)

database_correction_validation <-
  database_corrections |>
  summarise(
    total_corrections = n(),
    
    unique_games = n_distinct(game_id),
    
    duplicate_games = sum(
      duplicated(game_id)
    ),
    
    missing_dates = sum(
      is.na(corrected_game_date)
    ),
    
    missing_timestamps = sum(
      is.na(corrected_game_date_time)
    ),
    
    date_changes = sum(
      original_game_date != corrected_game_date
    ),
    
    timestamp_changes = sum(
      original_game_date_time !=
        corrected_game_date_time
    ),
    
    venue_changes = sum(correct_venue),
    
    incomplete_venue_corrections = sum(
      correct_venue == 1L &
        (
          is.na(corrected_venue_id) |
            is.na(corrected_venue_name) |
            is.na(corrected_city) |
            is.na(corrected_state)
        )
    )
  )

print(database_correction_validation, width = Inf)

# Validate existing database values before correction

database_precheck <- map_dfr(
  affected_tables,
  function(table_name) {
    
    existing_records <- tbl(con, table_name) |>
      filter(game_id %in% !!database_corrections$game_id) |>
      select(
        game_id,
        game_date,
        game_date_time
      ) |>
      group_by(
        game_id,
        game_date,
        game_date_time
      ) |>
      summarise(
        records = n(),
        .groups = "drop"
      ) |>
      collect() |>
      left_join(
        database_corrections,
        by = "game_id",
        relationship = "many-to-one"
      )
    
    existing_records |>
      summarise(
        table = table_name,
        
        affected_games = n_distinct(game_id),
        
        affected_rows = sum(records),
        
        original_date_matches = sum(
          records[
            game_date == original_game_date &
              !is.na(game_date)
          ]
        ),
        
        original_timestamp_matches = sum(
          records[
            abs(
              game_date_time -
                original_game_date_time
            ) < 1e-6 &
              !is.na(game_date_time)
          ]
        ),
        
        unexpected_dates = sum(
          records[
            is.na(game_date) |
              game_date != original_game_date
          ]
        ),
        
        unexpected_timestamps = sum(
          records[
            is.na(game_date_time) |
              abs(
                game_date_time -
                  original_game_date_time
              ) >= 1e-6
          ]
        )
      )
  }
)

print(database_precheck, n = Inf, width = Inf)

# Simulate corrected scheduling chronology

corrected_schedule_test <- nba_team_games |>
  select(
    season,
    game_id,
    team_id,
    team_name,
    game_date,
    game_date_time
  ) |>
  left_join(
    database_corrections |>
      select(
        game_id,
        corrected_game_date,
        corrected_game_date_time
      ),
    by = "game_id",
    relationship = "many-to-one"
  ) |>
  mutate(
    proposed_date = coalesce(
      as.Date(
        corrected_game_date,
        origin = "1970-01-01"
      ),
      game_date
    ),
    
    proposed_timestamp = coalesce(
      as.POSIXct(
        corrected_game_date_time,
        origin = "1970-01-01",
        tz = "America/New_York"
      ),
      game_date_time
    )
  ) |>
  group_by(season, team_id) |>
  arrange(proposed_timestamp, .by_group = TRUE) |>
  mutate(
    proposed_previous_game = lag(game_id),
    
    proposed_rest_days = as.integer(
      proposed_date - lag(proposed_date)
    ) - 1L,
    
    proposed_recovery_hours = as.numeric(
      difftime(
        proposed_timestamp,
        lag(proposed_timestamp),
        units = "hours"
      )
    )
  ) |>
  ungroup()

corrected_same_day_conflicts <-
  corrected_schedule_test |>
  count(season, team_id, proposed_date) |>
  filter(n > 1L)

corrected_chronology_validation <-
  corrected_schedule_test |>
  summarise(
    team_games = n(),
    
    unique_games = n_distinct(game_id),
    
    changed_dates = sum(
      game_date != proposed_date
    ),
    
    changed_timestamps = sum(
      game_date_time != proposed_timestamp
    ),
    
    missing_dates = sum(is.na(proposed_date)),
    
    missing_timestamps = sum(
      is.na(proposed_timestamp)
    ),
    
    same_day_conflicts = nrow(
      corrected_same_day_conflicts
    ),
    
    negative_rest = sum(
      proposed_rest_days < 0,
      na.rm = TRUE
    ),
    
    nonpositive_recovery = sum(
      proposed_recovery_hours <= 0,
      na.rm = TRUE
    ),
    
    missing_recovery = sum(
      is.na(proposed_recovery_hours)
    ),
    
    minimum_recovery_hours = min(
      proposed_recovery_hours,
      na.rm = TRUE
    )
  )

print(corrected_chronology_validation, width = Inf)

print(corrected_same_day_conflicts, n = Inf)

# ============================================================
# Apply validated database corrections transactionally
# ============================================================

DBI::dbWriteTable(
  con,
  "temp_game_corrections",
  database_corrections,
  temporary = TRUE,
  overwrite = TRUE,
  row.names = FALSE
)

database_update_results <- DBI::dbWithTransaction(
  con, {
    
    update_results <- map_dfr(
      affected_tables,
      function(table_name) {
        
        update_sql <- paste0(
          "UPDATE ", table_name, " AS t
           SET
             game_date = c.corrected_game_date,
             game_date_time = c.corrected_game_date_time
           FROM temp_game_corrections AS c
           WHERE t.game_id = c.game_id"
        )
        
        updated_rows <- DBI::dbExecute(
          con,
          update_sql
        )
        
        tibble(
          table = table_name,
          updated_rows = updated_rows
        )
      }
    )
    
    # Correct venue metadata for the three individual games
    
    updated_venue_rows <- DBI::dbExecute(
      con,
      "
      UPDATE nba_clean_schedule AS t
      SET
        venue_id = c.corrected_venue_id,
        venue_full_name = c.corrected_venue_name,
        venue_address_city = c.corrected_city,
        venue_address_state = c.corrected_state
      FROM temp_game_corrections AS c
      WHERE t.game_id = c.game_id
        AND c.correct_venue = 1
      "
    )
    
    # Verify affected record counts
    
    expected_rows <- database_precheck |>
      select(table, affected_rows)
    
    update_results <- update_results |>
      left_join(
        expected_rows,
        by = "table",
        relationship = "one-to-one"
      ) |>
      mutate(
        difference = updated_rows - affected_rows
      )
    
    stopifnot(
      all(update_results$difference == 0),
      updated_venue_rows == 3L
    )
    
    # Verify replacement dates and timestamps
    
    post_update_checks <- map_dfr(
      affected_tables,
      function(table_name) {
        
        validation_sql <- paste0(
          "SELECT
             COUNT(*) AS checked_rows,
             SUM(
               CASE
                 WHEN t.game_date IS NOT c.corrected_game_date
                 THEN 1 ELSE 0
               END
             ) AS date_errors,
             SUM(
               CASE
                 WHEN t.game_date_time IS NOT
                   c.corrected_game_date_time
                 THEN 1 ELSE 0
               END
             ) AS timestamp_errors
           FROM ", table_name, " AS t
           INNER JOIN temp_game_corrections AS c
             ON t.game_id = c.game_id"
        )
        
        DBI::dbGetQuery(con, validation_sql) |>
          mutate(table = table_name, .before = 1)
      }
    )
    
    # Verify corrected venue metadata
    
    venue_errors <- DBI::dbGetQuery(
      con,
      "
      SELECT COUNT(*) AS errors
      FROM nba_clean_schedule AS t
      INNER JOIN temp_game_corrections AS c
        ON t.game_id = c.game_id
      WHERE c.correct_venue = 1
        AND (
          t.venue_id IS NOT c.corrected_venue_id
          OR t.venue_full_name IS NOT c.corrected_venue_name
          OR t.venue_address_city IS NOT c.corrected_city
          OR t.venue_address_state IS NOT c.corrected_state
        )
      "
    )
    
    stopifnot(
      all(post_update_checks$date_errors == 0),
      all(post_update_checks$timestamp_errors == 0),
      venue_errors$errors == 0
    )
    
    list(
      updated_records = update_results,
      timestamp_validation = post_update_checks,
      updated_venues = updated_venue_rows,
      venue_errors = venue_errors
    )
  }
)

DBI::dbRemoveTable(
  con,
  "temp_game_corrections",
  temporary = TRUE
)

print(database_update_results)

message("Database corrections committed successfully.")

# Save permanent database correction reference

correction_reference_path <- file.path(
  "data",
  "processed",
  "reference",
  "nba_game_corrections.csv"
)

write_csv(
  database_corrections,
  correction_reference_path
)

# Save transaction validation reports

write_csv(
  database_update_results$updated_records,
  file.path(
    timestamp_audit_dir,
    "database_update_results.csv"
  )
)

write_csv(
  database_update_results$timestamp_validation,
  file.path(
    timestamp_audit_dir,
    "post_update_timestamp_validation.csv"
  )
)

write_csv(
  database_update_results$venue_errors,
  file.path(
    timestamp_audit_dir,
    "post_update_venue_validation.csv"
  )
)

write_csv(
  corrected_chronology_validation,
  file.path(
    timestamp_audit_dir,
    "corrected_chronology_validation.csv"
  )
)

# Verify permanent correction reference

saved_game_corrections <- read_csv(
  correction_reference_path,
  show_col_types = FALSE
)

correction_storage_validation <- tibble(
  file_exists = file.exists(
    correction_reference_path
  ),
  
  saved_corrections = nrow(
    saved_game_corrections
  ),
  
  unique_games = n_distinct(
    saved_game_corrections$game_id
  ),
  
  venue_corrections = sum(
    saved_game_corrections$correct_venue
  ),
  
  file_size_bytes = file.size(
    correction_reference_path
  )
)

print(correction_storage_validation, width = Inf)

print(list.files(timestamp_audit_dir))

# Test permanent historical game correction function

source("R/preprocessing.R")

correction_test_ids <- database_corrections$game_id

raw_correction_test <- list(
  schedule = tbl(con, "nba_raw_schedule") |>
    filter(game_id %in% !!correction_test_ids) |>
    collect() |>
    restore_datetime(),
  
  team_box = tbl(con, "nba_raw_team_box") |>
    filter(game_id %in% !!correction_test_ids) |>
    collect() |>
    restore_datetime(),
  
  player_box = tbl(con, "nba_raw_player_box") |>
    filter(game_id %in% !!correction_test_ids) |>
    collect() |>
    restore_datetime(),
  
  pbp = tbl(con, "nba_raw_pbp") |>
    filter(game_id %in% !!correction_test_ids) |>
    select(game_id, game_date, game_date_time) |>
    collect() |>
    restore_datetime()
)

# Apply corrections once

corrected_test <- apply_nba_game_corrections(
  raw_correction_test
)

# Apply corrections a second time

corrected_test_twice <- apply_nba_game_corrections(
  corrected_test
)

# Validate correction accuracy and idempotence

preprocessing_correction_validation <- imap_dfr(
  corrected_test,
  function(df, dataset_name) {
    
    comparison <- df |>
      transmute(
        game_id,
        game_date = as.numeric(game_date),
        game_date_time = as.numeric(game_date_time)
      ) |>
      left_join(
        database_corrections,
        by = "game_id",
        relationship = "many-to-one"
      )
    
    tibble(
      dataset = dataset_name,
      
      tested_rows = nrow(df),
      
      row_difference =
        nrow(df) -
        nrow(raw_correction_test[[dataset_name]]),
      
      date_errors = sum(
        is.na(comparison$game_date) |
          comparison$game_date !=
          comparison$corrected_game_date
      ),
      
      timestamp_errors = sum(
        is.na(comparison$game_date_time) |
          comparison$game_date_time !=
          comparison$corrected_game_date_time
      ),
      
      idempotent = identical(
        df,
        corrected_test_twice[[dataset_name]]
      )
    )
  }
)

# Validate corrected venue information

preprocessing_venue_validation <- corrected_test$schedule |>
  inner_join(
    database_corrections |>
      filter(correct_venue == 1L),
    by = "game_id"
  ) |>
  summarise(
    tested_venues = n(),
    
    venue_id_errors = sum(
      venue_id != corrected_venue_id
    ),
    
    venue_name_errors = sum(
      venue_full_name != corrected_venue_name
    ),
    
    city_errors = sum(
      venue_address_city != corrected_city
    ),
    
    state_errors = sum(
      venue_address_state != corrected_state
    )
  )

print(
  preprocessing_correction_validation,
  n = Inf,
  width = Inf
)

print(
  preprocessing_venue_validation,
  width = Inf
)