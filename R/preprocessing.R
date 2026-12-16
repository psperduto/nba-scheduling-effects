# Remove NBA exhibition games using multiple identification rules

remove_nba_exhibitions <- function(datasets) {
  
  exhibition_ids <- datasets$schedule |>
    filter(
      str_detect(
        coalesce(notes_headline, ""),
        regex(
          "all.star|exhibition|rising.stars",
          ignore_case = TRUE
        )
      ) |
        home_id %in% c(111386L, 111387L) |
        away_id %in% c(111386L, 111387L)
    ) |>
    pull(game_id)
  
  map(
    datasets,
    ~ filter(.x, !game_id %in% exhibition_ids)
  )
}

# Handle missing player minutes

clean_player_minutes <- function(player_box) {
  
  player_box |>
    mutate(
      minutes_imputed = is.na(minutes),
      
      minutes = case_when(
        is.na(minutes) & did_not_play ~ 0,
        is.na(minutes) & !active &
          !starter & points == 0 &
          field_goals_attempted == 0 &
          free_throws_attempted == 0 &
          rebounds == 0 &
          assists == 0 &
          steals == 0 &
          blocks == 0 &
          turnovers == 0 &
          fouls == 0 ~ 0,
        TRUE ~ minutes
      ),
      
      minutes_imputed = minutes_imputed & !is.na(minutes)
    )
}


# Handle unavailable betting spreads

clean_betting_spreads <- function(pbp) {
  
  pbp |>
    mutate(
      game_spread = if_else(
        game_spread_available,
        game_spread,
        NA_real_
      ),
      
      home_team_spread = if_else(
        game_spread_available,
        home_team_spread,
        NA_real_
      )
    )
}

preprocess_nba_data <- function(datasets) {
  
  cleaned <- remove_nba_exhibitions(datasets)
  
  cleaned <- correct_nba_timestamps(cleaned)
  
  cleaned <- correct_nba_venues(cleaned)
  
  cleaned <- apply_nba_game_corrections(cleaned)
  
  cleaned <- correct_nba_neutral_sites(cleaned)
  
  cleaned$player_box <- remove_unidentified_players(
    cleaned$player_box
  )
  
  cleaned$player_box <- clean_player_minutes(
    cleaned$player_box
  )
  
  cleaned$player_box <- infer_zero_minutes(cleaned)
  
  cleaned$pbp <- clean_betting_spreads(
    cleaned$pbp
  )
  
  return(cleaned)
}

# Remove player records without identifiable athletes

remove_unidentified_players <- function(player_box) {
  
  player_box |>
    filter(!is.na(athlete_id))
}

# Infer nonparticipation using independent game-duration checks

infer_zero_minutes <- function(datasets, tolerance = 5) {
  
  game_durations <- datasets$schedule |>
    filter(
      status_type_completed == 1L,
      format_regulation_periods == 4,
      status_period >= 4
    ) |>
    select(game_id, status_period) |>
    mutate(
      expected_minutes = 240 + 25 * (status_period - 4)
    )
  
  pbp_durations <- datasets$pbp |>
    group_by(game_id) |>
    summarise(
      pbp_final_period = if (all(is.na(period_number))) {
        NA_real_
      } else {
        max(period_number, na.rm = TRUE)
      },
      .groups = "drop"
    )
  
  eligible_team_games <- datasets$player_box |>
    group_by(game_id, team_id) |>
    summarise(
      recorded_minutes = sum(minutes, na.rm = TRUE),
      .groups = "drop"
    ) |>
    inner_join(game_durations, by = "game_id") |>
    inner_join(pbp_durations, by = "game_id") |>
    filter(
      status_period == pbp_final_period,
      abs(recorded_minutes - expected_minutes) <= tolerance
    ) |>
    transmute(
      game_id,
      team_id,
      accounting_verified = TRUE
    )
  
  datasets$player_box |>
    left_join(
      eligible_team_games,
      by = c("game_id", "team_id")
    ) |>
    mutate(
      minutes_inferred = coalesce(
        is.na(minutes) &
          starter == FALSE &
          is.na(points) &
          is.na(field_goals_attempted) &
          is.na(free_throws_attempted) &
          is.na(rebounds) &
          is.na(assists) &
          is.na(steals) &
          is.na(blocks) &
          is.na(turnovers) &
          is.na(fouls) &
          accounting_verified,
        FALSE
      ),
      
      minutes = if_else(
        minutes_inferred,
        0,
        minutes
      ),
      
      minutes_imputed = minutes_imputed | minutes_inferred
    ) |>
    select(-accounting_verified)
}

# Apply documented historical NBA temporal corrections

correct_nba_timestamps <- function(datasets) {
  
  corrected_date <- as.Date("2020-02-29")
  
  corrected_timestamp <- as.POSIXct(
    "2020-02-29 21:00:00",
    tz = "America/New_York"
  )
  
  map(datasets, function(df) {
    
    if (all(c(
      "game_id",
      "game_date",
      "game_date_time"
    ) %in% names(df))) {
      
      df <- df |>
        mutate(
          game_date = if_else(
            game_id == 401161536L,
            corrected_date,
            game_date
          ),
          
          game_date_time = if_else(
            game_id == 401161536L,
            corrected_timestamp,
            game_date_time
          )
        )
    }
    
    return(df)
  })
}

# Apply documented historical NBA venue corrections

correct_nba_venues <- function(datasets) {
  
  corrections <- tribble(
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
  
  datasets$schedule <- datasets$schedule |>
    rows_patch(
      corrections,
      by = "game_id",
      unmatched = "ignore"
    )
  
  return(datasets)
}

# Apply documented historical neutral-site corrections

correct_nba_neutral_sites <- function(datasets) {
  
  datasets$schedule <- datasets$schedule |>
    mutate(
      neutral_site = case_when(
        
        game_id %in% c(
          310304017L,
          310305017L,
          401468594L,
          401607493L,
          401607494L
        ) ~ TRUE,
        
        season == 2020L &
          venue_id == 4066L &
          game_date >= as.Date("2020-07-30") &
          game_date <= as.Date("2020-10-11") ~ TRUE,
        
        TRUE ~ as.logical(neutral_site)
      )
    )
  
  return(datasets)
}

# Apply documented historical NBA game corrections

apply_nba_game_corrections <- function(
    datasets,
    correction_path = file.path(
      "data",
      "processed",
      "reference",
      "nba_game_corrections.csv"
    )
) {
  
  if (!file.exists(correction_path)) {
    stop("NBA game correction reference is missing.")
  }
  
  corrections <- readr::read_csv(
    correction_path,
    show_col_types = FALSE
  )
  
  stopifnot(
    !anyDuplicated(corrections$game_id),
    all(is.finite(corrections$corrected_game_date)),
    all(is.finite(corrections$corrected_game_date_time))
  )
  
  datasets <- purrr::map(
    datasets,
    function(df) {
      
      if (!all(
        c("game_id", "game_date", "game_date_time") %in%
        names(df)
      )) {
        return(df)
      }
      
      idx <- match(
        df$game_id,
        corrections$game_id
      )
      
      matched <- which(!is.na(idx))
      
      if (length(matched) == 0L) {
        return(df)
      }
      
      df$game_date[matched] <- as.Date(
        corrections$corrected_game_date[idx[matched]],
        origin = "1970-01-01"
      )
      
      df$game_date_time[matched] <- as.POSIXct(
        corrections$corrected_game_date_time[idx[matched]],
        origin = "1970-01-01",
        tz = "America/New_York"
      )
      
      df
    }
  )
  
  venue_corrections <- corrections |>
    filter(correct_venue == 1L) |>
    transmute(
      game_id = as.integer(game_id),
      venue_id = as.integer(corrected_venue_id),
      venue_full_name = corrected_venue_name,
      venue_address_city = corrected_city,
      venue_address_state = corrected_state
    )
  
  datasets$schedule <- datasets$schedule |>
    rows_patch(
      venue_corrections,
      by = "game_id",
      unmatched = "ignore"
    )
  
  # Explicitly replace existing venue values
  
  datasets$schedule <- datasets$schedule |>
    rows_update(
      venue_corrections,
      by = "game_id",
      unmatched = "ignore"
    )
  
  return(datasets)
}