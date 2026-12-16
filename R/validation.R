# Validate candidate primary keys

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


# Validate foreign key relationships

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

# Assess variable-level missingness

assess_missingness <- function(df) {
  
  tibble(
    variable = names(df),
    total_rows = nrow(df),
    missing_n = map_int(df, ~ sum(is.na(.x))),
    missing_pct = 100 * missing_n / total_rows
  ) |>
    arrange(desc(missing_pct))
}

# Validate the primary keys of NBA datasets

validate_nba_keys <- function(datasets) {
  
  candidate_keys <- list(
    schedule = "game_id",
    team_box = c("game_id", "team_id"),
    player_box = c("game_id", "team_id", "athlete_id"),
    pbp = c("game_id", "id")
  )
  
  imap_dfr(
    datasets,
    function(df, name) {
      validate_key(df, candidate_keys[[name]]) |>
        mutate(dataset = name, .before = 1)
    }
  )
}

# Validate NBA relational integrity

validate_nba_relationships <- function(datasets) {
  
  schedule_teams <- datasets$schedule |>
    select(game_id, home_id, away_id) |>
    pivot_longer(
      cols = c(home_id, away_id),
      values_to = "team_id"
    ) |>
    select(game_id, team_id)
  
  bind_rows(
    validate_foreign_key(
      datasets$team_box,
      schedule_teams,
      c("game_id", "team_id")
    ) |> mutate(relationship = "Team -> Schedule"),
    
    validate_foreign_key(
      datasets$player_box,
      schedule_teams,
      c("game_id", "team_id")
    ) |> mutate(relationship = "Player -> Schedule"),
    
    validate_foreign_key(
      datasets$player_box,
      datasets$team_box,
      c("game_id", "team_id")
    ) |> mutate(relationship = "Player -> Team"),
    
    validate_foreign_key(
      datasets$pbp,
      datasets$schedule,
      "game_id"
    ) |> mutate(relationship = "PBP -> Schedule")
    
  ) |>
    select(relationship, everything())
}

# Generate comprehensive structural validation report

validate_nba_data <- function(datasets) {
  
  list(
    
    dimensions = imap_dfr(
      datasets,
      ~ tibble(
        dataset = .y,
        rows = nrow(.x),
        columns = ncol(.x)
      )
    ),
    
    primary_keys = validate_nba_keys(datasets),
    
    foreign_keys = validate_nba_relationships(datasets),
    
    game_coverage = validate_game_coverage(datasets),
    
    missingness = imap_dfr(
      datasets,
      ~ assess_missingness(.x) |>
        mutate(dataset = .y, .before = 1)
    )
    
  )
}

# Apply stage-specific validation requirements

validation_passed <- function(report, stage = "clean") {
  
  critical_relationships <- report$foreign_keys |>
    filter(relationship != "Player -> Team")
  
  key_checks <- report$primary_keys
  
  if (stage == "raw") {
    key_checks <- key_checks |>
      filter(dataset != "player_box")
  }
  
  all(
    report$dimensions$rows > 0,
    report$primary_keys$duplicate_keys == 0,
    key_checks$missing_keys == 0,
    critical_relationships$orphan_rows == 0,
    report$game_coverage$unexpected_games == 0
  )
}

# Validate completed game coverage across datasets

validate_game_coverage <- function(datasets) {
  
  completed_ids <- datasets$schedule |>
    filter(status_type_completed) |>
    distinct(game_id)
  
  imap_dfr(
    datasets[c("team_box", "player_box", "pbp")],
    function(df, name) {
      
      observed_ids <- df |>
        distinct(game_id)
      
      tibble(
        dataset = name,
        expected_games = nrow(completed_ids),
        observed_games = nrow(observed_ids),
        missing_games = nrow(
          anti_join(completed_ids, observed_ids,
                    by = "game_id")
        ),
        unexpected_games = nrow(
          anti_join(observed_ids, completed_ids,
                    by = "game_id")
        )
      )
    }
  )
}

# Save season-specific data quality reports

save_validation_report <- function(
    report, season, stage = "raw"
) {
  
  report_dir <- file.path(
    "results", "validation", "nba", season, stage
  )
  
  dir.create(
    report_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  iwalk(
    report,
    function(df, name) {
      readr::write_csv(
        df,
        file.path(report_dir, paste0(name, ".csv"))
      )
    }
  )
}