# ==============================================================================
# preprocessing.R
#
# Cleans the raw tournament results and builds every dataset used in the study.
# Run from the project root.
#
# Input:   Data/Game_Results.csv
# Output:  Data/games.csv
#          Data/Year/yyyy_games.csv    one file per tournament
#          Data/Round/rr_games.csv     one file per round, named by teams left
# ==============================================================================

library(dplyr)


# Score corrections ------------------------------------------------------------

# Found by checking every game against a second source
corrections <- tribble(
  ~year, ~round, ~team1,          ~score1, ~score2,
  1992,     16, "Duke",               81,      69,   # was 81-68
  1996,     64, "Virginia Tech",      61,      48,   # was 61-49
  1996,     32, "Georgetown",         73,      62,   # was 75-65
  2001,     64, "Stanford",           89,      60,   # was 88-60
  2003,     32, "Duke",               86,      60    # was 68-60
)


# Clean games ------------------------------------------------------------------

games <- read.csv("Data/Game_Results.csv") %>%
  
  # Apply score corrections
  rows_update(corrections, by = c("year", "round", "team1")) %>%
  
  # Drop First Four (play-in) games
  filter(round != 0) %>%
  
  # Drop 2021 Oregon/VCU (no contest, recorded as 0-0)
  filter(score1 != score2) %>%
  
  # Add margins, digits, and seed gap
  mutate(
    game_margin  = score1 - score2,
    w_digit      = score1 %% 10,
    l_digit      = score2 %% 10,
    digit_margin = (w_digit - l_digit) %% 10,
    seed_gap     = abs(seed1 - seed2)
  ) %>%
  
  # Rename and order columns
  select(
    w_seed = seed1, w_team = team1, w_score = score1,
    l_seed = seed2, l_team = team2, l_score = score2,
    game_margin, w_digit, l_digit, digit_margin,
    seed_gap, round, year
  )


# Checks -----------------------------------------------------------------------

stopifnot(
  !anyNA(games),
  all(games$game_margin > 0),
  all(games$digit_margin == games$game_margin %% 10),
  all(table(games$year[games$year != 2021]) == 63),   # 63 games per tournament
  sum(games$year == 2021) == 62                       # less Oregon/VCU
)

# Every winner should appear in the next round with the same seed
winners <- games %>%
  filter(round > 2) %>%
  transmute(year, round = round / 2, team = w_team, seed = w_seed)

teams <- bind_rows(
  games %>% transmute(year, round, team = w_team, seed = w_seed),
  games %>% transmute(year, round, team = l_team, seed = l_seed)
)

unmatched <- anti_join(winners, teams, by = c("year", "round", "team", "seed"))

stopifnot(nrow(unmatched) == 0)


# Write games.csv --------------------------------------------------------------

write.csv(games, "Data/games.csv", row.names = FALSE)


# Write one file per tournament ------------------------------------------------

dir.create("Data/Year", showWarnings = FALSE)

for (yr in unique(games$year)) {
  write.csv(
    filter(games, year == yr),
    paste0("Data/Year/", yr, "_games.csv"),
    row.names = FALSE
  )
}


# Write one file per round -----------------------------------------------------

dir.create("Data/Round", showWarnings = FALSE)

for (rd in unique(games$round)) {
  write.csv(
    filter(games, round == rd),
    paste0("Data/Round/", rd, "_games.csv"),
    row.names = FALSE
  )
}