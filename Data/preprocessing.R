
#' (`preprocessing.r`) script intended to run from project root
#' 
#' Clean Data/Game_Results.csv --> Data/games.csv


library(dplyr)

games <- read.csv("Data/Game_Results.csv") %>%
  
  # Drop First Four (play-in) games
  filter(round != 0) %>%
  
  filter(score1 != score2) %>%
  mutate(
    game_margin  = score1 - score2,
    w_digit      = score1 %% 10,
    l_digit      = score2 %% 10,
    digit_margin = (w_digit - l_digit) %% 10,
    seed_gap     = abs(seed1 - seed2)
  ) %>%
  select(
    w_seed = seed1, w_team = team1, w_score = score1,
    l_seed = seed2, l_team = team2, l_score = score2,
    game_margin, w_digit, l_digit, digit_margin,
    seed_gap, round, year
  )

# Checks
stopifnot(
  !anyNA(games),
  all(games$game_margin > 0),
  all(games$digit_margin == games$game_margin %% 10),
  all(table(games$year[games$year != 2021]) == 63),   # 63 games per tournament
  sum(games$year == 2021) == 62                       # less Oregon/VCU
)


write.csv(games, "Data/games.csv", row.names = FALSE)


### --- ### --- ### --- ### --- ### --- ### --- ### --- ### --- ### --- ### ---

#' One file per tournament (`yyyy_games.csv`)

dir.create("Data/Year", showWarnings = FALSE)

for (yr in unique(games$year)) {
  write.csv(
    filter(games, year == yr),
    paste0("Data/Year/", yr, "_games.csv"),
    row.names = FALSE
  )
}

### --- ### --- ### --- ### --- ### --- ### --- ### --- ### --- ### --- ### ---

#' One file per round (`64_games.csv`, ... , `2_games.csv`), named by remaining teams


dir.create("Data/Round", showWarnings = FALSE)

for (rd in unique(games$round)) {
  write.csv(
    filter(games, round == rd),
    paste0("Data/Round/", rd, "_games.csv"),
    row.names = FALSE
  )
}