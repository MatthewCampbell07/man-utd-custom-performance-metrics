# Man U GW 1 - 8 25/26

# Load required libraries

library(worldfootballR)
library(dplyr)
library(ggplot2)
library(tidyr)
library(lubridate)
library(ggrepel)
library(ggsoccer)
library(plotly)
library(tidyverse)
library(stringr)

# Define the common normalise function once
normalise <- function(x) {
  if (all(is.na(x))) {
    return(rep(NA, length(x)))
  } else if (min(x, na.rm = TRUE) == max(x, na.rm = TRUE)) {
    return(rep(0, length(x)))
  } else {
    return((x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE)))
  }
}

# Define the common offensive weights once
weights_offense <- c(
  PrgP_Passes = 0.25,
  PrgC_Carries.x = 0.2,
  PrgP = 0.1,
  KP = 0.25,
  Final_Third = 0.1,
  PrgR_Receiving = 0.1
)

# Define the common defensive weights once
weights_defense <- c(
  Tkl_Tackles = 0.15,
  TklW_Tackles = 0.2,
  Sh_Blocks = 0.2,
  Blocks_Blocks = 0.1,
  Int = 0.15,
  Clr = 0.1,
  Err = 0.1
)

# ----------------------------------------------------
# 1. Manchester United vs. Arsenal (Home Game)
# ----------------------------------------------------
match_url <- "https://fbref.com/en/matches/643d26fd/Manchester-United-Arsenal-August-17-2025-Premier-League"
HOME_AWAY_TAG <- "Home" # Define the tag

# Scrape and join data
man_ars_summary <- fb_advanced_match_stats(match_url = match_url, stat_type = "summary", team_or_player = "player")
man_ars_passing <- fb_advanced_match_stats(match_url = match_url, stat_type = "passing", team_or_player = "player")
man_ars_possession <- fb_advanced_match_stats(match_url = match_url, stat_type = "possession", team_or_player = "player")
man_ars_defense <- fb_advanced_match_stats(match_url = match_url, stat_type = "defense", team_or_player = "player")

man_ars_data <- man_ars_summary %>%
  left_join(man_ars_passing %>% select(Player, Match_Date, PrgP, KP, Final_Third), by=c("Player", "Match_Date")) %>%
  left_join(man_ars_possession %>% select(Player, Match_Date, Touches_Touches, PrgC_Carries, PrgR_Receiving), by = c("Player", "Match_Date"))

# Filter for Manchester United & ADD HOME/AWAY TAG
man_u_data_ars <- man_ars_data %>%
  filter(Team == "Manchester United") %>%
  mutate(Home_Away = HOME_AWAY_TAG)

# Create the Match Impact Score (Offensive)
man_u_data_ars <- man_u_data_ars %>%
  mutate(
    normalised_PrgP_Passes = normalise(PrgP_Passes),
    normalised_PrgC_Carries.x = normalise(PrgC_Carries.x),
    normalised_PrgP = normalise(PrgP),
    normalised_KP = normalise(KP),
    normalised_Final_Third = normalise(Final_Third),
    normalised_PrgR_Receiving = normalise(PrgR_Receiving)
  ) %>%
  mutate(
    MatchImpactScore = (
      weights_offense["PrgP_Passes"] * normalised_PrgP_Passes +
        weights_offense["PrgC_Carries.x"] * normalised_PrgC_Carries.x +
        weights_offense["PrgP"] * normalised_PrgP +
        weights_offense["KP"] * normalised_KP +
        weights_offense["Final_Third"] * normalised_Final_Third +
        weights_offense["PrgR_Receiving"] * normalised_PrgR_Receiving
    ) * (Min/90) # With Minute Weighting
  )

# Create the Defensive Score

man_u_defense_ars <- man_ars_defense %>%
  filter(Team == "Manchester United") %>%
  mutate(Home_Away = HOME_AWAY_TAG) %>% # ADD HOME/AWAY TAG
  mutate(
    normalised_Tkl_Tackles = normalise(Tkl_Tackles),
    normalised_TklW_Tackles = normalise(TklW_Tackles),
    normalised_Sh_Blocks = normalise(Sh_Blocks),
    normalised_Blocks_Blocks = normalise(Blocks_Blocks),
    normalised_Int = normalise(Int),
    normalised_Clr = normalise(Clr),
    normalised_Err = 1 - normalise(Err)
  ) %>%
  mutate(
    DefensiveScore = (
      weights_defense["Tkl_Tackles"] * normalised_Tkl_Tackles +
        weights_defense["TklW_Tackles"] * normalised_TklW_Tackles +
        weights_defense["Sh_Blocks"] * normalised_Sh_Blocks +
        weights_defense["Blocks_Blocks"] * normalised_Blocks_Blocks +
        weights_defense["Int"] * normalised_Int +
        weights_defense["Clr"] * normalised_Clr -
        weights_defense["Err"] * normalised_Err
    ) * (Min/90) # Add minute weighting to defensive score for consistency
  ) %>%
  select(Player, Match_Date, DefensiveScore, Home_Away)

# ----------------------------------------------------
# 2. Fulham vs. Manchester United (Away Game)

# ----------------------------------------------------
ful_man_match_url <- "https://fbref.com/en/matches/643d26fd/Manchester-United-Arsenal-August-17-2025-Premier-League" # Placeholder - user to update
HOME_AWAY_TAG <- "Away" # Define the tag

# Scrape and join data
ful_man_summary <- fb_advanced_match_stats(match_url = ful_man_match_url, stat_type = "summary", team_or_player = "player")
ful_man_passing <- fb_advanced_match_stats(match_url = ful_man_match_url, stat_type = "passing", team_or_player = "player")
ful_man_possession <- fb_advanced_match_stats(match_url = ful_man_match_url, stat_type = "possession", team_or_player = "player")
ful_man_defense <- fb_advanced_match_stats(match_url = ful_man_match_url, stat_type = "defense", team_or_player = "player")

ful_man_data <- ful_man_summary %>%
  left_join(ful_man_passing %>% select(Player, Match_Date, PrgP, KP, Final_Third), by=c("Player", "Match_Date")) %>%
  left_join(ful_man_possession %>% select(Player, Match_Date, Touches_Touches, PrgC_Carries, PrgR_Receiving), by = c("Player", "Match_Date"))

# Filter for Manchester United & ADD HOME/AWAY TAG
man_u_data_ful <- ful_man_data %>%
  filter(Team == "Manchester United") %>%
  mutate(Home_Away = HOME_AWAY_TAG)

# Create the Match Impact Score (Offensive)
man_u_data_ful <- man_u_data_ful %>%
  mutate(
    normalised_PrgP_Passes = normalise(PrgP_Passes),
    normalised_PrgC_Carries.x = normalise(PrgC_Carries.x),
    normalised_PrgP = normalise(PrgP),
    normalised_KP = normalise(KP),
    normalised_Final_Third = normalise(Final_Third),
    normalised_PrgR_Receiving = normalise(PrgR_Receiving)
  ) %>%
  mutate(
    MatchImpactScore = (
      weights_offense["PrgP_Passes"] * normalised_PrgP_Passes +
        weights_offense["PrgC_Carries.x"] * normalised_PrgC_Carries.x +
        weights_offense["PrgP"] * normalised_PrgP +
        weights_offense["KP"] * normalised_KP +
        weights_offense["Final_Third"] * normalised_Final_Third +
        weights_offense["PrgR_Receiving"] * normalised_PrgR_Receiving
    ) * (Min/90)
  )

# Create the Defensive Score
man_u_defense_ful <- ful_man_defense %>%
  filter(Team == "Manchester United") %>%
  mutate(Home_Away = HOME_AWAY_TAG) %>% # ADD HOME/AWAY TAG
  mutate(
    normalised_Tkl_Tackles = normalise(Tkl_Tackles),
    normalised_TklW_Tackles = normalise(TklW_Tackles),
    normalised_Sh_Blocks = normalise(Sh_Blocks),
    normalised_Blocks_Blocks = normalise(Blocks_Blocks),
    normalised_Int = normalise(Int),
    normalised_Clr = normalise(Clr),
    normalised_Err = 1 - normalise(Err)
  ) %>%
  mutate(
    DefensiveScore = (
      weights_defense["Tkl_Tackles"] * normalised_Tkl_Tackles +
        weights_defense["TklW_Tackles"] * normalised_TklW_Tackles +
        weights_defense["Sh_Blocks"] * normalised_Sh_Blocks +
        weights_defense["Blocks_Blocks"] * normalised_Blocks_Blocks +
        weights_defense["Int"] * normalised_Int +
        weights_defense["Clr"] * normalised_Clr -
        weights_defense["Err"] * normalised_Err
    ) * (Min/90)
  ) %>%
  select(Player, Match_Date, DefensiveScore, Home_Away)

# ----------------------------------------------------
# 3. Manchester United vs. Burnley (Home Game)
# ----------------------------------------------------
match_url <- "https://fbref.com/en/matches/0050df89/Manchester-United-Burnley-August-30-2025-Premier-League"
HOME_AWAY_TAG <- "Home" # Define the tag

# Scrape and join data (Repeated for clarity, following your original pattern)
man_burn_summary <- fb_advanced_match_stats(match_url = match_url, stat_type = "summary", team_or_player = "player")
man_burn_passing <- fb_advanced_match_stats(match_url = match_url, stat_type = "passing", team_or_player = "player")
man_burn_possession <- fb_advanced_match_stats(match_url = match_url, stat_type = "possession", team_or_player = "player")
man_burn_defense <- fb_advanced_match_stats(match_url = match_url, stat_type = "defense", team_or_player = "player")

man_burn_data <- man_burn_summary %>%
  left_join(man_burn_passing %>% select(Player, Match_Date, PrgP, KP, Final_Third), by=c("Player", "Match_Date")) %>%
  left_join(man_burn_possession %>% select(Player, Match_Date, Touches_Touches, PrgC_Carries, PrgR_Receiving), by = c("Player", "Match_Date"))

# Filter for Manchester United & ADD HOME/AWAY TAG
man_u_data_burn <- man_burn_data %>%
  filter(Team == "Manchester United") %>%
  mutate(Home_Away = HOME_AWAY_TAG)

# Create the Match Impact Score (Offensive)
man_u_data_burn <- man_u_data_burn %>%
  mutate(
    normalised_PrgP_Passes = normalise(PrgP_Passes),
    normalised_PrgC_Carries.x = normalise(PrgC_Carries.x),
    normalised_PrgP = normalise(PrgP),
    normalised_KP = normalise(KP),
    normalised_Final_Third = normalise(Final_Third),
    normalised_PrgR_Receiving = normalise(PrgR_Receiving)
  ) %>%
  mutate(
    MatchImpactScore = (
      weights_offense["PrgP_Passes"] * normalised_PrgP_Passes +
        weights_offense["PrgC_Carries.x"] * normalised_PrgC_Carries.x +
        weights_offense["PrgP"] * normalised_PrgP +
        weights_offense["KP"] * normalised_KP +
        weights_offense["Final_Third"] * normalised_Final_Third +
        weights_offense["PrgR_Receiving"] * normalised_PrgR_Receiving
    ) * (Min/90)
  )

# Create the Defensive Score
man_u_defense_burn <- man_burn_defense %>%
  filter(Team == "Manchester United") %>%
  mutate(Home_Away = HOME_AWAY_TAG) %>% # ADD HOME/AWAY TAG
  mutate(
    normalised_Tkl_Tackles = normalise(Tkl_Tackles),
    normalised_TklW_Tackles = normalise(TklW_Tackles),
    normalised_Sh_Blocks = normalise(Sh_Blocks),
    normalised_Blocks_Blocks = normalise(Blocks_Blocks),
    normalised_Int = normalise(Int),
    normalised_Clr = normalise(Clr),
    normalised_Err = 1 - normalise(Err)
  ) %>%
  mutate(
    DefensiveScore = (
      weights_defense["Tkl_Tackles"] * normalised_Tkl_Tackles +
        weights_defense["TklW_Tackles"] * normalised_TklW_Tackles +
        weights_defense["Sh_Blocks"] * normalised_Sh_Blocks +
        weights_defense["Blocks_Blocks"] * normalised_Blocks_Blocks +
        weights_defense["Int"] * normalised_Int +
        weights_defense["Clr"] * normalised_Clr -
        weights_defense["Err"] * normalised_Err
    ) * (Min/90)
  ) %>%
  select(Player, Match_Date, DefensiveScore, Home_Away)

# ----------------------------------------------------
# 4. Man City vs. Man U (Away Game)
# ----------------------------------------------------
match_url <- "https://fbref.com/en/matches/f2b1061a/Manchester-Derby-Manchester-City-Manchester-United-September-14-2025-Premier-League"
HOME_AWAY_TAG <- "Away" # Define the tag

# Scrape and join data
city_man_u_summary <- fb_advanced_match_stats(match_url = match_url, stat_type = "summary", team_or_player = "player")
city_man_u_passing <- fb_advanced_match_stats(match_url = match_url, stat_type = "passing", team_or_player = "player")
city_man_u_possession <- fb_advanced_match_stats(match_url = match_url, stat_type = "possession", team_or_player = "player")
city_man_u_defense <- fb_advanced_match_stats(match_url = match_url, stat_type = "defense", team_or_player = "player")

city_man_u_data <- city_man_u_summary %>%
  left_join(city_man_u_passing %>% select(Player, Match_Date, PrgP, KP, Final_Third), by=c("Player", "Match_Date")) %>%
  left_join(city_man_u_possession %>% select(Player, Match_Date, Touches_Touches, PrgC_Carries, PrgR_Receiving), by = c("Player", "Match_Date"))

# Filter for Manchester United & ADD HOME/AWAY TAG
man_u_data_city <- city_man_u_data %>%
  filter(Team == "Manchester United") %>%
  mutate(Home_Away = HOME_AWAY_TAG)

# Create the Match Impact Score (Offensive)
man_u_data_city <- man_u_data_city %>%
  mutate(
    normalised_PrgP_Passes = normalise(PrgP_Passes),
    normalised_PrgC_Carries.x = normalise(PrgC_Carries.x),
    normalised_PrgP = normalise(PrgP),
    normalised_KP = normalise(KP),
    normalised_Final_Third = normalise(Final_Third),
    normalised_PrgR_Receiving = normalise(PrgR_Receiving)
  ) %>%
  mutate(
    MatchImpactScore = (
      weights_offense["PrgP_Passes"] * normalised_PrgP_Passes +
        weights_offense["PrgC_Carries.x"] * normalised_PrgC_Carries.x +
        weights_offense["PrgP"] * normalised_PrgP +
        weights_offense["KP"] * normalised_KP +
        weights_offense["Final_Third"] * normalised_Final_Third +
        weights_offense["PrgR_Receiving"] * normalised_PrgR_Receiving
    ) * (Min/90)
  )

# Create the Defensive Score
man_u_defense_city <- city_man_u_defense %>%
  filter(Team == "Manchester United") %>%
  mutate(Home_Away = HOME_AWAY_TAG) %>% # ADD HOME/AWAY TAG
  mutate(
    normalised_Tkl_Tackles = normalise(Tkl_Tackles),
    normalised_TklW_Tackles = normalise(TklW_Tackles),
    normalised_Sh_Blocks = normalise(Sh_Blocks),
    normalised_Blocks_Blocks = normalise(Blocks_Blocks),
    normalised_Int = normalise(Int),
    normalised_Clr = normalise(Clr),
    normalised_Err = 1 - normalise(Err)
  ) %>%
  mutate(
    DefensiveScore = (
      weights_defense["Tkl_Tackles"] * normalised_Tkl_Tackles +
        weights_defense["TklW_Tackles"] * normalised_TklW_Tackles +
        weights_defense["Sh_Blocks"] * normalised_Sh_Blocks +
        weights_defense["Blocks_Blocks"] * normalised_Blocks_Blocks +
        weights_defense["Int"] * normalised_Int +
        weights_defense["Clr"] * normalised_Clr -
        weights_defense["Err"] * normalised_Err
    ) * (Min/90)
  ) %>%
  select(Player, Match_Date, DefensiveScore, Home_Away)

# ----------------------------------------------------
# 5. Man U vs. Chelsea (Home Game)
# ----------------------------------------------------
match_url <- "https://fbref.com/en/matches/a562da13/Manchester-United-Chelsea-September-20-2025-Premier-League"
HOME_AWAY_TAG <- "Home" # Define the tag

# Scrape and join data
man_chels_summary <- fb_advanced_match_stats(match_url = match_url, stat_type = "summary", team_or_player = "player")
man_chels_passing <- fb_advanced_match_stats(match_url = match_url, stat_type = "passing", team_or_player = "player")
man_chels_possession <- fb_advanced_match_stats(match_url = match_url, stat_type = "possession", team_or_player = "player")
man_chels_defense <- fb_advanced_match_stats(match_url = match_url, stat_type = "defense", team_or_player = "player")

man_chels_data <- man_chels_summary %>%
  left_join(man_chels_passing %>% select(Player, Match_Date, PrgP, KP, Final_Third), by=c("Player", "Match_Date")) %>%
  left_join(man_chels_possession %>% select(Player, Match_Date, Touches_Touches, PrgC_Carries, PrgR_Receiving), by = c("Player", "Match_Date"))

# Filter for Manchester United & ADD HOME/AWAY TAG
man_u_data_chels <- man_chels_data %>%
  filter(Team == "Manchester United") %>%
  mutate(Home_Away = HOME_AWAY_TAG)

# Create the Match Impact Score (Offensive)
man_u_data_chels <- man_u_data_chels %>%
  mutate(
    normalised_PrgP_Passes = normalise(PrgP_Passes),
    normalised_PrgC_Carries.x = normalise(PrgC_Carries.x),
    normalised_PrgP = normalise(PrgP),
    normalised_KP = normalise(KP),
    normalised_Final_Third = normalise(Final_Third),
    normalised_PrgR_Receiving = normalise(PrgR_Receiving)
  ) %>%
  mutate(
    MatchImpactScore = (
      weights_offense["PrgP_Passes"] * normalised_PrgP_Passes +
        weights_offense["PrgC_Carries.x"] * normalised_PrgC_Carries.x +
        weights_offense["PrgP"] * normalised_PrgP +
        weights_offense["KP"] * normalised_KP +
        weights_offense["Final_Third"] * normalised_Final_Third +
        weights_offense["PrgR_Receiving"] * normalised_PrgR_Receiving
    ) * (Min/90)
  )

# Create the Defensive Score
man_u_defense_chels <- man_chels_defense %>%
  filter(Team == "Manchester United") %>%
  mutate(Home_Away = HOME_AWAY_TAG) %>% # ADD HOME/AWAY TAG
  mutate(
    normalised_Tkl_Tackles = normalise(Tkl_Tackles),
    normalised_TklW_Tackles = normalise(TklW_Tackles),
    normalised_Sh_Blocks = normalise(Sh_Blocks),
    normalised_Blocks_Blocks = normalise(Blocks_Blocks),
    normalised_Int = normalise(Int),
    normalised_Clr = normalise(Clr),
    normalised_Err = 1 - normalise(Err)
  ) %>%
  mutate(
    DefensiveScore = (
      weights_defense["Tkl_Tackles"] * normalised_Tkl_Tackles +
        weights_defense["TklW_Tackles"] * normalised_TklW_Tackles +
        weights_defense["Sh_Blocks"] * normalised_Sh_Blocks +
        weights_defense["Blocks_Blocks"] * normalised_Blocks_Blocks +
        weights_defense["Int"] * normalised_Int +
        weights_defense["Clr"] * normalised_Clr -
        weights_defense["Err"] * normalised_Err
    ) * (Min/90)
  ) %>%
  select(Player, Match_Date, DefensiveScore, Home_Away)

# ----------------------------------------------------
# 6. Brentford vs. Man U (Away Game)
# ----------------------------------------------------
match_url <- "https://fbref.com/en/matches/f96a49ea/Brentford-Manchester-United-September-27-2025-Premier-League"
HOME_AWAY_TAG <- "Away" # Define the tag

# Scrape and join data
brent_man_summary <- fb_advanced_match_stats(match_url = match_url, stat_type = "summary", team_or_player = "player")
brent_man_passing <- fb_advanced_match_stats(match_url = match_url, stat_type = "passing", team_or_player = "player")
brent_man_possession <- fb_advanced_match_stats(match_url = match_url, stat_type = "possession", team_or_player = "player")
brent_man_defense <- fb_advanced_match_stats(match_url = match_url, stat_type = "defense", team_or_player = "player")

brent_man_data <- brent_man_summary %>%
  left_join(brent_man_passing %>% select(Player, Match_Date, PrgP, KP, Final_Third), by=c("Player", "Match_Date")) %>%
  left_join(brent_man_possession %>% select(Player, Match_Date, Touches_Touches, PrgC_Carries, PrgR_Receiving), by = c("Player", "Match_Date"))

# Filter for Manchester United & ADD HOME/AWAY TAG
man_u_data_brent <- brent_man_data %>%
  filter(Team == "Manchester United") %>%
  mutate(Home_Away = HOME_AWAY_TAG)

# Create the Match Impact Score (Offensive)
man_u_data_brent <- man_u_data_brent %>%
  mutate(
    normalised_PrgP_Passes = normalise(PrgP_Passes),
    normalised_PrgC_Carries.x = normalise(PrgC_Carries.x),
    normalised_PrgP = normalise(PrgP),
    normalised_KP = normalise(KP),
    normalised_Final_Third = normalise(Final_Third),
    normalised_PrgR_Receiving = normalise(PrgR_Receiving)
  ) %>%
  mutate(
    MatchImpactScore = (
      weights_offense["PrgP_Passes"] * normalised_PrgP_Passes +
        weights_offense["PrgC_Carries.x"] * normalised_PrgC_Carries.x +
        weights_offense["PrgP"] * normalised_PrgP +
        weights_offense["KP"] * normalised_KP +
        weights_offense["Final_Third"] * normalised_Final_Third +
        weights_offense["PrgR_Receiving"] * normalised_PrgR_Receiving
    ) * (Min/90)
  )

# Create the Defensive Score
man_u_defense_brent <- brent_man_defense %>%
  filter(Team == "Manchester United") %>%
  mutate(Home_Away = HOME_AWAY_TAG) %>% # ADD HOME/AWAY TAG
  mutate(
    normalised_Tkl_Tackles = normalise(Tkl_Tackles),
    normalised_TklW_Tackles = normalise(TklW_Tackles),
    normalised_Sh_Blocks = normalise(Sh_Blocks),
    normalised_Blocks_Blocks = normalise(Blocks_Blocks),
    normalised_Int = normalise(Int),
    normalised_Clr = normalise(Clr),
    normalised_Err = 1 - normalise(Err)
  ) %>%
  mutate(
    DefensiveScore = (
      weights_defense["Tkl_Tackles"] * normalised_Tkl_Tackles +
        weights_defense["TklW_Tackles"] * normalised_TklW_Tackles +
        weights_defense["Sh_Blocks"] * normalised_Sh_Blocks +
        weights_defense["Blocks_Blocks"] * normalised_Blocks_Blocks +
        weights_defense["Int"] * normalised_Int +
        weights_defense["Clr"] * normalised_Clr -
        weights_defense["Err"] * normalised_Err
    ) * (Min/90)
  ) %>%
  select(Player, Match_Date, DefensiveScore, Home_Away)

# ----------------------------------------------------
# 7. Man U vs. Sunderland (Home Game)
# ----------------------------------------------------
match_url <- "https://fbref.com/en/matches/e33ea33d/Manchester-United-Sunderland-October-4-2025-Premier-League"
HOME_AWAY_TAG <- "Home" # Define the tag

# Scrape and join data
man_sun_summary <- fb_advanced_match_stats(match_url = match_url, stat_type = "summary", team_or_player = "player")
man_sun_passing <- fb_advanced_match_stats(match_url = match_url, stat_type = "passing", team_or_player = "player")
man_sun_possession <- fb_advanced_match_stats(match_url = match_url, stat_type = "possession", team_or_player = "player")
man_sun_defense <- fb_advanced_match_stats(match_url = match_url, stat_type = "defense", team_or_player = "player")

man_sun_data <- man_sun_summary %>%
  left_join(man_sun_passing %>% select(Player, Match_Date, PrgP, KP, Final_Third), by=c("Player", "Match_Date")) %>%
  left_join(man_sun_possession %>% select(Player, Match_Date, Touches_Touches, PrgC_Carries, PrgR_Receiving), by = c("Player", "Match_Date"))

# Filter for Manchester United & ADD HOME/AWAY TAG
man_u_data_sun <- man_sun_data %>%
  filter(Team == "Manchester United") %>%
  mutate(Home_Away = HOME_AWAY_TAG)

# Create the Match Impact Score (Offensive)
man_u_data_sun <- man_u_data_sun %>%
  mutate(
    normalised_PrgP_Passes = normalise(PrgP_Passes),
    normalised_PrgC_Carries.x = normalise(PrgC_Carries.x),
    normalised_PrgP = normalise(PrgP),
    normalised_KP = normalise(KP),
    normalised_Final_Third = normalise(Final_Third),
    normalised_PrgR_Receiving = normalise(PrgR_Receiving)
  ) %>%
  mutate(
    MatchImpactScore = (
      weights_offense["PrgP_Passes"] * normalised_PrgP_Passes +
        weights_offense["PrgC_Carries.x"] * normalised_PrgC_Carries.x +
        weights_offense["PrgP"] * normalised_PrgP +
        weights_offense["KP"] * normalised_KP +
        weights_offense["Final_Third"] * normalised_Final_Third +
        weights_offense["PrgR_Receiving"] * normalised_PrgR_Receiving
    ) * (Min/90)
  )

# Create the Defensive Score
man_u_defense_sun <- man_sun_defense %>%
  filter(Team == "Manchester United") %>%
  mutate(Home_Away = HOME_AWAY_TAG) %>% # ADD HOME/AWAY TAG
  mutate(
    normalised_Tkl_Tackles = normalise(Tkl_Tackles),
    normalised_TklW_Tackles = normalise(TklW_Tackles),
    normalised_Sh_Blocks = normalise(Sh_Blocks),
    normalised_Blocks_Blocks = normalise(Blocks_Blocks),
    normalised_Int = normalise(Int),
    normalised_Clr = normalise(Clr),
    normalised_Err = 1 - normalise(Err)
  ) %>%
  mutate(
    DefensiveScore = (
      weights_defense["Tkl_Tackles"] * normalised_Tkl_Tackles +
        weights_defense["TklW_Tackles"] * normalised_TklW_Tackles +
        weights_defense["Sh_Blocks"] * normalised_Sh_Blocks +
        weights_defense["Blocks_Blocks"] * normalised_Blocks_Blocks +
        weights_defense["Int"] * normalised_Int +
        weights_defense["Clr"] * normalised_Clr -
        weights_defense["Err"] * normalised_Err
    ) * (Min/90)
  ) %>%
  select(Player, Match_Date, DefensiveScore, Home_Away)

# ----------------------------------------------------
# FINAL STEP: Create the FULL Database
# ----------------------------------------------------

# Define the necessary columns for the final selection
OFFENSIVE_COLS_TO_KEEP <- c("Player", "Match_Date", "Team", "Opponent", "Home_Away", "Min", "Pos",
                            "PrgP_Passes", "PrgC_Carries.x", "PrgP", "KP", "Final_Third", "PrgR_Receiving",
                            "MatchImpactScore")

# 1. Combine the Offensive Data Frames (Match Impact Score)
man_u_offensive_database <- bind_rows(
  man_u_data_ars,
  man_u_data_ful,
  man_u_data_burn,
  man_u_data_city,
  man_u_data_chels,
  man_u_data_brent,
  man_u_data_sun
) %>%
  # *** CORRECTION HERE: Create the 'Opponent' column dynamically ***
  mutate(
    Opponent = if_else(
      Home_Away == "Home",
      Away_Team, # If Man Utd is Home, the Away_Team is the Opponent
      Home_Team  # If Man Utd is Away, the Home_Team is the Opponent
    )
  ) %>%
  # Now the 'Opponent' column exists, and select() will work without error
  select(all_of(OFFENSIVE_COLS_TO_KEEP))


# 2. Combine the Defensive Data Frames (Defensive Score)
# (No changes needed here as the defensive frames only select common columns)
man_u_defensive_database <- bind_rows(
  man_u_defense_ars,
  man_u_defense_ful,
  man_u_defense_burn,
  man_u_defense_city,
  man_u_defense_chels,
  man_u_defense_brent,
  man_u_defense_sun
)

# 3. Join them into one Master Database
man_u_master_database <- man_u_offensive_database %>%
  left_join(
    man_u_defensive_database,
    by = c("Player", "Match_Date", "Home_Away")
  )

# Final check of the structure
print("--- Manchester United Master Database (First 6 Rows) ---")
print(head(man_u_master_database))

# Man Utd Season Analysis: Averages and Player Trends

# ----------------------------------------------------
# Averages Analysis (Per 90 Minutes)
# ----------------------------------------------------

# Since MatchImpactScore and DefensiveScore are already minute-weighted,
# the correct Per 90 calculation is: (Sum of Weighted Score / Total Minutes) * 90.

# 1. Overall Season Averages (Per 90) - Grouping all positions for a total average
# A minimum of 180 minutes (approx. 2 full games) is set to filter out small sample sizes.
man_u_overall_averages <- man_u_master_database %>%
  group_by(Player) %>%
  summarise(
    Total_Minutes = sum(Min, na.rm = TRUE),
    # Capture the primary position(s) played for context
    Positions_Played = paste(unique(Pos), collapse = ", "),
    # Calculate Per 90 Averages
    Avg_Impact_Score_P90 = (sum(MatchImpactScore, na.rm = TRUE) / Total_Minutes) * 90,
    Avg_Defensive_Score_P90 = (sum(DefensiveScore, na.rm = TRUE) / Total_Minutes) * 90,
    .groups = 'drop'
  ) %>%
  filter(Total_Minutes >= 180) %>%
  arrange(desc(Avg_Impact_Score_P90))

# Print the overall top performers based on Match Impact
print("--- Overall Top Performers (Per 90, Min 270 Mins) ---")
print(head(man_u_overall_averages))

# 2. Home vs. Away Performance Split (Per 90) - Grouping only by Player and Home_Away
# This will consolidate player data even if they played multiple positions in home/away games.
# A minimum of 90 minutes is used for this split analysis.
man_u_home_away_averages <- man_u_master_database %>%
  group_by(Player, Home_Away) %>%
  summarise(
    Total_Minutes_Split = sum(Min, na.rm = TRUE),
    Positions_Played = paste(unique(Pos), collapse = ", "), # Added position context
    # Calculate Per 90 Averages for the split
    Avg_Impact_Score_P90 = (sum(MatchImpactScore, na.rm = TRUE) / Total_Minutes_Split) * 90,
    Avg_Defensive_Score_P90 = (sum(DefensiveScore, na.rm = TRUE) / Total_Minutes_Split) * 90,
    .groups = 'drop'
  ) %>%
  filter(Total_Minutes_Split >= 90) %>%
  arrange(Player, Home_Away)

# Print the Home vs. Away split data
print("--- Home vs. Away Averages (Per 90, Min 90 Mins in Split) ---")
print(head(man_u_home_away_averages))

# --- Find the Top Defensive Player for Individual Plotting ---
top_defender <- man_u_overall_averages %>%
  arrange(desc(Avg_Defensive_Score_P90)) %>%
  slice_head(n = 1) %>%
  pull(Player)

print(paste("The player with the highest overall Defensive Score (P90) is:", top_defender))

# ----------------------------------------------------
# 3. Individual Player Trend Plots (Goals #3 & #7)
# ----------------------------------------------------

# Data Preparation for Line Graph: Assign sequential match number and convert date
individual_plot_data <- man_u_master_database %>%
  mutate(Match_Date = ymd(Match_Date)) %>%
  arrange(Match_Date) %>%
  # Use Match_Date to assign the sequential match number
  group_by(Player) %>%
  mutate(Match_Number = row_number()) %>%
  ungroup()

# Plot 3a: Bruno Fernandes (Highest MIS) Trend
bruno_mis_plot <- ggplot(
  individual_plot_data %>% filter(Player == "Bruno Fernandes", Min > 0),
  aes(x = Match_Number, y = MatchImpactScore, group = 1, color = Home_Away)
) +
  geom_line(linewidth = 1.2, color = "#DA291C") + # Consistent red line
  geom_point(size = 4, aes(shape = Home_Away)) + # Home/Away identifiable by shape
  geom_text_repel(aes(label = Opponent),
                  box.padding = 0.8, segment.color = 'grey50', size = 3.5) +
  scale_shape_manual(values = c("Home" = 19, "Away" = 17)) + # Circle for Home, Triangle for Away
  labs(
    title = "Bruno Fernandes: Match Impact Score Trend",
    subtitle = "Performance in each game, highlighting Home/Away context.",
    x = "Match Number in Season",
    y = "Match Impact Score (Minute-Weighted)",
    caption = "Data Source: FBref via worldfootballR"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 16, color = "#DA291C"), legend.position = "bottom")

print(bruno_mis_plot)

# Plot 3b: Top Defender Trend (Goal #7)
top_defender_ds_plot <- ggplot(
  individual_plot_data %>% filter(Player == top_defender, Min > 0),
  aes(x = Match_Number, y = DefensiveScore, group = 1, color = Home_Away)
) +
  geom_line(linewidth = 1.2, color = "#007BA7") + # Consistent blue line for defense
  geom_point(size = 4, aes(shape = Home_Away)) + # Home/Away identifiable by shape
  geom_text_repel(aes(label = Opponent),
                  box.padding = 0.8, segment.color = 'grey50', size = 3.5) +
  scale_shape_manual(values = c("Home" = 19, "Away" = 17)) +
  labs(
    title = paste0(top_defender, ": Defensive Score Trend"),
    subtitle = "Performance in each game, highlighting Home/Away context. Did not play against Burnley",
    x = "Match Number in Season",
    y = "Defensive Score (Minute-Weighted)",
    caption = "Data Source: FBref via worldfootballR"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 16, color = "#007BA7"), legend.position = "bottom")

print(top_defender_ds_plot)

# ----------------------------------------------------
# 3.5 Data Preparation for Ranking Plots
# ----------------------------------------------------

# A. Data Consolidation (Merging Overall and Split Averages into Long Format)
man_u_home_away_consolidated <- man_u_master_database %>%
  group_by(Player, Home_Away) %>%
  summarise(
    Total_Minutes_Split = sum(Min, na.rm = TRUE),
    Impact = (sum(MatchImpactScore, na.rm = TRUE) / Total_Minutes_Split) * 90,
    Defensive = (sum(DefensiveScore, na.rm = TRUE) / Total_Minutes_Split) * 90,
    .groups = 'drop'
  ) %>%
  # Filter only the players who met the overall 270 min threshold
  filter(Player %in% man_u_overall_averages$Player, Total_Minutes_Split >= 90) %>%
  select(Player, Split = Home_Away, Impact, Defensive)

# Prepare overall averages for binding
overall_for_bind <- man_u_overall_averages %>%
  select(Player, Impact = Avg_Impact_Score_P90, Defensive = Avg_Defensive_Score_P90) %>%
  mutate(Split = "Total")

# Combine all into one data frame and reshape for plotting
man_u_plot_averages <- bind_rows(overall_for_bind, man_u_home_away_consolidated) %>%
  pivot_longer(
    cols = c(Impact, Defensive),
    names_to = "Score_Type",
    values_to = "Score_P90"
  ) %>%
  # Reorder factors for consistent plotting
  mutate(
    Split = factor(Split, levels = c("Total", "Home", "Away")),
    Score_Type = factor(Score_Type, levels = c("Impact", "Defensive"), labels = c("Match Impact Score", "Defensive Score"))
  )

# Define the definitive player order vectors based on Total Score (Descending)

# 1. Match Impact Score Order
mis_order <- man_u_plot_averages %>%
  filter(Score_Type == "Match Impact Score", Split == "Total") %>%
  arrange(desc(Score_P90)) %>%
  pull(Player)

# 2. Defensive Score Order
ds_order <- man_u_plot_averages %>%
  filter(Score_Type == "Defensive Score", Split == "Total") %>%
  arrange(desc(Score_P90)) %>%
  pull(Player)

# ----------------------------------------------------
# 4. Player Ranking Dot Plots (Goals #2 & #6)
# ----------------------------------------------------

# Plot 4a: Player Ranking by Match Impact Score (Goal #2)
player_mis_ranking_plot <- man_u_plot_averages %>%
  filter(Score_Type == "Match Impact Score") %>%
  # --- FIXED REORDERING LOGIC: Reverse the descending order vector to place top score at the top of the y-axis ---
  mutate(Player = factor(Player, levels = rev(mis_order))) %>%
  ggplot(aes(x = Score_P90, y = Player, color = Split)) +
  geom_segment(aes(x = 0, xend = Score_P90, y = Player, yend = Player),
               color = "grey", linewidth = 0.5) +
  geom_point(size = 4.5) +
  scale_color_manual(values = c("Total" = "#000000", "Home" = "#DA291C", "Away" = "#6C757D")) + # Black, Red, Grey
  labs(
    title = "Player Match Impact Score Ranking",
    subtitle = "Ranked by Total Score (P90, Descending), showing Home/Away variation.",
    x = "Average Match Impact Score Per 90 Minutes",
    y = NULL, color = "Score Split"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 16), legend.position = "top")

print(player_mis_ranking_plot)

# Plot 4b: Player Ranking by Defensive Score (Goal #6)
player_ds_ranking_plot <- man_u_plot_averages %>%
  filter(Score_Type == "Defensive Score") %>%
  # --- FIXED REORDERING LOGIC: Reverse the descending order vector to place top score at the top of the y-axis ---
  mutate(Player = factor(Player, levels = rev(ds_order))) %>%
  ggplot(aes(x = Score_P90, y = Player, color = Split)) +
  geom_segment(aes(x = 0, xend = Score_P90, y = Player, yend = Player),
               color = "grey", linewidth = 0.5) +
  geom_point(size = 4.5) +
  scale_color_manual(values = c("Total" = "#000000", "Home" = "#007BA7", "Away" = "#6C757D")) + # Black, Blue, Grey
  labs(
    title = "Player Defensive Score Ranking",
    subtitle = "Ranked by Total Score (P90, Descending), showing Home/Away variation.",
    x = "Average Defensive Score Per 90 Minutes",
    y = NULL, color = "Score Split"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 16), legend.position = "top")

print(player_ds_ranking_plot)

# ----------------------------------------------------
# 5. Team Total Trend Line Graphs (Goals #1 & #5)
# ----------------------------------------------------

# Data (team_performance_data) is already aggregated in previous steps.

# Plot 5a: Team Total MIS Trend (Goal #1)
team_mis_trend_plot <- ggplot(
  team_performance_data,
  aes(x = Match_Number, y = Total_Team_Impact, group = 1)
) +
  # Line and points colored by Home/Away
  geom_line(color = "#DA291C", linewidth = 1) +
  geom_point(aes(color = Home_Away, shape = Home_Away), size = 5) +
  
  scale_color_manual(values = c("Home" = "#DA291C", "Away" = "#6C757D")) +
  scale_shape_manual(values = c("Home" = 19, "Away" = 17)) +
  
  # Label X-axis points with Opponent/Location
  geom_text_repel(aes(label = paste0(Opponent, " (", Home_Away, ")")),
                  box.padding = 0.8, segment.color = 'grey50', size = 3.5, nudge_y = 0.05) +
  
  labs(
    title = "Manchester United Offensive Impact Trend",
    subtitle = "Total Match Impact Score Per Game, showing Home/Away splits.",
    x = "Match Number in Season",
    y = "Total Team Offensive Score (Sum of Player Scores)",
    color = "Location", shape = "Location"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 16, color = "#DA291C"), legend.position = "bottom")

print(team_mis_trend_plot)

# Plot 5b: Team Total Defensive Score Trend (Goal #5)
team_ds_trend_plot <- ggplot(
  team_performance_data,
  aes(x = Match_Number, y = Total_Team_Defense, group = 1)
) +
  # Line and points colored by Home/Away
  geom_line(color = "#007BA7", linewidth = 1) +
  geom_point(aes(color = Home_Away, shape = Home_Away), size = 5) +
  
  scale_color_manual(values = c("Home" = "#DA291C", "Away" = "#6C757D")) + # Use red/grey colors for consistency in Home/Away visual identity
  scale_shape_manual(values = c("Home" = 19, "Away" = 17)) +
  
  # Label X-axis points with Opponent/Location
  geom_text_repel(aes(label = paste0(Opponent, " (", Home_Away, ")")),
                  box.padding = 0.8, segment.color = 'grey50', size = 3.5, nudge_y = 0.05) +
  
  labs(
    title = "Manchester United Defensive Score Trend",
    subtitle = "Total Defensive Score Per Game, showing Home/Away splits.",
    x = "Match Number in Season",
    y = "Total Team Defensive Score (Sum of Player Scores)",
    color = "Location", shape = "Location"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 16, color = "#007BA7"), legend.position = "bottom")

print(team_ds_trend_plot)

# To save all plots for portfolio:
ggsave("man_utd_team_mis_trend.png", team_mis_trend_plot, width = 12, height = 7)
ggsave("man_utd_team_ds_trend.png", team_ds_trend_plot, width = 12, height = 7)
ggsave("man_utd_mis_ranking.png", player_mis_ranking_plot, width = 10, height = 7)
ggsave("man_utd_ds_ranking.png", player_ds_ranking_plot, width = 10, height = 7)
ggsave("man_utd_bruno_trend.png", bruno_mis_plot, width = 10, height = 6)
ggsave("man_utd_defender_trend.png", top_defender_ds_plot, width = 10, height = 6)
