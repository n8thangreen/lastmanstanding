#

library(tidyverse)

# data

library(understatr)

# Pull the current season's results (2025/26)
# Note: In understatr, you use the START year of the season
# epl_results <- understatr::get_league_teams_stats(league_name = "EPL", year = 2025) ##ERROR

# --- 1. YOUR HISTORY & UPCOMING FIXTURES ---
# IMPORTANT: Ensure these names match your CSV 'Team' column exactly
used_teams <- c("Manchester City") 

future_schedule <- data.frame(
  Week = rep(20:23, each = 10),
  Home = c(
    # MW 20
    "Aston Villa", "Brighton & Hove Albion", "Wolverhampton Wanderers", "Bournemouth", "Leeds United", 
    "Fulham", "Tottenham Hotspur", "Everton", "Newcastle United", "Manchester City",
    # MW 21
    "West Ham United", "Crystal Palace", "Fulham", "Brentford", "Bournemouth", 
    "Manchester City", "Everton", "Burnley", "Newcastle United", "Arsenal",
    # MW 22
    "Manchester United", "Sunderland", "Chelsea", "Liverpool", "Tottenham Hotspur", 
    "Leeds United", "Nottingham Forest", "Wolverhampton Wanderers", "Aston Villa", "Brighton & Hove Albion",
    # MW 23
    "West Ham United", "Fulham", "Burnley", "Manchester City", "Bournemouth", 
    "Crystal Palace", "Arsenal", "Brentford", "Newcastle United", "Everton"
  ),
  Away = c(
    # MW 20
    "Nottingham Forest", "Burnley", "West Ham United", "Arsenal", "Manchester United", 
    "Liverpool", "Sunderland", "Brentford", "Crystal Palace", "Chelsea",
    # MW 21
    "Nottingham Forest", "Aston Villa", "Chelsea", "Sunderland", "Tottenham Hotspur", 
    "Brighton & Hove Albion", "Wolverhampton Wanderers", "Manchester United", "Leeds United", "Liverpool",
    # MW 22
    "Manchester City", "Crystal Palace", "Brentford", "Burnley", "West Ham United", 
    "Fulham", "Arsenal", "Newcastle United", "Everton", "Bournemouth",
    # MW 23
    "Sunderland", "Brighton & Hove Albion", "Tottenham Hotspur", "Wolverhampton Wanderers", "Liverpool", 
    "Chelsea", "Manchester United", "Nottingham Forest", "Aston Villa", "Leeds United"
  ),
  stringsAsFactors = FALSE
)

# --- 2. LOAD & CLEAN KAGGLE DATA ---
# Fix: Use forward slashes in path
epl_table_kaggle <- read.csv("C:/Users/n8tha/Downloads/archive/premier_league_table_17.csv", stringsAsFactors = FALSE)

# Fix: Standardize names if your CSV uses different naming conventions than your schedule
# Example: epl_table_kaggle$Team <- str_replace(epl_table_kaggle$Team, "Man City", "Manchester City")

calculate_form_score <- function(form_str) {
  if (is.na(form_str) || form_str == "") return(0.5)
  chars <- strsplit(form_str, "")[[1]]
  score <- sum(sapply(chars, function(x) case_when(x == "W" ~ 3, x == "D" ~ 1, TRUE ~ 0)))
  return(score / (length(chars) * 3)) # Normalized 0 to 1
}

strength_table <- epl_table_kaggle %>%
  mutate(
    Base_Strength = Points + (Goal.Difference * 0.5),
    Form_Factor = sapply(Form, calculate_form_score),
    Strength_Score = round(Base_Strength + (Form_Factor * 5), 2)
  ) |> 
  mutate(Team = ifelse(Team == "AFC Bournemouth", "Bournemouth", Team))

# --- 3. THE PREDICTION ENGINE ---
analyze_picks <- function(current_week_num) {
  
  this_week <- future_schedule %>% 
    filter(Week == current_week_num) %>%
    filter(!Home %in% used_teams & !Away %in% used_teams)
  
  # Identify teams to save for easy fixtures in the next 2 weeks
  banker_opponents <- c("Burnley", "Wolverhampton Wanderers", "West Ham United")
  
  save_for_later <- future_schedule %>%
    filter(Week > current_week_num & Week <= current_week_num + 2) %>%
    filter(Away %in% banker_opponents) %>%
    pull(Home) %>% unique()
  
  results <- this_week %>%
    left_join(strength_table %>% select(Team, H_Str = Strength_Score), by = c("Home" = "Team")) %>%
    left_join(strength_table %>% select(Team, A_Str = Strength_Score), by = c("Away" = "Team")) %>%
    mutate(
      # plogis converts log-odds to probability
      Win_Prob = plogis((H_Str + 3 - A_Str) / 10), 
      Is_Banker_Later = ifelse(Home %in% save_for_later, "YES (Save Them)", "No"),
      # Apply penalty to Pick_Priority if we should save the team
      Pick_Priority = Win_Prob - (ifelse(Is_Banker_Later == "YES (Save Them)", 0.15, 0))
    ) %>%
    arrange(desc(Pick_Priority))
  
  return(results)
}

# --- RUN ---
mw20_suggestions <- analyze_picks(20)
print(mw20_suggestions %>% select(Home, Away, Win_Prob, Is_Banker_Later, Pick_Priority))
