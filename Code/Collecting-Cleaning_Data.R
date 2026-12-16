library(tidyverse)
library(rvest)

### Using BOAST styling guide

### MLB Stat Data

# Collect Stats Data
RawStatsData <- read_html(x = "https://www.mlb.com/stats/team/runs") %>%
  html_elements(css = "table") %>% 
  html_table()

# Clean Stats Data
StatsData <- RawStatsData[[1]] %>%
  rename( # Renaming columns for easier analysis
    Team_Nickname = TEAMTEAM,
    SB = SBSB,
  ) %>% 
  select( # Selecting columns
    Team_Nickname, SB
  ) %>%
  mutate( # Removing numbers from team names
  Team_Nickname = gsub("[0-9]", "", Team_Nickname)
  ) %>% # Arranging alphabetically for easier joining
  arrange(Team_Nickname)

### MLB Standings Data

# Collect Standings Data
RawStandingsData <- read_html(x = "https://www.mlb.com/standings/mlb") %>%
  html_elements(css = "table") %>%
  html_table()

# Clean Standings Data
StandingsData <- RawStandingsData[[1]] %>%
  select( # Select Appropriate Columns
    TEAM, PCT, RS, RA
  ) %>%
  rename( # Rename Team column
    Team = TEAM
  ) %>%
  mutate( 
    # Calculating Run Differential
    RD = RS - RA,
    # Removing extra zyw's from team names
    Team = sub("[zyw]$", "", Team)
  ) %>%
  select( # Remove Unused Columns
    -"RS",
    -"RA"
  )

### MLB Salary Data

# Collect Salary Data
SalaryData <- read.csv("./Data/Payrolls.csv") %>%
  select( # Select Used Columns
    "Team_abv",
    "Payroll"
  )


### MLB Team Names CSV

# Reading CSV
TeamNames <- read.csv("./Data/TeamNames.csv") %>%
  arrange(Team) # Arranging alphabetically for easier joining

### Joining DataFrames

# Creating Complete df
MLBComplete <- TeamNames %>%
  left_join( # Join TeamNames and SalaryData
    y = SalaryData,
    by = "Team_abv"
  ) %>%
  left_join( # Join with StandingsData
    y = StandingsData,
    by = "Team"
  ) %>%
  bind_cols( # Bind with StatsData due to corrupt Team_Nickname col
    StatsData
  ) %>% # Remove Team_Nickname col
  select(
    -"Team_Nickname"
  ) %>% # Added Payroll Groups
  mutate(
    Payroll_Group = case_when(
      Payroll < 180200000 ~ "Below Floor",
      Payroll <= 258200000 ~ "Within Range",
      Payroll > 258200000 ~ "Above Cap"
    ),
    Payroll_Group = factor(
      Payroll_Group,
      levels = c("Below Floor", "Within Range", "Above Cap")
    )
  )

# Saving MLBComplete to Data folder
write.csv(
  MLBComplete, 
  file = "./Data/MLBComplete.csv", 
  row.names = FALSE)
