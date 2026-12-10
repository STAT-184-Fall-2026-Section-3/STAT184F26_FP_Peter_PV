library(tidyverse)
library(rvest)
library(readxl)

# Read MLBComplete
MLBComplete <- read.csv("./Data/MLBComplete.csv")

# Create Linear Model, RD and SB chosen as only two where p-value < .05
PayrollModel <- lm(Payroll ~ RD + SB, data = MLBComplete)
summary(PayrollModel)

### Import 2025 Data

# Collect Stats Data
RawStatsData <- read_html(x = "https://www.mlb.com/stats/team/2025") %>%
  html_elements(css = "table") %>% 
  html_table()

# Clean Stats Data
StatsData <- RawStatsData[[1]] %>%
  rename( # Renaming columns for easier analysis
    Team_Nickname = TEAMTEAM,
    SB = SBSB
  ) %>% 
  select( # Selecting columns
    Team_Nickname, SB
  ) %>%
  mutate( # Removing numbers from team names
    Team_Nickname = gsub("[0-9]", "", Team_Nickname)
  ) %>% # Arranging alphabetically for easier joining
  arrange(Team_Nickname)

# Collect Standings Data
RawStandingsData <- read_html(x = "https://www.mlb.com/standings/mlb/2025") %>%
  html_elements(css = "table") %>%
  html_table()

# Clean Standings Data
StandingsData <- RawStandingsData[[1]] %>%
  select( # Select Appropriate Columns
    TEAM, RS, RA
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
  select(
    -"RS", -"RA"
  )

# Reading CSV
TeamNames <- read.csv("./Data/TeamNames.csv") %>%
  arrange(Team) # Arranging alphabetically for easier joining

# Creating Complete df
MLB2025 <- TeamNames %>%
  left_join( # Join with StandingsData
    y = StandingsData,
    by = "Team"
  ) %>%
  bind_cols( # Bind with StatsData due to corrupt Team_Nickname col
    StatsData
  ) %>% # Remove Team_Nickname col
  select(-"Team_Nickname")

### 2025 Payroll Predictions

# Create Predictions
MLB2025_pred <- MLB2025 %>%
  mutate(pred = predict(PayrollModel, newdata = MLB2025))

# Read 2025 Payrolls
Payrolls_2025 <- read_excel("./Data/MLB2025Payroll.xlsx")

# Combine Data Frames
MLBComplete2025 <- MLB2025_pred %>%
  left_join(
    y = Payrolls_2025,
    by = "Team"
  ) %>%
  select(
    Team, pred, Payroll_2025
  )
