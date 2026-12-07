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
    Hits = HH,
    HR = HRHR,
    SO = SOSO,
    SB = SBSB,
    AVG = AVGAVG
  ) %>% 
  select( # Selecting columns
    Team_Nickname, Hits, HR, SO, SB, AVG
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
    TEAM, W, L, PCT, RS, RA
  ) %>%
  rename( # Rename Team column
    Team = TEAM,
    Win = W,
    Loss = L
  ) %>%
  mutate( 
    # Calculating Run Differential
    RD = RS - RA,
    # Removing extra zyw's from team names
    Team = sub("[zyw]$", "", Team)
  )

### MLB Salary Data

# Collect Salary Data
RawSalaryData <- read_html(x = "https://www.fangraphs.com/roster-resource/breakdowns/payroll?season=2026") %>%
  html_elements(css = "table") %>% 
  html_table()

# Clean Salary Data
SalaryData <- RawSalaryData[[9]] %>%
  select( # Select Appropriate Columns
    Team, "Rank Payroll", "2026 Payroll Proj"
  ) %>%
  rename( # Rename Columns for easier coding
    Team_abv = Team,
    Rank = "Rank Payroll",
    Payroll_Mil = "2026 Payroll Proj"
  ) %>%
  mutate( # Removing extra characters for later analysis
    Payroll_Mil = parse_number(Payroll_Mil)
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
  select(-"Team_Nickname")

#MAking data for analysis 

# Converting all the columns to a numeric values
MLBComplete <- MLBComplete %>%
  mutate(
    across(
      c(Win, Loss, RS, RA, RD, Hits, HR, SO, SB, AVG),
      as.numeric
    )
  ) %>%
  mutate(
    # Calculating winning percen
    Win_Percentage = Win / (Win + Loss) * 100,
    
    # Looking at the effieceny
    Cost_Per_Win = Payroll_Mil / Win,
    Wins_Per_Mil = Win / Payroll_Mil,
    
    # Dividing teams into three payroll groups
    Payroll_Group = ntile(Payroll_Mil, 3),
    
    Payroll_Group = factor(
      Payroll_Group,
      levels = c(1, 2, 3),
      labels = c("Low", "Medium", "High")
    )
  )

### Graphs and Representation 

ggplot(data = MLBComplete,
       aes(x = Payroll_Mil, y = Win)) +
  geom_point(color = "blue" ,size = 3) +
  geom_smooth(method = "lm", color = "red" ) +
  labs(
    title = "How Realted are the payroll to the wins",
    x = "Team Payroll (Millions $)",
    y = "Total Wins"
  ) +
  theme_minimal()

# Creating boxplot
ggplot(
  data = MLBComplete,
  aes(
    x = Payroll_Group,
    y = Win_Percentage,
    fill = Payroll_Group
  )
) +
  geom_boxplot() +
  labs(
    title = "The Win Percentage by the payroll group",
    x = "Payroll GroupS",
    y = "Win Percentage"
  ) +
  theme_minimal() +
  theme(legend.position = "none")
