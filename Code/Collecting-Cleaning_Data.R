library(tidyverse)
library(rvest)

### MLB Stat Data

# Collect Stats Data
RawStatsData <- read_html(x = "https://www.mlb.com/stats/team/runs") %>%
  html_elements(css = "table") %>% 
  html_table()

# Clean Stats Data (Still needs a lot of cleaning)
StatsData <- RawStatsData[[1]]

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
    Team = TEAM
  ) %>%
  mutate( # Removing extra zyw's from team names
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
