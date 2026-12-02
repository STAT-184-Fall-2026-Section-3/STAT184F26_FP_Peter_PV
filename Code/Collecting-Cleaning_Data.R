library(tidyverse)
library(rvest)
library(httr2)

### MLB Stat Data

RawStatsData <- read_html(x = "https://www.mlb.com/stats/team/runs") %>%
  html_elements(css = "table") %>% 
  html_table()

StatsData <- RawStatsData[[1]]

### MLB Standings Data

RawStandingsData <- read_html(x = "https://www.mlb.com/standings/mlb") %>%
  html_elements(css = "table") %>%
  html_table()

StandingsData <- RawStandingsData[[1]] %>%
  select(
    TEAM, W, L, PCT, RS, RA
  ) %>%
  rename(
    Team = TEAM
  ) %>%
  mutate(
    Team = sub("[zyw]$", "", Team)
  )

### MLB Salary Data

RawSalaryData <- read_html(x = "https://www.fangraphs.com/roster-resource/breakdowns/payroll?season=2026") %>%
  html_elements(css = "table") %>% 
  html_table()

SalaryData <- RawSalaryData[[9]] %>%
  select(
    Team, "Rank Payroll", "2026 Payroll Proj"
  ) %>%
  rename(
    Team_abv = Team,
    Rank = "Rank Payroll",
    Payroll_Mil = "2026 Payroll Proj"
  ) %>%
  mutate(
    Payroll_Mil = parse_number(Payroll_Mil)
  )
