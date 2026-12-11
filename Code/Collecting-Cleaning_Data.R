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


### Making the dataa for the analysis

MLBComplete <- read.csv("./Data/MLBComplete.csv") %>%
  mutate(
    Payroll_Mil = Payroll / 1000000,
    RD = RS - RA,
    
    Payroll_Group = case_when(
      Payroll_Mil < 180.2 ~ "Below Floor",
      Payroll_Mil <= 258.2 ~ "Within Range",
      Payroll_Mil > 258.2 ~ "Above Cap"
    ),
    
    Payroll_Group = factor(
      Payroll_Group,
      levels = c("Below Floor", "Within Range", "Above Cap")
    )
  )

### Graphs and Representation 

ggplot(
  data = MLBComplete,
  aes(
    x = Payroll_Mil,
    y = Win
  )
) +
  geom_point(
    aes(color = Payroll_Group),
    size = 3
  ) +
  geom_smooth(
    method = "lm",
    color = "black"
  ) +
  labs(
    title = "Connection Btwn Payroll and Total Wins",
    x = "Team Payroll",
    y = "Total Wins",
    color = "Payroll Group"
  ) +
  theme_minimal()


# Comparing payroll and stolen bases

ggplot(
  data = MLBComplete,
  aes(
    x = Payroll_Mil,
    y = SB
  )
) +
  geom_point(
    aes(color = Payroll_Group),
    size = 3
  ) +
  geom_smooth(
    method = "lm",
    color = "black"
  ) +
  labs(
    title = "Connection Btwn Payroll and Stolen Bases",
    x = "Team Payroll",
    y = "Stolen Bases",
    color = "Payroll Group"
  ) +
  theme_minimal()

# Comparing stolen bases and team success

ggplot(
  data = MLBComplete,
  aes(
    x = SB,
    y = Win
  )
) +
  geom_point(
    aes(color = Payroll_Group),
    size = 3
  ) +
  geom_smooth(
    method = "lm",
    color = "black"
  ) +
  labs(
    title = "Connection Btwn Stolen Bases and Wins",
    x = "Stolen Bases",
    y = "Total Wins",
    color = "Payroll Group"
  ) +
  theme_minimal()

#Looking at Run differnetial
ggplot(
  data = MLBComplete,
  aes(
    x = Payroll_Mil,
    y = RD
  )
) +
  geom_point(
    aes(color = Payroll_Group),
    size = 3
  ) +
  geom_smooth(
    method = "lm",
    color = "black"
  ) +
  labs(
    title = "Connection Bten Payroll and Run Differential",
    x = "Team Payroll",
    y = "Run Differential",
    color = "Payroll Group"
  ) +
  theme_minimal()

#look at stolen bases and
#look btwn the hard cap of 258.2 mil and 180.2 million salary floor and group them based on that 
