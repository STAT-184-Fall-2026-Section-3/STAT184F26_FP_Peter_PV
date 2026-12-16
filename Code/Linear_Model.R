library(tidyverse)
library(rvest)
library(readxl)
library(ggplot2)
library(scales)
library(knitr)
library(kableExtra)

# Read MLBComplete
MLBComplete <- read.csv("./Data/MLBComplete.csv")

# Create Linear Model, RD and SB
PayrollModel <- lm(Payroll ~ RD + SB, data = MLBComplete)


### Making Model Table

PayrollModelOutput <- summary(PayrollModel)
dimnames(PayrollModelOutput$coefficients)[[1]] <- c("Intercept", "Run Differential", "Stolen Bases")
  
PayrollModelOutput$coefficients %>%
  kable(
    caption = "Predicting Payrolls",
    col.names = c("Coefficient", "Std. Error", "t-value", "p-value"),
    digits = 4
  ) %>%
  kable_styling(
    bootstrap_options = c("hover", "striped")
  ) %>%
  kable_classic()


### Import 2025 Data

# Collect 2025 Stats Data
RawStatsData <- read_html(x = "https://www.mlb.com/stats/team/2025") %>%
  html_elements(css = "table") %>% 
  html_table()

# Clean 2025 Stats Data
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

# Collect 2025 Standings Data
RawStandingsData <- read_html(x = "https://www.mlb.com/standings/mlb/2025") %>%
  html_elements(css = "table") %>%
  html_table()

# Clean 2025 Standings Data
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
MLBComplete2025 <- MLBComplete %>% 
  left_join(
    y = MLB2025_pred,
    by = "Team"
  ) %>%
  left_join(
    y = Payrolls_2025,
    by = "Team"
  ) %>%
  select(
    Team, Payroll_Group, pred, Payroll_2025
  )


### Create Graph
ggplot(
  data = MLBComplete2025,
  mapping = aes(
    x = Payroll_2025,
    y = pred
  )
) + 
  geom_point(
    size = 2,
    aes(color = Payroll_Group)
  ) + 
  geom_smooth(
    method = "lm", 
    color = "slategray",
    formula = y ~ x,
    se = FALSE
  ) +
  geom_abline(
    intercept = 0, 
    slope = 1, 
    color = "red", 
    linetype = "dashed"
  ) +
  scale_x_continuous(
    labels = label_dollar(scale = 1e-6, suffix = "M"),
    limits = c(50000000, 400000000),
    breaks = seq(50000000, 400000000, by = 50000000)
  ) +
  scale_y_continuous(
    labels = label_dollar(scale = 1e-6, suffix = "M"),
    limits = c(50000000, 300000000),
    breaks = seq(50000000, 300000000, by = 50000000)
  ) +
  labs(
    title = "Predicted 2025 MLB Payroll VS Real 2025 MLB Payroll",
    x = "Real 2025 Payroll",
    y = "Predicted 2025 Payroll",
    color = "Payroll Group"
  ) + 
  theme_minimal()
