library(tidyverse)
library(ggplot2)
library(scales)

### Making the data for the analysis

MLBComplete <- read.csv("./Data/MLBComplete.csv") %>%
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

### Graphs and Representation 

ggplot(
  data = MLBComplete,
  aes(
    x = Payroll,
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
  scale_x_continuous(
    labels = label_dollar(scale = 1e-6, suffix = "M"),
    breaks = seq(0, 350000000, by = 50000000)
  ) +
  theme_minimal()


# Comparing payroll and stolen bases

ggplot(
  data = MLBComplete,
  aes(
    x = Payroll,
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
  scale_x_continuous(
    labels = label_dollar(scale = 1e-6, suffix = "M"),
    breaks = seq(0, 350000000, by = 50000000)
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
    x = Payroll,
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
  scale_x_continuous(
    labels = label_dollar(scale = 1e-6, suffix = "M"),
    breaks = seq(0, 350000000, by = 50000000)
  ) +
  theme_minimal()

#look at stolen bases and
#look btwn the hard cap of 258.2 mil and 180.2 million salary floor and group them based on that 
