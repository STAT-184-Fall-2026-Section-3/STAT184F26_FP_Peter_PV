library(tidyverse)
library(ggplot2)
library(scales)

### Read MLBComplete

MLBComplete <- read.csv("./Data/MLBComplete.csv")

### Graphs and Representation 

ggplot(
  data = MLBComplete,
  aes(
    x = Payroll,
    y = PCT
  )
) +
  geom_point(
    aes(color = Payroll_Group),
    size = 3
  ) +
  geom_smooth(
    method = "lm", 
    color = "slategray",
    formula = y ~ x,
    se = FALSE
  ) +
  labs(
    title = "Payroll VS Win Percentage",
    x = "Team Payroll",
    y = "Win Percentage",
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
    color = "slategray",
    formula = y ~ x,
    se = FALSE
  ) +
  labs(
    title = "Payroll VS Stolen Bases",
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
    y = PCT
  )
) +
  geom_point(
    aes(color = Payroll_Group),
    size = 3
  ) +
  geom_smooth(
    method = "lm", 
    color = "slategray",
    formula = y ~ x,
    se = FALSE
  ) +
  labs(
    title = "Connection Btwn Stolen Bases and Win Percentage",
    x = "Stolen Bases",
    y = "Win Percentage",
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
    color = "slategray",
    formula = y ~ x,
    se = FALSE
  ) +
  labs(
    title = "Payroll VS Run Differential",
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

# Creating function to calculate correlation
WinCorrelation <- function(x) {
  cor(
    x,
    MLBComplete$Win,
    use = "complete.obs"
  )
}

# Calculating correlation for different attributes
CorrelationData <- MLBComplete %>%
  select(
    Payroll_Mil, Hits, HR, SO, SB, AVG, RD
  ) %>%
  summarize(
    across(everything(), WinCorrelation)
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "Attribute",
    values_to = "Correlation"
  ) %>%
  arrange(desc(abs(Correlation))) %>%
  mutate(
    Correlation = round(Correlation, 3)
  )

# Creating correlation table
kable(
  CorrelationData,
  caption = "Correlation Between MLB Statistics and Wins"
)


# Creating correlation bar chart
ggplot(
  data = CorrelationData,
  aes(
    x = reorder(Attribute, Correlation),
    y = Correlation,
    fill = Correlation > 0
  )
) +
  geom_col() +
  coord_flip() +
  scale_fill_manual(
    values = c("firebrick", "steelblue")
  ) +
  labs(
    title = "Factors Associated With Winning in MLB",
    x = "Performance Attribute",
    y = "Correlation With Wins"
  ) +
  theme_minimal() +
  theme(legend.position = "none")


### Additional Analysis
### Linear Regression

# Creating linear regression model
PayrollModel <- lm(
  Win ~ Payroll_Mil,
  data = MLBComplete
)

# Displaying model results
summary(PayrollModel)