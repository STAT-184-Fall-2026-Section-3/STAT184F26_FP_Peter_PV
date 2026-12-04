library(tidyverse)
library(ggplot2)

### Payroll vs ...

# Win Percentage
ggplot(
  data = MLBComplete,
  mapping = aes(
    x = Payroll_Mil,
    y = PCT
  )
) +
  geom_point() +
  theme_minimal()

# Run Diff
ggplot(
  data = MLBComplete,
  mapping = aes(
    x = Payroll_Mil,
    y = RD
  )
) +
  geom_point() +
  theme_minimal()

# Home Runs
ggplot(
  data = MLBComplete,
  mapping = aes(
    x = Payroll_Mil,
    y = HR
  )
) +
  geom_point() +
  theme_minimal()

# Strike Outs
ggplot(
  data = MLBComplete,
  mapping = aes(
    x = Payroll_Mil,
    y = SO
  )
) +
  geom_point() +
  theme_minimal()
