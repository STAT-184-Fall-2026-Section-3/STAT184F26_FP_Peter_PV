library(tidyverse)
library(rvest)

# Read MLBComplete
MLBComplete <- read.csv("./Data/MLBComplete.csv")

# Create Linear Model, RD and SB chosen as only two where p-value < .05
PayrollModel <- lm(Payroll ~ RD + SB, data = MLBComplete)
summary(PayrollModel)