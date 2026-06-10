rm(list = ls())

library(dplyr)

# Import al comparisons from CDAT Project

allComps <- read.csv("Comparison-2025-02-13.csv")

# Examine the comparisons file
table(allComps$set, useNA = 'always')
table(allComps$set, allComps$judge)

# Load the data used for the multidimensional model
load("~/Library/CloudStorage/Dropbox/IU25SP-EDUC-Y617 Psychometric Theory/Psychometric Theory Final Project/Multidimensional Pairwise Comparison Model/pairData.Rda")

# Select the set with 16 items and all judges' comparisons. 
# Yu & Quinn did find that having more items is better than having more respondents, but let's start with this for now

set4 <- allComps %>% filter(set == 4) 

# Retructure the data frame for multidimensional model input

set4 <- set4 %>% 
  mutate(choice = ifelse(wini == 1, scripti, scriptj)) %>%
  select(judge, scripti, scriptj, choice) %>%
  filter(judge != 14 & judge != 24)


table(set4$judge)

length(unique(set4$judge))

# 13 judges 

length(unique(set4$choice))

nrow(set4)

# 960 comparisons
pairDataCDAT <- set4
save(pairDataCDAT, file = "pairDataCDAT.Rda")
