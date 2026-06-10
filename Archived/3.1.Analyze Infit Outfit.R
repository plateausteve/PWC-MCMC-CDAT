rm(list = ls())
load("pairDataCDAT.1.Rda")

library(dplyr)
library(tidyr)
library(eRm)

# Sample data structure (replace with your actual data)
df <- pairDataCDAT
library(dplyr)

df <- pairDataCDAT  # Assuming this is your dataset

# Get all unique items to define column names
all_items <- unique(c(df$itemj1, df$itemj2))

# Create an empty list to store rows
comps_list <- list()

# Loop over each judge
for (unique_judge in unique(df$judge)) {
  judge_df <- df %>% filter(judge == unique_judge)
  
  # Initialize a named vector for storing win proportions
  items <- setNames(rep(0, length(all_items)), all_items)
  
  for (unique_item in all_items) {
    wins <- sum(judge_df$choice == unique_item)
    comps <- sum(judge_df$itemj1 == unique_item) + sum(judge_df$itemj2 == unique_item)
    win_p <- wins / (comps + 0.001)  # Small denominator offset to prevent division by zero
    items[unique_item] <- win_p
  }
  
  # Store row as a named list to preserve column structure
  comps_list[[length(comps_list) + 1]] <- c(judge = unique_judge, as.list(items))
}

# Convert list to data frame
comps_df <- bind_rows(comps_list)

# Ensure judge column is properly formatted
comps_df$judge <- as.character(comps_df$judge)

# Display the final dataframe
str(comps_df)

