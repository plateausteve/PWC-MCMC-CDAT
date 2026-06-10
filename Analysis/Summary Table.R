library(here)

library(dplyr)
library(tidyr)
library(tibble)
library(stringr)

load(here::here("Out", "summary1d_select.Rdata"))
load(here::here("Out", "summary1d.Rdata"))

###########
#
# 1D Models
#
##########

summary1d <- summary1d %>%
  tibble::rownames_to_column("Parameter") %>%
  mutate(Model = "1d")

summary1d_select <- summary1d_select %>%
  tibble::rownames_to_column("Parameter") %>%
  mutate(Model = "1dS")

combinedSummary1d <- bind_rows(summary1d, summary1d_select) %>%
  mutate(
    Variable = str_extract(Parameter, "^[^\\.]+"),
    ID = str_extract(Parameter, "(?<=\\.)\\d+"),
  ) %>%
  select(ID, Model, Variable, Mean, `50%`, SD, "Time-series SE", `2.5%`,`97.5%`) %>%
  rename(
    Median = `50%`,
    SE = `Time-series SE`,
    LB = `2.5%`,
    UB = `97.5%`
  ) %>% 
  pivot_longer(
    cols = c(Mean, Median, SD, SE, LB, UB),
    names_to = "Metric",
    values_to = "Value"
  ) %>%
  # arrange(ID, Model, Variable, Metric) %>%
  pivot_wider(
    names_from = c(Model, Metric),
    values_from = Value
  )


write.csv(combinedSummary1d, file = here::here("Out", "Summary Table 1d.csv"), row.names = FALSE)

############
#
# 2D Models
#
############


load(here::here("Out", "summary2d.Rdata"))
load(here::here("Out", "summary2d_select.Rdata"))
load(here::here("Out", "summary2dDP.Rdata"))

summary2d <- summary2d %>%
  tibble::rownames_to_column("Parameter") %>%
  mutate(Model = "2d")

summary2d_select <- summary2d_select %>%
  tibble::rownames_to_column("Parameter") %>%
  mutate(Model = "2dS")

summary2dDP <- summary2dDP %>%
  tibble::rownames_to_column("Parameter") %>%
  mutate(Model = "2dDP")

combinedSummary2d <- bind_rows(summary2d, summary2d_select, summary2dDP) %>%
  mutate(
    Variable = str_extract(Parameter, "^[^\\.]+"),
    ID = str_extract(Parameter, "(?<=\\.)\\d+"),
  ) %>%
  select(ID, Model, Variable, Mean, `50%`, SD, "Time-series SE", `2.5%`,`97.5%`) %>%
  rename(
    Median = `50%`,
    SE = `Time-series SE`,
    LB = `2.5%`,
    UB = `97.5%`
  ) %>%
  pivot_longer(
    cols = c(Mean, Median, SD, SE, LB, UB),
    names_to = "Metric",
    values_to = "Value"
  ) %>%
  # arrange(ID, Model, Variable, Metric) %>%
  pivot_wider(
    names_from = c(Model, Metric),
    values_from = Value
  ) 
  


write.csv(combinedSummary2d, file = here::here("Out", "Summary Table 2d.csv"), row.names = FALSE)
