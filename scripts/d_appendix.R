###
# apendix
###

#load libraries
library(tidyverse)

#load data
calories <-
  readRDS("data/data_updated.rds")

glimpse(calories)

# data cleaned
calories <-
  calories |> 
  mutate(iso3c = factor(iso3c),
  country = factor(area),
  income_group = factor(income_group)) |> 
  select(1, country, 3:ncol(calories))

#number of countries and observartions
calories$country |> unique()

#number of observartions
calories |> drop_na() |> nrow()

#time span
calories$year |> min()
calories$year |> max()

#statistical properties
calories |> 
  #select(agr, pop, cal_cer, cal_ns) |> 
  summary()

calories |> 
  drop_na() |> 
  #group_by(income_group) |> 
  select(income_group) |> 
  table()
  
