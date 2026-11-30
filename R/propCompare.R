library(tidyverse)
library(dplyr)
library(lubridate)
library(sf)
library(ggplot2)
library(ggspatial)
# library(glmmTMB)



gbif <- read_tsv("data/gbifpolygon.csv")

# The goal here is to compare the proportion of observations 
# that are our charismatic species of interest before and after closure

# First sort into while closed and while open
gbif$eventDate <- as.Date(gbif$eventDate)
gbif_while_closed <- gbif |> 
    filter((eventDate > "2024-11-30") | (eventDate < "2021-08-01" & eventDate > "2020-04-01"))

gbif_while_open <- gbif |> 
    filter((eventDate < "2024-11-30" & eventDate > "2021-08-01") | (eventDate < "2020-04-01"))

# Find TOTAL observation counts
total_count_closed <- nrow(gbif_while_closed)
total_count_open <- nrow(gbif_while_open)

# How many of those were terrestrial mammals?
mammals_closed <- gbif_while_closed |> 
  filter(class == "Mammalia")
closed_mammal_counts <- mammals |> 
  count(species, name = "n_obs", sort = TRUE)
t_mammals_closed <- mammals_closed |> 
    filter(species %in% c("Megascapheus bottae", "Procyon lotor", "Canis latrans", "Odocoileus hemionus", "Microtus californicus", "Neogale frenata", "Sciurus carolinensis", "Sus scrofa"))
t_mammal_count_closed <- nrow(t_mammals_closed)

mammals_open <- gbif_while_open |> 
  filter(class == "Mammalia")
open_mammal_counts <- mammals |> 
  count(species, name = "n_obs", sort = TRUE)
t_mammals_open <- mammals_open |> 
    filter(species %in% c("Megascapheus bottae", "Procyon lotor", "Canis latrans", "Odocoileus hemionus", "Microtus californicus", "Neogale frenata", "Sciurus carolinensis", "Sus scrofa"))
t_mammal_count_open <- nrow(t_mammals_open)

prop_tm_closed <- t_mammal_count_closed / total_count_closed

prop_tm_open <- t_mammal_count_open / total_count_open


## Is this a statistically significant difference?
# probably not, but we will check

# counts of terrestrial mammal records vs. all records, per period
x <- c(open = t_mammal_count_open, closed = t_mammal_count_closed)
n <- c(open = total_count_open,  closed = total_count_closed)
# This method returns a...
# - chi-squared test
# - difference in proportions
# - 95% confidence interval for that difference
prop.test(x, n)

# The share of records that were terrestrial mammals increased from 
# 0.036% while open to 0.104% while closed 
# (about 2.9-fold; χ²(1) = 4.83, p = 0.028), 
# though the evidence is borderline given the very small counts.




# Next, check the impact on bird life using the same method
# Should have much more data to compare

## Finally, we can use the same method on insect life
# Can also subset to just butterflies or something