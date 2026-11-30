
library(tidyverse)
library(dplyr)
library(lubridate)



inat <- read_csv("eds222-final-project/data/observations-795614.csv")


# Lets say we just want to look at animals
animals <- inat |> 
    filter(iconic_taxon_name == "Animalia")

# Sort into observations while the road was closed and observations while the road was open to cars
while_closed <- inat |> 
    filter((observed_on > "2024-11-30") | (observed_on < "2021-08-01" & observed_on > "2020-04-01"))

while_open <- inat |> 
    filter((observed_on < "2024-11-30" & observed_on > "2021-08-01") | (observed_on < "2020-04-01"))




unique(inat$iconic_taxon_name)



# What was the breakdown of observations by taxonomy while closed and while open?
print(sum(while_closed$iconic_taxon_name == "Mammalia"))
print(sum(while_closed$iconic_taxon_name == "Insecta"))
print(sum(while_closed$iconic_taxon_name == "Plantae"))
print(sum(while_closed$iconic_taxon_name == "Mollusca"))
print(sum(while_closed$iconic_taxon_name == "Reptilia"))
print(sum(while_open$iconic_taxon_name == "Mammalia"))
print(sum(while_open$iconic_taxon_name == "Insecta"))
print(sum(while_open$iconic_taxon_name == "Plantae"))
print(sum(while_open$iconic_taxon_name == "Mollusca"))
print(sum(while_open$iconic_taxon_name == "Reptilia"))

# How many observations were there per year? (the data starts at 2013)
sum(format(inat$observed_on, "%Y") == "2013")
sum(format(inat$observed_on, "%Y") == "2014")
sum(format(inat$observed_on, "%Y") == "2015")
sum(format(inat$observed_on, "%Y") == "2016")
sum(format(inat$observed_on, "%Y") == "2017")
sum(format(inat$observed_on, "%Y") == "2018")
sum(format(inat$observed_on, "%Y") == "2019")
sum(format(inat$observed_on, "%Y") == "2020")
sum(format(inat$observed_on, "%Y") == "2021")
sum(format(inat$observed_on, "%Y") == "2022")
sum(format(inat$observed_on, "%Y") == "2023")
sum(format(inat$observed_on, "%Y") == "2024")
sum(format(inat$observed_on, "%Y") == "2025")
sum(format(inat$observed_on, "%Y") == "2026")

# there were spikes in observations in 2018, 2020, 2025, and 2026.

species_counts <- inat |> 
    count(iconic_taxon_name, name = "n_obs")
ggplot(species_counts, aes(x = iconic_taxon_name, y = n_obs)) +
  geom_col() +
  labs(
    x = "Taxon",
    y = "Observations",
    title = "Sunset Dunes iNaturalist Observations by Taxa"
  )



year_counts <- inat |> 
    count(year = year(observed_on), name = "n_obs")
ggplot(year_counts, aes(factor(year), n_obs)) +
  geom_col() +
  labs(x = "Year", y = "Number of observations", title = "Number of iNaturalist Observations by Year", caption = "Year-over-year total number of iNaturalist observations recorded on Sunset Dunes Park in San Francisco")

ggplot(inat, aes(latitude, longitude)) +
    geom_point(aes(color = factor(iconic_taxon_name))) +
    labs(x = "Latitude", y = "Longitude", title = "Spatial Distribution of iNaturalist Observations by Taxon", color = "Taxon")

ggplot(inat, aes(latitude, longitude)) +
    geom_point(aes(color = factor(iconic_taxon_name))) +
    labs(x = "Latitude", y = "Longitude", title = "Spatial Distribution of iNaturalist Observations by Taxon", color = "Taxon")
