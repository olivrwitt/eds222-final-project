
library(tidyverse)
library(dplyr)
library(lubridate)
library(sf)
library(ggplot2)
library(ggspatial)
library(leaflet)
# library(glmmTMB)
library(rosm)
library(prettymapr)

# iNat polygon (fewer obs)
inat <- read_csv("data/inatpolygon.csv")

# gbif polygon download (more extensive)
gbif <- read_tsv("data/gbifpolygon.csv")



# Sort into observations while the road was closed and observations while the road was open to cars
gbif$eventDate <- as.Date(gbif$eventDate)
gbif_while_closed <- gbif |> 
    filter((eventDate > "2024-11-30") | (eventDate < "2021-08-01" & eventDate > "2020-04-01"))

gbif_while_open <- gbif |> 
    filter((eventDate < "2024-11-30" & eventDate > "2021-08-01") | (eventDate < "2020-04-01"))

species_counts <- gbif |> 
  count(species, name = "n_obs", sort = TRUE)

# Looking just at mammals: 
mammals <- gbif |> 
  filter(class == "Mammalia")
mammal_sp_counts <- mammals |> 
  count(species, name = "n_obs", sort = TRUE)
# Compare to inat data
inat_mammals <- inat |> 
  filter(iconic_taxon_name == "Mammalia")
inat_mammal_sp_counts <- inat_mammals |> 
  count(scientific_name, name = "n_obs", sort = TRUE)


## We don't have much mammal data... 
# so likely need to pool rather than looking at individual species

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
  count(common_name, name = "n_obs", sort = TRUE)


taxa_counts <- inat |> 
    count(iconic_taxon_name, name = "n_obs")
ggplot(taxa_counts, aes(x = iconic_taxon_name, y = n_obs)) +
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



# Plot lat/long over basemap

obs_sf <- st_as_sf(inat, coords = c("longitude", "latitude"), crs = 4326)

ggplot() +
  annotation_map_tile(type = "osm", zoom = 16) +
  geom_sf(data = obs_sf, aes(color = iconic_taxon_name), size = 1.5, alpha = 0.7) +
  annotation_scale(location = "bl") +
  labs(title = "Spatial distribution of iNaturalist observations",
       color = "Taxon")





pal <- colorFactor("Set2", domain = inat$iconic_taxon_name)

leaflet(inat) |>
  addProviderTiles(providers$Esri.WorldGrayCanvas) |>
  addCircleMarkers(
    lng = ~longitude, lat = ~latitude,
    color = ~pal(iconic_taxon_name), radius = 4,
    stroke = FALSE, fillOpacity = 0.7,
    popup = ~paste0(iconic_taxon_name, "<br>", observed_on)   # adjust column names
  ) |>
  addLegend("bottomright", pal = pal, values = ~iconic_taxon_name, title = "Taxon")