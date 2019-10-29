library(tidyverse)
library(sf)
library(xlsx)

ug.sf <- st_read("data/gis/uganda_subcounties.shp") %>%
    rename(District = d, County = c, Subcounty = s)

           
ug.pov <- read.csv("data/uganda_census/ug_light_farm.csv") %>%
    mutate(District = toupper(District),
           County = toupper(County),
           Subcounty = toupper(Subcounty)) %>%
    group_by(District, County, Subcounty) %>%
    summarize(subsfarm = sum(subsfarm_number),
              twomeals = sum(twomeals_number),
              tabooda = sum(tabooda_number))

ug.census <- read.csv("data/uganda_census/ug_pop.csv") %>%
    mutate(District = toupper(District),
           County = toupper(County),
           Subcounty = toupper(Subcounty)) %>%
    group_by(District, County, Subcounty) %>%
    summarize(Population = sum(Population)) %>%
    left_join(ug.pov)


sf.dists <- unique(ug.sf$District)





