library(tidyverse)
library(sf)
library(rgdal)
library(maptools)
library(rgeos)
library(sp)
library(cartography)


ug.pov <- read.csv("data/uganda_census/ug_light_farm.csv") %>%
    mutate(District = toupper(District),
           County = toupper(County),
           County = recode(County, "BUKOOLI NORTH"="BUKOOLI"),
           Subcounty = toupper(Subcounty)) %>%
    group_by(District, County, Subcounty) %>%
    summarize(subsfarm = sum(subsfarm_number),
              twomeals = sum(twomeals_number),
              tabooda = sum(tabooda_number))

ug.census <- read.csv("data/uganda_census/ug_pop.csv") %>%
    mutate(District = toupper(District),
           County = toupper(County),
           County = recode(County, "BUKOOLI NORTH"="BUKOOLI"),
           Subcounty = toupper(Subcounty)) %>%
    group_by(District, County, Subcounty) %>%
    summarize(Population = sum(Population)) %>%
    left_join(ug.pov) 



ug.sf <- st_read("data/gis/subcounties/uganda_subcounties.shp") %>%
    rename(District = d, County = c, Subcounty = s) %>%
    mutate(District = recode(District, KABONG = "KAABONG"),
           County = recode(County, 
                           BUTEBO = "BUTEBO TOWN COUNCIL",
                           "WEST BUDAMA (KISOLO)" = "WEST BUDAMA",
                           KINKIZI = "KINKIIZI",
                           BUJJUMBA = "BUJUMBA",
                           BUJUMBURA = "RUJUMBURA",
                           "KAMPALA CAPITAL CITY" = "KCCA",
                           BUVUMA = "BUVUMA ISLAND",
                           BULURI = "BURULI",
                           "SSABAGABO-MAKINDYE MUNICIPALITY" = "MAKINDYE SSABAGABO MUNICIPALITY",
                           "MADI-OKOLLO" = "MADI OKOLLO",
                           BURUULI = "BURULI"),
            County = as.character(County))

ug.sf$County[ug.sf$District == "NAMISINDWA" & ug.sf$County == "BUBULO"] <- "NAMISINDWA"

counties <- unique(ug.census$County)
sf.counties <- unique(ug.sf$County)

c1 <- ug.sf %>%
    filter(County == counties[1]) %>%
    st_buffer(10) %>%
    st_union()

c2 <- ug.sf %>%
    filter(County == counties[2]) %>%
    st_buffer(10) %>%
    st_union()

c12 <- c(c1, c2)







