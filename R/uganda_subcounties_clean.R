library(tidyverse)
library(sf)
library(rgdal)
library(maptools)
library(rgeos)
library(sp)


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
    left_join(ug.pov) %>%
    mutate(Subcounty = gsub(" [A-z ]*", "", Subcounty),
           Subcounty = gsub("-*", "", Subcounty),
           Subcounty = gsub("/*", "", Subcounty),
           Subcounty = gsub("\\(*", "", Subcounty),
           Subcounty = gsub("\\)*", "", Subcounty)) 

counties <- 

ug.sf <- st_read("data/gis/uganda_subcounties.shp") %>%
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
           Subcounty = gsub(" [A-z ]*", "", Subcounty),
           Subcounty = gsub("-*", "", Subcounty),
           Subcounty = gsub("/*", "", Subcounty),
           Subcounty = gsub("\\(*", "", Subcounty),
           Subcounty = gsub("\\)*", "", Subcounty),
           Subcounty = recode(Subcounty,
                              "ACHOLI" = "ACHOLIBUR",
                              "AMUGO" = "AMUGU",
                              "ANGANGURA" = "ANGAGURA",
                              "APERIKIRA" = "APERKIRA",
                              "ATIAAK" = "ATTIAK",
                              "BARDEGE" = "BAR",
                              "BINYINYI" = "BINYINY",
                              "BIREERE" = "BIRERE",
                              "BUGANA" = "BUKANA",
                              "BUJJUMBA" = "BUJUMBA",
                              "BUKHIENDE" = "BUKIENDE",
                              "BULINDHA" = "BULINDHA",
                              "BUNDIGOMA" = "BUNDINGOMA",
                              "BUNGOKHOMUTOTO" = "BUNGOKHO",
                              "BUSANA" = "BUSAANA",
                              "BUSHINYI" = "BUSHIYI",
                              "BUSIEMBATYA" = "BUSEMBATIA",
                              "BUSIS" = "BUSIISI",
                              "BUTOOLOGO" = "BUTOLOOGO",
                              "BUYINZA" = "BUNYINZA",
                              "CHEPTERET" = "CHEPTERECH",
                              "DRAJANI" = "DRAJINI",
                              "DUFILE" = "DIFULE",
                              "DWANIRO" = "DDWANIRO",
                              "GALIRAAYA" = "GALIRAYA",
                              "HAPUYO" = "HAPUUYO",
                              "IMMANYIRO" = "IMANYIRO",
                              "JONGAKORO" = "JANGOKORO",
                              "KABALE" = "CENTRAL",
                              "KABASEKEDDE" = "KABASEKENDE",
                              "KALANGALO" = "KALANGAALO",
                              "KASHUMBA" = "KASHUMBA",
                              "KITEGA" = "KITENGA",
                              "KITIGUM" = "KITGUM",
                              "KOCH" = "KOCHGOMA",
                              "KYAMULIIBWA" = "KYAMULIBWA",
                              "KYEGEGWAKABWEZEERA" = "KYEGEGWA",
                              "LUKOLE" = "LOKOLE",
                              "MADIA" = "LOBULE",
                              "MUKHOTO" = "MUKHOTO",
                              "NABISWERA" = "NABISWEERA",
                              "NABONGO" = "NABBONGO",
                              "NAMBEISO" = "NAMBIESO",
                              "NAPOREKARENGA" = "NAPORE",
                              "NDAIJA" = "NDEIJA",
                              "NTUSI" = "NTUUSI",
                              "NYABUBAARE" = "NYABUBARE",
                              "NYAKYOJO" = "NYAKAYOJO",
                              "OGWETE" = "OGWETTE",
                              "OKUSIJONI" = "UKUSIJONI",
                              "OLI" = "RIVER",
                              "OLUFEE" = "OLUFFE",
                              "PABBO" = "PABO",
                              "PAKELLE" = "PAKELE",
                              "RAILWAYS" = "RAILWAY",
                              "RUBIRIZI" = "RUBIRIZIRI",
                              "RWAKIRIMIRA" = "RYAKIRIMIRA",
                              "SSEMBABULE" = "SEMBABULE",
                              "SSI" = "SSIBUKUNJA",
                              "UDUPI" = "ODUPI")) %>%
    left_join(ug.census) %>%
    group_by(District, County, Subcounty) %>%
    summarize(Population = Population[1],
              subsfarm = subsfarm[1],
              twomeals = twomeals[1],
              tabooda = tabooda[1])







