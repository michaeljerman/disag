library(tidyverse)
library(sf)
library(rgdal)
library(maptools)
library(rgeos)
library(sp)


## Remove everything after space
## Subcounty = gsub(" [A-z ]*", "", Subcounty),

ug.pov <- read.csv("data/uganda_census/ug_light_farm.csv") %>%
    mutate(District = as.character(toupper(District)),
           County = as.character(toupper(County)),
           County = recode(County, "BUKOOLI NORTH"="BUKOOLI"),
           Subcounty = as.character(toupper(Subcounty))) %>%
    group_by(District, County, Subcounty) %>%
    summarize(subsfarm = sum(subsfarm_number),
              twomeals = sum(twomeals_number),
              tabooda = sum(tabooda_number)) 


ug.census <- read.csv("data/uganda_census/ug_pop.csv") %>%
    mutate(District = as.character(toupper(District)),
           County = as.character(toupper(County)),
           County = recode(County, "BUKOOLI NORTH"="BUKOOLI"),
           Subcounty = as.character(toupper(Subcounty))) %>%
    group_by(District, County, Subcounty) %>%
    summarize(Population = sum(Population)) %>%
    left_join(ug.pov) %>%
    mutate(Subcounty = gsub("-*", "", Subcounty),
           Subcounty = gsub("/*", "", Subcounty),
           Subcounty = gsub("\\(*", "", Subcounty),
           Subcounty = gsub("\\)*", "", Subcounty)) %>%
    arrange(District, County, Subcounty) %>%
    ungroup() %>%
    mutate(id = row_number()) 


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
                           "SSABAGABO-MAKINDYE MUNICIPALITY" =
                               "MAKINDYE SSABAGABO MUNICIPALITY",
                           "MADI-OKOLLO" = "MADI OKOLLO",
                           BURUULI = "BURULI"),
           Subcounty = gsub("-*", "", Subcounty),
           Subcounty = gsub("/*", "", Subcounty),
           Subcounty = gsub("\\(*", "", Subcounty),
           Subcounty = gsub("\\)*", "", Subcounty)) %>%
    arrange(District, County, Subcounty) %>%
    ungroup() %>%
    mutate(id = row_number()) 


district_county <- unique(paste0(ug.sf$District, ug.sf$County)) # 201


subs <- function(i){
    sf.ind <- paste0(ug.sf$District, ug.sf$County) == district_county[i]
    cen.ind <- paste0(ug.census$District,
                      ug.census$County) == district_county[i]    
    sf.df <- data.frame(sf_name = ug.sf$Subcounty[sf.ind],
                        sf_id = ug.sf$id[sf.ind])
    cen.df <- data.frame(cen_name = ug.census$Subcounty[cen.ind],
                         cen_id = ug.census$id[cen.ind])
    sf.names <- sf.df$sf_name
    cen.names <- cen.df$cen_name
    filt <- sf.names %in% cen.names
    list(sf.df[!filt,], cen.df)
}

nr <- function(sf.i, census.i){
    ug.sf$Subcounty[sf.i] <<- ug.census$Subcounty[census.i]
}

nr(14, 16)
nr(16, 15)
nr(25, 25)
nr(38, 38)
nr(76, 75)
nr(78, 77)
nr(86, 85)
nr(90, 89)
nr(91, 90)
nr(112, 110)
nr(141, 141)
nr(151, 150)
nr(217, 216)
nr(241, 240)
nr(259, 258)
nr(260, 259)
nr(270, 269)
nr(272, 271)
nr(273, 272)
nr(334, 333)
nr(350, 349)
nr(351, 350)
nr(352, 351)
nr(353, 352)
nr(366, 365)
nr(367, 366)
nr(382, 381)
nr(388, 387)
nr(389, 388)
nr(406, 405)
nr(422, 422)
nr(430, 444)
nr(441, 455)
nr(459, 473)
nr(482, 441)
nr(488, 487)
nr(497, 496)
nr(509, 509)
nr(513, 513)
nr(536, 536)
nr(539, 539)
nr(540, 540)
nr(541, 541)
nr(542, 542)
nr(543, 543)
nr(580, 581)
nr(595, 596)
nr(614, 615)
nr(645, 646)
nr(648, 649)
nr(655, 656)
nr(665, 666)
nr(703, 705)
nr(721, 722)
nr(722, 723)
nr(723, 724)
nr(724, 725)
nr(741, 742)
nr(742, 743)
nr(743, 744)
nr(744, 745)
nr(767, 768)
nr(771, 772)
nr(783, 784)
nr(792, 793)
nr(800, 800)
nr(823, 826)
nr(851, 854)
nr(884, 888)
nr(906, 911)
nr(916, 921)
nr(917, 922)
nr(918, 923)
nr(919, 924)
nr(924, 929)
nr(925, 930)
nr(926, 931)
nr(927, 932)
nr(933, 938)
nr(946, 951)
nr(951, 956)
nr(964, 969)
nr(965, 970)
nr(966, 971)
nr(982, 987)
nr(996, 1001)
nr(1003, 1008)
nr(1015, 1020)
nr(1019, 1024)
nr(1032, 1037)
nr(1033, 1038)
nr(1053, 1058)
nr(1098, 1103)
nr(1103, 1109)
nr(1110, 1115)
nr(1130, 1135)
nr(1160, 1165)
nr(1167, 1172)
nr(1193, 1199)
nr(1195, 1201)
nr(1206, 1212)
nr(1207, 1213)
nr(1224, 1230)
nr(1225, 1231)
nr(1280, 1283)
nr(1304, 1308)
nr(1305, 1309)
nr(1306, 1310)
nr(1328, 1334)
nr(1364, 1367)
nr(1368, 1371)
nr(1370, 1373)
nr(1399, 1403)
nr(1421, 1424)
nr(1434, 1437)

## 24: 172
nr(172, 171)
## 14: 96
## 56: 401
nr(401, 401)
## 109: 794-6
## 154: all
## 183: 1313

ug.merge <- ug.sf %>%
    select(-id) %>%
    left_join(ug.census)

ug.merge[1111:1127, c("Population", "subsfarm", "twomeals", "tabooda")] <- ug.census[1116:1132 ,c("Population", "subsfarm", "twomeals", "tabooda")]

st_write(ug.merge, dsn="data/gis/merged", layer="uganda_merged",
         driver="ESRI Shapefile")
