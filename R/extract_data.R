library(tidyverse)
library(raster)
library(sf)
library(fasterize)

s <- stack("data/big/uganda_circle_meanvar_500m.tif")

ug <- st_read("data/gis/merged/uganda_merged.shp") %>%
    st_transform(crs(s)) %>%
    mutate(id = as.numeric(as.factor(paste0(County, Subcounty))))

t <- fasterize(ug, raster(s,2), field="id") 

df <- getValues(stack(s, t)) %>%
    as.data.frame() %>%
    rename(id = layer) %>%
    mutate(raster_id = row_number()) %>%
    filter(!is.na(id), !is.na(elevation_mean)) 

write_csv(df, path="data/big/raster_values.csv")
