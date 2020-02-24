library(tidyverse)
library(ranger)
library(sf)
library(raster)

s <- stack("data/big/uganda_circle_meanvar_500m.tif")

ug <- st_read("data/gis/merged/uganda_merged.shp") %>%
    st_transform(crs(s)) %>%
    mutate(id = as.numeric(as.factor(paste0(County, Subcounty)))) 


df_npixels <- df %>%
    group_by(id) %>%
    summarize(pixels = n())

df_totals <- ug %>%
    as.data.frame() %>%
    group_by(id) %>%
    summarize(Population = Population[1]) %>%
    left_join(df_npixels) %>%
    arrange(id) %>%
    filter(!is.na(Population))

df <- read_csv("data/big/raster_values.csv") %>%
    filter(id %in% df_totals$id) %>%
    left_join(df_totals)

rescale <- function(x, M){
    M*x/sum(x)
}

df_y <- df %>%
    dplyr::select(id, Population)

mat_x <- df %>%
    dplyr::select(-id, -Population, -raster_id, -pixels)

df_y <- df_y %>%
    add_column(y0 = runif(dim(df)[1])) %>%
    group_by(id) %>%
    mutate(y0 = rescale(y0, Population))
    
df_y %>%
    dplyr::select(y0) %>%
    group_by(id) %>%
    summarize(sum = sum(y0))
