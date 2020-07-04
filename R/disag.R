library(tidyverse)
library(ranger)
library(sf)
library(raster)
library(sp)
library(rgdal)
library(geosphere)

s <- stack("data/big/uganda_circle_meanvar_500m.tif")

ug <- st_read("data/gis/merged/uganda_merged.shp") %>%
    st_transform(crs(s)) %>%
    mutate(id = as.numeric(as.factor(paste0(County, Subcounty)))) 

mdist <- distm(as_Spatial(st_centroid(ug)))

# cluster all points using a hierarchical clustering approach
hc <- hclust(as.dist(mdist), method="complete")

# define the distance threshold, in m
d=100000

# define clusters based on a tree "height" cutoff "d" and add them to the SpDataFrame
ug$clust <- cutree(hc, h=d)

plot(ug[c("clust")])


df_totals <- ug %>%
    as.data.frame() %>%
    group_by(id) %>%
    summarize(Population = Population[1],
              clust=clust[1]) %>%
    arrange(id) %>%
    filter(!is.na(Population))


df <- read_csv("data/big/raster_values.csv") %>%
    filter(id %in% df_totals$id) %>%
    left_join(df_totals) %>%
    filter(clust == 3) # choose first cluster
    
rescale <- function(x, M){
    M*x/sum(x)
}

df_y <- df %>%
    dplyr::select(id, Population) %>%
    add_column(y0 = runif(dim(df)[1]),
               pred=0) %>%
    group_by(id) %>%
    mutate(y0 = rescale(y0, Population))

mat_x <- df %>%
    dplyr::select(-id, -raster_id, -clust, -Population) %>%
    as.matrix()
    
mat_y <- df_y$y0 %>%
    as.vector()

mse_vec <- list()

for (i in 1:30){
    rf <- ranger::ranger(x=mat_x, y= mat_y,
                         num.trees=200, num.threads=3, 
                         min.node.size=5, write.forest=T)

    df_y <- df_y %>%
        ungroup() %>%
        mutate(pred = ranger::predictions(rf)) %>%
        group_by(id) %>%
        mutate(y0 = rescale(pred, Population))

    mat_y <- df_y$y0 %>%
        as.vector()

    mse <- df_y %>%
        group_by(id) %>%
        summarize(pred_pop = sum(pred),
                  true_pop = Population[1])

    mse_vec[[i]] <- sqrt(mean((log(mse$pred_pop) - log(mse$true_pop))^2))

    print(unlist(mse_vec))
}

        

    
