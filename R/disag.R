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
d=100000/2

# define clusters based on a tree "height" cutoff "d" and add them to the SpDataFrame
ug$clust <- cutree(hc, h=d)

ug %>%
    as.data.frame() %>%
    dplyr::select(-geometry) %>%    
    group_by(clust) %>%
    summarize(n=n()) %>%
    summary()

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
    left_join(df_totals)

mse_vec <- list()

clust_samp <- sample(unique(df$clust), 20)

rescale <- function(x, M){
    M*x/sum(x)
}

for (c in clust_samp){

    df_clust  <- df %>%
        filter(clust == c)

    df_y <- df_clust %>%
        dplyr::select(id, Population) %>%
        add_column(y0 = runif(dim(df_clust)[1]),
                   pred=0) %>%
        group_by(id) %>%
        mutate(y0 = rescale(y0, Population))

    mat_x <- df_clust %>%
        dplyr::select(-id, -raster_id, -clust, -Population) %>%
        as.matrix()
        ## dplyr::select(-raster_id, -clust, -Population) %>%
        ## mutate(id = as.factor(id)) 
        
    mat_y <- df_y$y0 

    for (i in 1:15){
        print(paste0("Cluster ", which(clust_samp==c),
                     ", iteration ", i))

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

    }

    id_vec <- unique(df_y$id)

    mse_vec[[c]] <- list()

    ## Errors below. Find OOS error for each id in cluster.
    for (j in length(id_vec)){
        df_y <- df_y %>%
            ungroup() %>%
            filter(id != id_vec[j]) %>%
            dplyr::select(id, Population) %>%
            add_column(y0 = runif(dim(df_clust)[1]),
                       pred=0) %>%
            group_by(id) %>%
            mutate(y0 = rescale(y0, Population))

        mat_x <- df_clust %>%
            filter(id != j) %>%            
            dplyr::select(-id, -raster_id, -clust, -Population) %>%
            as.matrix()
        
        mat_y <- df_y$y0


        rf <- ranger::ranger(x=mat_x, y= mat_y,
                             num.trees=200, num.threads=3, 
                             min.node.size=5, write.forest=T)

        mat_x_loo <- df_clust %>%
            filter(id == j) %>%            
            dplyr::select(-id, -raster_id, -clust, -Population) %>%
            as.matrix()

        loo_pred <- sum(predict(rf, mat_x_loo)$predictions)

        loo_census <- ug$Population[id == id_vec[j]][1]

        (mse_vec[[c]][[j]] <- (log(loo_pred)-log(loo_census))^2)
    }
}
    

