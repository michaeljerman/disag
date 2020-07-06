library(tidyverse)
library(ranger)
library(sf)
library(raster)
library(sp)
library(rgdal)
library(geosphere)
library(pbapply)
library(nngeo)

s <- stack("data/big/uganda_circle_meanvar_500m.tif")

ug <- st_read("data/gis/merged/uganda_merged.shp") %>%
    st_transform(crs(s)) %>%
    mutate(id = as.numeric(as.factor(paste0(County, Subcounty)))) 

mdist <- distm(as_Spatial(st_centroid(ug)))

## cluster all points using a hierarchical clustering approach
hc <- hclust(as.dist(mdist), method="complete")

## define the distance threshold, in m

## d=100000/2 
## > summary(unlist(mse_vec))
##    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
## 0.00000 0.00449 0.02067 0.14419 0.09452 3.50670 
## > sqrt(mean(unlist(mse_vec)))
## [1] 0.3797294

## d=100000
## > summary(unlist(mse_vec))
##      Min.   1st Qu.    Median      Mean   3rd Qu.      Max. 
## 0.0000003 0.0041683 0.0214859 0.1142912 0.0827255 3.0794524 
## > sqrt(mean(unlist(mse_vec)))
## [1] 0.3380697

## d=100000/4
## > summary(unlist(mse_vec))
##     Min.  1st Qu.   Median     Mean  3rd Qu.     Max. 
## 0.000000 0.002344 0.016969 0.118661 0.063248 1.942749 
## > sqrt(mean(unlist(mse_vec)))
## [1] 0.3444717

## d=100000/8 # 40 clusters in sample
## > summary(unlist(mse_vec))
##      Min.   1st Qu.    Median      Mean   3rd Qu.      Max. 
## 0.0000000 0.0000069 0.0039716 0.0586960 0.0399652 1.2564958 
## > sqrt(mean(unlist(mse_vec)))
## [1] 0.2422725
## > 

## define clusters based on a tree "height" cutoff "d" and add them to the SpDataFrame
## ug$clust <- cutree(hc, h=d)

ug$clust <- cutree(hc, k=500) # 500 clusters

ug %>%
    as.data.frame() %>%
    dplyr::select(-geometry) %>%    
    group_by(County) %>%
    summarize(n=n()) %>%
    summary()

plot(ug[c("County")])

df_totals <- ug %>%
    as.data.frame() %>%
    group_by(id) %>%
    summarize(Population = Population[1]) %>%
    arrange(id) %>%
    filter(!is.na(Population))


df <- read_csv("data/big/raster_values.csv") %>%
    filter(id %in% df_totals$id) %>%
    left_join(df_totals)

county_samp <- sample(unique(df$county), 40)

rescale <- function(x, M){
    M*x/sum(x)
}

## mse_vec <- list()
## for (c in clust_samp){
##     print(paste0("Cluster ", which(clust_samp==c),
##                  ", iterating... "))

mse_fun <- function(c){
    df_clust  <- df %>%
        filter(county == c)

    df_y <- df_clust %>%
        dplyr::select(id, Population) %>%
        add_column(y0 = runif(dim(df_clust)[1]),
                   pred=0) %>%
        group_by(id) %>%
        mutate(y0 = rescale(y0, Population))

    mat_x <- df_clust %>%
        dplyr::select(-id, -raster_id, -county, -Population) %>%
        as.matrix()
        ## dplyr::select(-raster_id, -clust, -Population) %>%
        ## mutate(id = as.factor(id)) 
        
    mat_y <- df_y$y0 

    for (i in 1:15){

        rf <- ranger::ranger(x=mat_x, y= mat_y,
                             num.trees=200, num.threads=1, 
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

    ## print(paste0("Cluster ", which(clust_samp==c),
    ##              ", predicting... "))

    sq.e <- rep(0, length(id_vec))
    if (length(id_vec) > 1){
        for (j in 1:length(id_vec)){
            
            df_y_loo <- df_y %>%
                ungroup() %>%
                filter(id != id_vec[j]) 

            mat_y_loo <- df_y_loo$y0 %>%
                as.vector()

            mat_x_loo <- df_clust %>%
                filter(id != id_vec[j]) %>%            
                dplyr::select(-id, -raster_id, -county, -Population) %>%
                as.matrix()
            
            rf <- ranger::ranger(x=mat_x_loo, y=mat_y_loo,
                                 num.trees=200, num.threads=1, 
                                 min.node.size=5, write.forest=T)

            mat_x_ho <- df_clust %>%
                filter(id == id_vec[j]) %>%            
                dplyr::select(-id, -raster_id, -county, -Population) %>%
                as.matrix()

            pred_ho <- sum(predict(rf, mat_x_ho)$predictions)

            pop_ho <- df_y$Population[df_y$id == id_vec[j]][1]

            sq.e[j] <- (log(pred_ho)-log(pop_ho))^2

        }
    }
    return(sq.e)
}

## mse_vec <- pblapply(county_samp, mse_fun, cl=3)

## hist(unlist(mse_vec))
## summary(unlist(mse_vec))
## sqrt(mean(unlist(mse_vec)))


ug_points <- st_centroid(ug)

id_samp <- sample(unique(df$id), 40)

## 5 nearest neighbors, oos (k-1)
## nn_list <- st_nn(ug_points, ug_points, k=6)
## > summary(nn_mse_vec)
##     Min.  1st Qu.   Median     Mean  3rd Qu.     Max. 
## 0.000000 0.004447 0.022243 0.123606 0.116997 0.877563 
## > sqrt(mean(nn_mse_vec)) 
## [1] 0.3515766

## nn_list <- st_nn(ug_points, ug_points, k=4)
## > summary(nn_mse_vec)
##     Min.  1st Qu.   Median     Mean  3rd Qu.     Max. 
## 0.000007 0.005539 0.028355 0.131553 0.094720 1.016363 
## > sqrt(mean(nn_mse_vec)) 
## [1] 0.3627031

## nn_list <- st_nn(ug_points, ug_points, k=8)
## > summary(nn_mse_vec)
##      Min.   1st Qu.    Median      Mean   3rd Qu.      Max. 
## 0.0000007 0.0072050 0.0213411 0.1219313 0.1657955 0.8445467 
## > sqrt(mean(nn_mse_vec)) 
## [1] 0.3491867

## nn_list <- st_nn(ug_points, ug_points, k=11)
## > summary(nn_mse_vec)
##     Min.  1st Qu.   Median     Mean  3rd Qu.     Max. 
## 0.000074 0.007403 0.023009 0.124857 0.108503 0.896072 
## > sqrt(mean(nn_mse_vec)) 
## [1] 0.3533505

nn_list <- st_intersects(ug, ug)
## > summary(nn_mse_vec)
##      Min.   1st Qu.    Median      Mean   3rd Qu.      Max. 
## 0.0001415 0.0025720 0.0211853 0.1082673 0.0705556 1.0401014 
## > sqrt(mean(nn_mse_vec)) 
## [1] 0.3290399

pred_list <- list()

for (s in id_samp){
    print(paste0("Subdistrict ", which(id_samp==s), " of ",
                 length(id_samp)))
    
    index <- which(ug$id == s)[1]

    nn_id <- ug$id[nn_list[[index]]]

    df_id  <- df %>%
        filter(id %in% nn_id)

    df_y <- df_id %>%
        dplyr::select(id, Population) %>%
        add_column(y0 = runif(dim(df_id)[1]),
                   pred=0) %>%
        group_by(id) %>%
        mutate(y0 = rescale(y0, Population))

    mat_x <- df_id %>%
        dplyr::select(-id, -raster_id, -Population) %>%
        as.matrix()
        
    mat_y <- df_y$y0 

    for (i in 1:15){

        rf <- ranger::ranger(x=mat_x, y=mat_y,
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

 
    df_y_train <- df_y %>%
        ungroup() %>%
        filter(id != s) 

    mat_y_train <- df_y_train$y0 %>%
        as.vector()

    mat_x_train <- df_id %>%
        filter(id != s) %>%            
        dplyr::select(-id, -raster_id, -Population) %>%
        as.matrix()
    
    rf <- ranger::ranger(x=mat_x_train, y=mat_y_train,
                         num.trees=200, num.threads=3, 
                         min.node.size=5, write.forest=T)

    mat_x_oos <- df_id %>%
        filter(id == s) %>%            
        dplyr::select(-id, -raster_id, -Population) %>%
        as.matrix()


    pred_oos <- sum(predict(rf, mat_x_oos)$predictions)

    pop_oos <- df_y$Population[df_y$id == s][1]

    df_out <- data.frame(id = s,
                         log_pred = log(pred_oos),
                         log_pop = log(pop_oos))

    pred_list[[which(id_samp==s)]] <- df_out
}

df_err <- do.call(rbind, pred_list)


ggplot(df_err, aes(x=log_pop, y=log_pred)) +
    geom_abline(slope=1, intercept=0) +
    geom_point() +
    stat_summary_bin(fun='mean', bins=8,
                     color='orange', size=2, geom='point')    


