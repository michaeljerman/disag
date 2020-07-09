library(tidyverse)
library(ranger)
library(sf)
library(raster)
library(sp)
library(rgdal)
library(geosphere)
library(nngeo)
library(RColorBrewer)
library(ggthemes)
library(RStoolbox)
library(patchwork)
library(rasterVis)


ug_stack <- stack("data/big/uganda_circle_meanvar_500m.tif")

ug <- st_read("data/gis/merged/uganda_merged.shp") %>%
    st_transform(crs(ug_stack)) %>%
    mutate(id = as.numeric(as.factor(paste0(County, Subcounty))),
           logpop = log(Population))

id_vec <- unique(ug$id)

df_totals <- ug %>%
    as.data.frame() %>%
    group_by(id) %>%
    summarize(Population = Population[1]) %>%
    arrange(id) %>%
    filter(!is.na(Population))


df <- read_csv("data/big/raster_values.csv") %>%
    filter(id %in% df_totals$id) %>%
    left_join(df_totals)

rescale <- function(x, M){
    M*x/sum(x)
}

nn_list <- st_intersects(ug, ug)

pop_rast <- ug_stack[[1]]
pop_rast[1:length(pop_rast)] <- NA

mse_list <- list()

for (s in id_vec){
    print(paste0("Subdistrict ", which(id_vec==s), " of ",
                 length(id_vec)))
    
    index <- which(ug$id == s)[1]

    nn_id <- ug$id[nn_list[[index]]]

    df_id  <- df %>%
        filter(id %in% nn_id)

    df_y <- df_id %>%
        dplyr::select(id, Population, raster_id) %>%
        add_column(y0 = runif(dim(df_id)[1]),
                   pred=0) %>%
        group_by(id) %>%
        mutate(y0 = rescale(y0, Population))

    mat_x <- df_id %>%
        dplyr::select(-id, -raster_id, -Population) %>%
        as.matrix()
        
    mat_y <- df_y$y0

    for (i in 1:25){
        
        rf <- ranger::ranger(x=mat_x, y=mat_y,
                             num.trees=200, num.threads=4, 
                             min.node.size=5, write.forest=T)

        df_y <- df_y %>%
            ungroup() %>%
            mutate(pred = ranger::predictions(rf)) %>%
            group_by(id) %>%
            mutate(y0 = rescale(pred, Population))

        mat_y <- df_y$y0 %>%
            as.vector()

        if (i == 25){

            pop_rast[df_y$raster_id] <- mat_y

            df_y_train <- df_y %>%
                ungroup() %>%
                filter(id != s) 

            mat_y_train <- df_y_train$y0 %>%
                as.vector()

            mat_x_train <- df_id %>%
                filter(id != s) %>%            
                dplyr::select(-id, -raster_id, -Population) %>%
                as.matrix()

            mat_x_oos <- df_id %>%
                filter(id == s) %>%            
                dplyr::select(-id, -raster_id, -Population) %>%
                as.matrix()

            if (dim(mat_x_oos)[1] > 0 & dim(mat_x_train)[1] > 0){

                rf <- ranger::ranger(x=mat_x_train, y=mat_y_train,
                                     num.trees=200, num.threads=4, 
                                     min.node.size=5, write.forest=T)
            
                pred_oos <- log(sum(predict(rf, mat_x_oos)$predictions))

                pop_oos <- log(df_y$Population[df_y$id == s][1])

                mse_list[[which(id_vec==s)]] <- c(pred_oos,pop_oos)
            }
        }
    }
}

writeRaster(pop_rast, filename="data/Population_rast.tif",
            format="GTiff", overwrite=T)

save(mse_list, file="data/Population_oos_err.RData")

df_mse <- data.frame(pred = unlist(lapply(mse_list, function(x) x[1])),
                     pop = unlist(lapply(mse_list, function(x) x[2]))) %>%
    mutate(err = pred - pop)

ggplot(df_mse, aes(x=pop, y=pred)) + 
    geom_point(alpha=.2, color="black", aes(fill="Binned Error"), size=1) +
    geom_abline(intercept=0, slope=1, lty="dashed") + 
    stat_summary_bin(shape="square", color="red", aes(fill="Error"), 
                     size=3, fun='mean', bins=20, geom='point',
                     breaks=quantile(df_mse$pop, seq(0.02,.98,.04))) +
    scale_x_continuous(limits=c(3,10), expand=c(0,0)) +
    scale_y_continuous(limits=c(3,10), expand=c(0,0)) +
    scale_fill_discrete(labels=c("OOS log error",
                                 "Binned OOS log error")) + 
    guides(
        fill=guide_legend(
            override.aes = list(shape=c("circle", "square"),
                                color=c("black", "red"),
                                size=c(1,3),
                                alpha=c(.2,1))
        )
    ) +
    theme_bw() +
    theme(legend.title=element_blank(),
          legend.position=c(.15,.85))



## df_tabooda <- data.frame(pred = unlist(lapply(tabooda_mse_list,
##                                               function(x) x[1])),
##                          pop = unlist(lapply(tabooda_mse_list,
##                                              function(x) x[2]))) %>%
##     mutate(err = pred - pop)


## df_twomeals <- data.frame(pred = unlist(lapply(twomeals_mse_list,
##                                               function(x) x[1])),
##                          pop = unlist(lapply(twomeals_mse_list,
##                                              function(x) x[2]))) %>%
##     mutate(err = pred - pop)
