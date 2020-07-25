library(tidyverse)
library(ranger)
library(sf)
library(raster)
library(sp)
library(rgdal)
library(geosphere)
library(nngeo)
library(leaflet)
library(RColorBrewer)
library(ggthemes)
library(RStoolbox)
library(patchwork)
library(rasterVis)
library(gganimate)

df <- read.table(text ="la lon
0.51 32.39
0.10 32.29
0.10 32.92
0.51 32.92",header= T)

polygon <- df %>%
    st_as_sf(coords = c("lon", "la"), crs = 4326) %>%
    summarise(geometry = st_combine(geometry)) %>%
    st_cast("POLYGON")


pal1 <-  rev(brewer.pal(9, "YlOrRd"))

kam_stack <- stack("data/kampala.tif")

ug_stack <- stack("data/big/uganda_circle_meanvar_500m.tif")

ug <- st_read("data/gis/merged/uganda_merged.shp") %>%
    st_transform(crs(kam_stack)) %>%
    mutate(id = as.numeric(as.factor(paste0(County, Subcounty))),
           logpop = log(Population))

plotRGB(kam_stack, r=4, g=3, b=2, scale=75)
plot(ug["logpop"], add=T, pal=pal1)

p.rast <- ggRGB(kam_stack, r = 4, g = 3, b = 2, scale=40, limits=c(0,40)) +
    geom_sf(data=ug, alpha=0, color="black", size=.15) +
    coord_sf(ylim = c(0.10,0.51), xlim=c(32.39, 32.92)) +
    ggtitle("A: Raw Satellite Data") +
    theme_map() 
      
p.chl <- ggplot() +
    geom_sf(data=ug,
          color="#586e75",
          size=.3,
          aes(fill=logpop),
          show.legend=T) +
    scale_fill_gradientn(colors=rev(pal1),
                         na.value="white",
                         limits=c(7.5,12.9),
                         values=c(0,1),
                         name="Log \nPopulation") +
    coord_sf(ylim = c(0.10,0.51), xlim=c(32.39, 32.92)) +
    theme_map() +
    theme(legend.direction="vertical",
          legend.position=c(1,.25),
          plot.margin=unit(c(0,1.6,0,0),"cm")) +
    ggtitle("B: Census Population Data")  

(p.rast + p.chl)

kam_list <- st_intersects(ug, polygon)

kam_id_index <- sapply(kam_list, function(x) {
    ifelse(length(x) > 0, 1, 0)})

ug.kam <- ug[which(kam_id_index==1),]
    
plot(st_geometry(ug.kam))

id_kam <- unique(ug.kam$id)

df_totals <- ug %>%
    as.data.frame() %>%
    group_by(id) %>%
    summarize(Population = Population[1],
              twomeals = twomeals[1],
              tabooda = tabooda[1],
              subsfarm = subsfarm[1]) %>%
    arrange(id) %>%
    filter(!is.na(Population))


df <- read_csv("data/big/raster_values.csv") %>%
    filter(id %in% df_totals$id) %>%
    left_join(df_totals)

rescale <- function(x, M){
    M*x/sum(x)
}

nn_list <- st_intersects(ug, ug)

mse_list <- list()
for (k in 1:25){
    mse_list[[k]] <- list()
}

stack_est <- ug_stack[[1:(25+1)]]

for (s in id_kam){
    print(paste0("Subdistrict ", which(id_kam==s), " of ",
                 length(id_kam)))
    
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

    stack_est[[1]][df_y$raster_id] <- mat_y

    for (i in 1:25){
        
        rf <- ranger::ranger(x=mat_x, y=mat_y,
                             num.trees=200, num.threads=4, 
                             min.node.size=5, write.forest=T)

        df_y <- df_y %>%
            ungroup() %>%
            mutate(pred = predict(rf, mat_x)$predictions) %>%
            group_by(id) %>%
            mutate(y0 = rescale(pred, Population))

        mat_y <- df_y$y0 %>%
            as.vector()

        stack_est[[i+1]][df_y$raster_id] <- mat_y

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
                             num.trees=200, num.threads=4, 
                             min.node.size=5, write.forest=T)

        mat_x_oos <- df_id %>%
            filter(id == s) %>%            
            dplyr::select(-id, -raster_id, -Population) %>%
            as.matrix()

 
        pred_oos <- log(sum(predict(rf, mat_x_oos)$predictions))

        pop_oos <- log(df_y$Population[df_y$id == s][1])

        mse_list[[i]][[which(id_kam==s)]] <- (pred_oos-pop_oos)^2
    }
}


stack_est_gg  <- crop(stack_est, st_buffer(polygon, .5))

df.oos <- data.frame(iteration=rep(seq(1:25), each=length(id_kam)+1),
                     error=rep(0,(length(id_kam)+1)*25),
                     mean=rep(c(rep("Squared log error",
                                    length(id_kam)),
                                "Mean squared log error"), 25))

for (k in 1:25){
    df.oos$error[df.oos$iteration==k] <- c(unlist(mse_list[[k]]), mean(unlist(mse_list[[k]])))
}


plot_fun <- function(iter){
   
    ## min <- ifelse(log(raster(stack_est_gg, iter+1)@data@min)==-Inf,
    ##               3, log(raster(stack_est_gg, iter+1)@data@min))
    ## max <- log(raster(stack_est_gg, iter+1)@data@max)
    min <- 2.5
    max <- 9
    p.est <- ggR(log(raster(stack_est_gg, iter+1)), geom_raster=T) +
        geom_raster(interpolate=T) + 
        scale_fill_gradientn(colors=rev(pal1),
                             na.value="white",
                             limits=c(min,max),
                             values=c(0,1),
                             name="Log \nPopulation") +
        geom_sf(data=ug, alpha=0, color="#586e75", size=.2) +    
        theme_map() +
        theme(legend.direction="vertical",
              legend.position=c(1,.25),
              plot.margin=unit(c(0,1.6,0,0),"cm")) +
        ggtitle(paste0("D: Disaggregated Population")) +
        coord_sf(ylim = c(0.10,0.51), xlim=c(32.39, 32.92)) 

    p.oos <- ggplot(df.oos[df.oos$iteration <= iter,]) +
        geom_point(aes(x=iteration, y=error, color=mean, shape=mean,
                       size=mean, alpha=mean)) +
        scale_x_continuous(limit=c(0, 25+1), expand=c(0, 0)) +
        scale_y_continuous(limit=c(0, 1.8), expand=c(0, 0)) +
        scale_shape_manual(values=rev(c("circle", "square")))+
        scale_size_manual(values=rev(c(1, 3))) +
        scale_alpha_manual(values=rev(c(.3, 1))) +
        scale_color_manual(values=rev(c("black", "red"))) +        
        geom_hline(yintercept=0) + geom_vline(xintercept=0) +
        ggtitle(paste0("C: Out of Sample MSE")) +
        xlab("Iteration k") + ylab("Squared log error") +
        theme_map() +
        theme(axis.title.x = element_text(),
              axis.text.x  = element_text(),
              axis.title.y = element_text(),
              axis.text.y  = element_text(),
              plot.margin=unit(c(0,.1,0,.1),"cm"),
              legend.position=c(.55,.65),
              legend.title=element_blank())

    return((p.rast + p.chl) / (p.oos + p.est))
}

plot_fun(20)

## for (i in 0:25){
##     ggsave(filename=paste0("figures/est",i,".png"), plot=plot_fun(i))
## }

## convert -resize 50% -delay 75 -loop 150 est0.png est1.png est2.png est3.png est4.png est5.png est6.png est7.png est8.png est9.png est10.png est11.png est12.png est13.png est14.png est15.png est16.png est17.png est18.png est19.png est20.png est21.png est22.png est23.png est24.png est25.png est.gif


###########
## Tabooda
###########

tabooda_est <- raster(ug_stack, 1)

for (s in id_kam){
    print(paste0("Subdistrict ", which(id_kam==s), " of ",
                 length(id_kam)))
    
    index <- which(ug$id == s)[1]

    nn_id <- ug$id[nn_list[[index]]]

    df_id  <- df %>%
        filter(id %in% nn_id)

    df_y <- df_id %>%
        dplyr::select(id, tabooda, raster_id) %>%
        add_column(y0 = runif(dim(df_id)[1]),
                   pred=0) %>%
        group_by(id) %>%
        mutate(y0 = rescale(y0, tabooda))

    mat_x <- df_id %>%
        dplyr::select(-id, -raster_id, -tabooda, -twomeals,
                      -Population, -subsfarm) %>%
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
            mutate(y0 = rescale(pred, tabooda))

        mat_y <- df_y$y0 %>%
            as.vector()

        if (i == 25){
            tabooda_est[df_y$raster_id] <- mat_y
        }
    }
}


###########
## Twomeals
###########

twomeals_est <- raster(ug_stack, 1)

for (s in id_kam){
    print(paste0("Subdistrict ", which(id_kam==s), " of ",
                 length(id_kam)))
    
    index <- which(ug$id == s)[1]

    nn_id <- ug$id[nn_list[[index]]]

    df_id  <- df %>%
        filter(id %in% nn_id)

    df_y <- df_id %>%
        dplyr::select(id, twomeals, raster_id) %>%
        add_column(y0 = runif(dim(df_id)[1]),
                   pred=0) %>%
        group_by(id) %>%
        mutate(y0 = rescale(y0, twomeals))

    mat_x <- df_id %>%
        dplyr::select(-id, -raster_id, -tabooda, -twomeals,
                      -Population, -subsfarm) %>%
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
            mutate(y0 = rescale(pred, twomeals))

        mat_y <- df_y$y0 %>%
            as.vector()

        if (i == 25){
            twomeals_est[df_y$raster_id] <- mat_y
        }
    }
}


###########
## Subsfarm
###########

subsfarm_est <- raster(ug_stack, 1)

for (s in id_kam){
    print(paste0("Subdistrict ", which(id_kam==s), " of ",
                 length(id_kam)))
    
    index <- which(ug$id == s)[1]

    nn_id <- ug$id[nn_list[[index]]]

    df_id  <- df %>%
        filter(id %in% nn_id)

    df_y <- df_id %>%
        dplyr::select(id, subsfarm, raster_id) %>%
        add_column(y0 = runif(dim(df_id)[1]),
                   pred=0) %>%
        group_by(id) %>%
        mutate(y0 = rescale(y0, subsfarm))

    mat_x <- df_id %>%
        dplyr::select(-id, -raster_id, -subsfarm, -twomeals,
                      -Population, -subsfarm) %>%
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
            mutate(y0 = rescale(pred, subsfarm))

        mat_y <- df_y$y0 %>%
            as.vector()

        if (i == 25){
            subsfarm_est[df_y$raster_id] <- mat_y
        }
    }
}



p.pop <- ggR(log(raster(stack_est_gg, 26)), geom_raster=T) +
        geom_raster(interpolate=T) + 
        scale_fill_gradientn(colors=rev(pal1),
                             na.value="white",
                             limits=c(2.5,9),
                             values=c(0,1),
                             name="Log \nCount") +
        geom_sf(data=ug, alpha=0, color="#586e75", size=.2) +    
        theme_map() +
        theme(legend.direction="vertical",
              legend.position=c(1,.25),
              plot.margin=unit(c(0,1.6,0,0),"cm")) +
        ggtitle(paste0("Population")) +
        coord_sf(ylim = c(0.10,0.51), xlim=c(32.39, 32.92)) 

tabooda_est_gg  <- crop(tabooda_est, st_buffer(polygon, .5))

p.tabooda <- ggR(log(tabooda_est_gg), geom_raster=T) +
        geom_raster(interpolate=T) + 
        scale_fill_gradientn(colors=rev(pal1),
                             na.value="white",
                             limits=c(1.5,5.4),
                             values=c(0,1),
                             name="Log \nCount") +
        geom_sf(data=ug, alpha=0, color="#586e75", size=.2) +    
        theme_map() +
        theme(legend.direction="vertical",
              legend.position=c(1,.25),
              plot.margin=unit(c(0,1.6,0,0),"cm")) +
        ggtitle(paste0("Tabooda Usage")) +
        coord_sf(ylim = c(0.10,0.51), xlim=c(32.39, 32.92)) 

twomeals_est_gg  <- crop(twomeals_est, st_buffer(polygon, .5))

p.twomeals <- ggR(log(twomeals_est_gg), geom_raster=T) +
        geom_raster(interpolate=T) + 
        scale_fill_gradientn(colors=rev(pal1),
                             na.value="white",
                             limits=c(1.5,5.4),
                             values=c(0,1),
                             name="Log \nCount") +
        geom_sf(data=ug, alpha=0, color="#586e75", size=.2) +    
        theme_map() +
        theme(legend.direction="vertical",
              legend.position=c(1,.25),
              plot.margin=unit(c(0,1.6,0,0),"cm")) +
        ggtitle(paste0("Fewer than Two Meals per Day")) +
        coord_sf(ylim = c(0.10,0.51), xlim=c(32.39, 32.92)) 

subsfarm_est_gg  <- crop(subsfarm_est, st_buffer(polygon, .5))

p.subsfarm <- ggR(log(subsfarm_est_gg), geom_raster=T) +
        geom_raster(interpolate=T) + 
        scale_fill_gradientn(colors=rev(pal1),
                             na.value="white",
                             limits=c(1.5,5.4),
                             values=c(0,1),
                             name="Log \nCount") +
        geom_sf(data=ug, alpha=0, color="#586e75", size=.2) +    
        theme_map() +
        theme(legend.direction="vertical",
              legend.position=c(1,.25),
              plot.margin=unit(c(0,1.6,0,0),"cm")) +
        ggtitle(paste0("Substistance Farming")) +
        coord_sf(ylim = c(0.10,0.51), xlim=c(32.39, 32.92)) 

p.ests <- (p.pop + p.tabooda) / (p.twomeals + p.subsfarm)

ggsave(filename="figures/kampala_ests.png", plot=p.ests)
