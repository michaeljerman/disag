library(tidyverse)
library(raster)
library(RColorBrewer)
library(ggthemes)
library(RStoolbox)
library(patchwork)
library(rasterVis)
library(sf)
library(fasterize)

load("data/Population_oos_err.RData")

df_err <- data.frame(pop_pred = unlist(lapply(mse_list, function(x) x[1])),
                      pop = unlist(lapply(mse_list, function(x) x[2]))) %>%
    mutate(pop_err = pop_pred - pop)

load("data/tabooda_oos_err.RData")

df_err <- df_err %>%
    mutate(tabooda_pred = unlist(lapply(mse_list, function(x) x[1])),
           tabooda = unlist(lapply(mse_list, function(x) x[2]))) %>%
    mutate(tabooda_err = tabooda_pred - tabooda)

load("data/twomeals_oos_err.RData")

df_err <- df_err %>%
    mutate(twomeals_pred = unlist(lapply(mse_list, function(x) x[1])),
           twomeals = unlist(lapply(mse_list, function(x) x[2]))) %>%
    mutate(twomeals_err = twomeals_pred - twomeals)

load("data/subsfarm_oos_err.RData")

df_err <- df_err %>%
    mutate(subsfarm_pred = unlist(lapply(mse_list, function(x) x[1])),
           subsfarm = unlist(lapply(mse_list, function(x) x[2]))) %>%
    mutate(subsfarm_err = subsfarm_pred - subsfarm)

p.pop <- ggplot(df_err, aes(x=pop, y=pop_pred)) + 
    geom_point(alpha=.2, color="black", aes(fill="Binned OOS log error"),
               size=1) +
    geom_abline(intercept=0, slope=1, lty="dashed") + 
    stat_summary_bin(shape="square", color="red", aes(fill="Error"), 
                     size=3, fun='mean', bins=15, geom='point') +
    ## scale_x_continuous(limits=c(3,10), expand=c(0,0)) +
    ## scale_y_continuous(limits=c(3,10), expand=c(0,0)) +
    xlab(label="Census Population (log)") +
    ylab(label="Out of Sample Estimated Population (log)") + 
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
    ggtitle("Population") +
    theme(legend.title=element_blank(),
          legend.position=c(.2,.85))

p.tabooda <- ggplot(df_err[df_err$tabooda > 3,],
                    aes(x=tabooda, y=tabooda_pred)) + 
    geom_point(alpha=.2, color="black", aes(fill="Binned OOS log error"),
               size=1) +
    geom_abline(intercept=0, slope=1, lty="dashed") + 
    stat_summary_bin(shape="square", color="red", aes(fill="Error"), 
                     size=3, fun='mean', bins=15, geom='point') +
    ## scale_x_continuous(limits=c(3,10), expand=c(0,0)) +
    ## scale_y_continuous(limits=c(3,10), expand=c(0,0)) +
    xlab(label="Census Tabooda Counts (log)") +
    ylab(label="Out of Sample Estimated Tabooda Counts (log)") + 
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
    ggtitle("Tabooda Usage") +
    theme(legend.title=element_blank(),
          legend.position="none")


p.twomeals <- ggplot(df_err[df_err$twomeals < 9,],
                    aes(x=twomeals, y=twomeals_pred)) + 
    geom_point(alpha=.2, color="black", aes(fill="Binned OOS log error"),
               size=1) +
    geom_abline(intercept=0, slope=1, lty="dashed") + 
    stat_summary_bin(shape="square", color="red", aes(fill="Error"), 
                     size=3, fun='mean', bins=15, geom='point') +
    ## scale_x_continuous(limits=c(3,10), expand=c(0,0)) +
    ## scale_y_continuous(limits=c(3,10), expand=c(0,0)) +
    xlab(label="Census Count of People with Fewer than Two Meals per Day (log)") +
    ylab(label="Out of Sample Estimated Counts (log)") + 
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
    ggtitle("Fewer Than Two Meals per Day") +    
    theme(legend.title=element_blank(),
          legend.position="none")
p.twomeals

p.subsfarm <- ggplot(df_err[df_err$subsfarm > 4.5,],
                    aes(x=subsfarm, y=subsfarm_pred)) + 
    geom_point(alpha=.2, color="black", aes(fill="Binned OOS log error"),
               size=1) +
    geom_abline(intercept=0, slope=1, lty="dashed") + 
    stat_summary_bin(shape="square", color="red", aes(fill="Error"), 
                     size=3, fun='mean', bins=15, geom='point') +
    ## scale_x_continuous(limits=c(3,10), expand=c(0,0)) +
    ## scale_y_continuous(limits=c(3,10), expand=c(0,0)) +
    xlab(label="Census Subsistence Farmer Counts (log)") +
    ylab(label="Out of Sample Estimated Subsistence Farmer Counts (log)") + 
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
    ggtitle("Subsistence Farmers") +    
    theme(legend.title=element_blank(),
          legend.position="none")
p.subsfarm

p.oos <- (p.pop + p.tabooda) / (p.twomeals + p.subsfarm)

ggsave(filename="figures/oos_scatter.png", plot=p.oos, scale=1.3)


p.corr <- ggplot(df_err) +
    geom_point(aes(x=pop_err, y=twomeals_err))
p.corr

summary(lm(pop_err ~ subsfarm_err, data=df_err))


ug <- st_read("data/gis/merged/uganda_merged.shp") %>%
    st_transform(crs(ug_stack)) %>%
    mutate(id = as.numeric(as.factor(paste0(County, Subcounty))),
           logpop = log(Population),
           area = as.numeric(st_area(ug)))

est_stack <- stack(raster("data/Population_rast.tif"),
                   raster("data/tabooda_rast.tif"),
                   raster("data/twomeals_rast.tif"),
                   raster("data/subsfarm_rast.tif"))

light <- raster("data/viirs_uganda.tif")
id_rast <- fasterize(ug, light, field="id")

percap <- light/raster(est_stack, 1)


