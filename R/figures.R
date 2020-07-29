library(tidyverse)
library(raster)
library(RColorBrewer)
library(ggthemes)
library(RStoolbox)
library(patchwork)
library(rasterVis)
library(sf)
library(fasterize)
library(stargazer)
library(starpolishr)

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
    xlab(label="Census Count of People Consuming Two or more Meals per Day (log)") +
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
    ggtitle("Two or More Meals per Day") +    
    theme(legend.title=element_blank(),
          legend.position="none")
## p.twomeals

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
## p.subsfarm

p.oos <- (p.pop + p.tabooda) / (p.twomeals + p.subsfarm)

ggsave(filename="figures/oos_scatter.png", plot=p.oos,
       width=11, height=9.5)


p.corr <- ggplot(df_err) +
    geom_point(aes(x=pop_err, y=twomeals_err))
## p.corr

summary(lm(pop_err ~ subsfarm_err, data=df_err))


est_stack <- stack(raster("data/Population_rast.tif"),
                   raster("data/tabooda_rast.tif"),
                   raster("data/twomeals_rast.tif"),
                   raster("data/subsfarm_rast.tif"))

ug <- st_read("data/gis/merged/uganda_merged.shp") %>%
    st_transform(crs(est_stack)) %>%
    mutate(id = as.numeric(as.factor(paste0(County, Subcounty))),
           logpop = log(Population))


light <- raster("data/viirs_uganda.tif")
id_rast <- fasterize(ug, light, field="id")


est_id <- stack(raster(est_stack, 1), light, id_rast)
names(est_id)  <- c("pop", "light", "id")

df_t_dist <- getValues(est_id) %>%
    as_tibble() %>%
    filter(!is.na(pop), pop>=1) %>%    
    mutate(light = light - min(light) + .01, 
           LN = sum(light),
           LbarN = LN/sum(pop)) %>%    
    group_by(id) %>%
    mutate(LbarDj = sum(light)/sum(pop),
           LbarP = light/pop,
           logLPoverLD = log(LbarP/LbarDj),
           LD = sum(light),
           Tp = (light/LN)*logLPoverLD,
           Td = (LD/LN)*log(LbarDj/LbarN),
           Tp_uw = (light/LD)*log(light/LbarDj)) %>%
    summarize(Tp = sum(Tp),
              Td = Td[1],
              Tp_uw = sum(Tp_uw),
              light = sum(light),
              lightpc = log(light/n()))

T.t.between <- sum(df_t_dist$Td)
T.t.within <- sum(df_t_dist$Tp)

ug2 <- ug %>%
    left_join(df_t_dist) %>%
    mutate(lTp = log(Tp),
           area=as.numeric(st_area(ug)))

pal1 <-  rev(brewer.pal(9, "YlOrRd"))

p.percap <- ggplot() +
    geom_sf(data=ug2,
          color="#586e75",
          size=.2,
          aes(fill=lightpc),
          show.legend=T) + 
    scale_fill_gradientn(colors=rev(pal1),
                         na.value="white",
                         values=c(0,1),
                         name="") +
    theme_map() +
    theme(legend.direction="vertical",
          legend.position=c(.05,.65)) +
    ggtitle("A: Subcounty Average Light Per Capita (Log)")
## p.percap

p.theil <- ggplot() +
    geom_sf(data=ug2,
          color="#586e75",
          size=.2,
          aes(fill=Tp_uw),
          show.legend=T) + 
    scale_fill_gradientn(colors=rev(pal1),
                         na.value="white",
                         values=c(0,1),
                         name="") +
    theme_map() +
    theme(legend.direction="vertical",
          legend.position=c(.05,.65)) +
    ggtitle("B: Within Subcounty Theil Index")  

percap <- light/raster(est_stack, 1)

lpc <- log(percap)

## p.percap <- ggR(lpc, geom_raster=T) +
##     geom_raster(interpolate=T) + 
##     scale_fill_gradientn(colors=rev(pal1),
##                          na.value="white",
##                          values=c(0,1)) +
##     geom_sf(data=ug,
##           color="#586e75",
##           size=.1,
##           fill=alpha("red", 0)) + 
##     theme_map() +
##     theme(legend.direction="vertical",
##           legend.position=c(.05,.65),
##           legend.title=element_blank()) +
##     ggtitle("A: Log Per Capita Luminosity Estimates")

## p.percap + p.theil

## ggsave(filename="figures/theil.png", plot=(p.percap+p.theil),
##        width=9, height=5)

lkuz <- lm(lTp ~ log(light/Population), data=ug2)
b1kuz <- round(summary(lkuz)$coefficients,2)[2, 1:2]

p.k <- ggplot(ug2, aes(x=log(light/Population), y=lTp)) +
    geom_point() +
    geom_smooth(method="lm") + 
    xlab("Per capita luminosity") +
    ylab("Log within-subcounty Theil index") +
    ggtitle("A: Luminosity Kuznets Curve") +
    labs(caption = paste0("slope = ", b1kuz[1],
                            " (", b1kuz[2], ")")) + 
    theme_bw()
## p.k

df_pix <- getValues(est_id) %>%
    as_tibble() %>%
    filter(!is.na(pop)) %>%    
    group_by(id) %>%
    summarize(pixels=n()) %>%
    right_join(ug2)

ldens <- lm(lTp ~ I(log(light/pixels)), data=df_pix)
b1dens <- round(summary(ldens)$coefficients,2)[2, 1:2]
    
p.dens  <- ggplot(df_pix ,aes(x=log(Population/pixels), y=lTp)) +
    geom_point() +
    xlab("Log population density") +
    ylab("Log within-subcounty Theil index") +
    geom_smooth(method="lm") +
    ggtitle("B: Population Density and Inequality") +
    labs(caption = paste0("slope = ", b1dens[1],
                            " (", b1dens[2], ")")) + 
    theme_bw()

## ggsave(filename="figures/kuznets.png", (p.k + p.dens),
##        width=9, height=5)





## Ventiles

df_vent <- getValues(est_id) %>%
    as_tibble() %>%
    mutate(raster_id = row_number()) %>%
    filter(!is.na(pop)) %>%
    mutate(lpc = light/pop) %>%
    arrange(lpc) %>%
    mutate(quantile = cumsum(pop)/sum(pop),
           q020 = as.numeric(quantile <= .2),
           q2040 = as.numeric(quantile <= .4 & quantile >= .2),
           q4060 = as.numeric(quantile >= .4 & quantile <= .6),
           q6080 = as.numeric(quantile >= .6 & quantile <= .8),
           q80100 = as.numeric(quantile >= .8),
           headcount = as.numeric(quantile <= .417),
           q90100 = as.numeric(quantile>=.9))

quant_rast <- raster(est_id, 1)
quant_rast[1:length(quant_rast)] <- NA
quant_rast[df_vent$raster_id] <- 0

quant_stack <- stack(quant_rast)
quant_stack[[1]][df_vent$raster_id[df_vent$q020==1]] <- 1
quant_stack <- stack(quant_stack, quant_rast)
quant_stack[[2]][df_vent$raster_id[df_vent$q2040==1]] <- 1
quant_stack <- stack(quant_stack, quant_rast)
quant_stack[[3]][df_vent$raster_id[df_vent$q4060==1]] <- 1
quant_stack <- stack(quant_stack, quant_rast)
quant_stack[[4]][df_vent$raster_id[df_vent$q6080==1]] <- 1
quant_stack <- stack(quant_stack, quant_rast)
quant_stack[[5]][df_vent$raster_id[df_vent$q80100==1]] <- 1
quant_stack <- stack(quant_stack, quant_rast)
quant_stack[[6]][df_vent$raster_id[df_vent$headcount==1]] <- 1
quant_stack <- stack(quant_stack, quant_rast)
quant_stack[[7]][df_vent$raster_id[df_vent$q90100==1]] <- 1

p.20 <- ggR(quant_stack[[1]], geom_raster=T) +
    geom_raster(interpolate=T) + 
    scale_fill_gradientn(colors=brewer.pal(7, "YlOrRd")[c(1,7)],
                         na.value="white",
                         name="") +
    theme_map() +
    theme(legend.position="none") + 
    ggtitle("A: Bottom 20%") 

p.40 <- ggR(quant_stack[[2]], geom_raster=T) +
    geom_raster(interpolate=T) + 
    scale_fill_gradientn(colors=brewer.pal(7, "YlOrRd")[c(1,7)],
                         na.value="white",
                         name="") +
    theme_map() +
    theme(legend.position="none") + 
    ggtitle("B: 20% to 40%")

p.60 <- ggR(quant_stack[[3]], geom_raster=T) +
    geom_raster(interpolate=T) + 
    scale_fill_gradientn(colors=brewer.pal(7, "YlOrRd")[c(1,7)],
                         na.value="white",
                         name="") +
    theme_map() +
    theme(legend.position="none") + 
    ggtitle("C: Middle 20%")

p.80 <- ggR(quant_stack[[4]], geom_raster=T) +
    geom_raster(interpolate=T) + 
    scale_fill_gradientn(colors=brewer.pal(7, "YlOrRd")[c(1,7)],
                         na.value="white",
                         name="") +
    theme_map() +
    theme(legend.position="none") + 
    ggtitle("D: 60% to 80%")

p.100 <- ggR(quant_stack[[5]], geom_raster=T) +
    geom_raster(interpolate=T) + 
    scale_fill_gradientn(colors=brewer.pal(7, "YlOrRd")[c(1,7)],
                         na.value="white",
                         name="") +
    theme_map() +
    theme(legend.position="none") + 
    ggtitle("E: Top 20%")

## (p.20 + p.40 + p.60) / (p.80 + p.100)

## ggsave(filename="figures/ventiles.png", (p.20 + p.40 + p.60) / (p.80 + p.100))


## Poverty

df_pov <- df_vent %>%
    group_by(id) %>%
    summarize(id_pop = sum(pop),
              lpc = sum(light)/id_pop,
              pov_pop = sum(pop[headcount==1]),
              head_rat = pov_pop/id_pop,
              dens = 4*id_pop/n()) 


p.pov <- ggplot(df_pov) +
    geom_point(aes(x=head_rat, y=log(lpc), size=dens),
               alpha=.3) +
    scale_radius(range=c(1,12)) +
    scale_size("Population density \nper square km") + 
    xlab("Pixel Headcount Ratio") +
    ylab("Subcounty Aggregate Light per Capita (log)") + 
    theme_bw() +
    theme(legend.position=c(.8, .8)) +
    ggtitle("A: Aggregate Light Per Capita and Headcount Ratios")
## p.pov
          
df_pov_quant <- df_pov %>%
    ungroup() %>%
    mutate(quantile = "0",
           quantile = ifelse(dens < quantile(dens, .2), "0-0.2", quantile),
           quantile = ifelse(dens < quantile(dens, .4) &
                           dens > quantile(dens, .2), "0.2-0.4", quantile),
           quantile = ifelse(dens < quantile(dens, .6) &
                           dens > quantile(dens, .4), "0.4-0.6", quantile),
           quantile = ifelse(dens < quantile(dens, .8) &
                           dens > quantile(dens, .6), "0.6-0.8", quantile),
           quantile = ifelse(dens > quantile(dens, .8), "0.8-1",
                             quantile)) %>%
    group_by(quantile) %>%
    summarize(pov_pop = sum(pov_pop),
              nonpov = sum(id_pop)-pov_pop) %>%
    gather(pov, pop, -quantile)

p.pov.bar <- ggplot(df_pov_quant) +
    geom_bar(aes(x=quantile, y=pop, fill=pov),
             stat="identity", position="fill", show.legend=F) +
    xlab("Population density quantile") +
    ylab("Percentage of population") +
    ## scale_fill_discrete("", labels=c("Non poor", "Poor")) +
    theme_bw() +
    geom_label(data=data.frame(x=c(1,1), y=c(.15,.5),
                               label=c("Poor", "Non poor")),
               aes(x, y, label=label)) +
    ggtitle("B: Headcount Ratio By Population Density")
## p.pov.bar

## ggsave(filename="figures/headcount.png", p.pov + p.pov.bar, height=5,
##        width=11)

df_othpov <- getValues(stack(est_stack,light,id_rast)) %>%
    as_tibble() %>%
    filter(!is.na(Population_rast)) %>%
    mutate(light = viirs_uganda - min(viirs_uganda) + .1,
           pop = Population_rast,
           tab = tabooda_rast,
           tm = twomeals_rast,
           subs = subsfarm_rast)

ltab0 <- lm(log(tab) ~ I(log(light)),
            data=df_othpov)
ltm0 <- lm(log(tm) ~ I(log(light)),
           data=df_othpov)
lsubs0 <- lm(log(subs) ~ I(log(light)),
            data=df_othpov)

ltab <- lm(log(tab) ~ I(log(light)) + I(log(pop)),
           data=df_othpov)

ltm <- lm(log(tm) ~ I(log(light)) + I(log(pop)),
           data=df_othpov)

lsubs <- lm(log(subs) ~ I(log(light)) + I(log(pop)),
           data=df_othpov)

stargazer(ltab0, ltab, ltm0, ltm, lsubs0, lsubs,
          omit=c("Constant"),    
          title="Luminosity as a Pixel-Level Predictor of Other Census Counts", 
          dep.var.labels=c("Tabooda", "$\\geq$ Two Meals", "Subsistance Farms"),
          keep.stat = c("n", "rsq"),
          header=F, table.placement="!t",
          no.space=F,
          covariate.labels=c("Luminosity", "Population"),
          label="tab:lights") %>%
    star_notes_tex(note.type = "threeparttable",
                   note = "$^{*}$p$<$0.1; $^{**}$p$<$0.05; $^{***}$p$<$0.01. All variables are in natural logs.") %>%
    star_tex_write(file="figures/tab_lights.tex")

#### Pollution

pol <- raster("data/big/gwr_pm25_2014.tif") %>%
    crop(extent(est_stack)) %>%
    resample(raster(est_stack,1), method="bilinear")

df_pol <- getValues(stack(raster(est_stack, 1), light, pol, id_rast)) %>%
    as_tibble() %>%
    rename(pop=Population_rast,
           light=viirs_uganda,
           pol=gwr_pm25_2014,
           id=layer) %>%
    filter(!is.na(pop)) %>%
    mutate(light = light - min(light) + .01)

df_pol_mean  <- df_pol %>%
    group_by(id) %>%
    summarize(id_mean = mean(pol),
              pop_mean = sum(pop*pol)/sum(pop))
    
    


df_t_pol <- df_pol %>%
    mutate(LN = sum(pol, na.rm=T),
           LbarN = LN/sum(pop, na.rm=T)) %>%    
    group_by(id) %>%
    mutate(LbarDj = sum(pol, na.rm=T)/sum(pop, na.rm=T),
           LbarP = pol/pop,
           logLPoverLD = log(LbarP/LbarDj),
           LD = sum(pol, na.rm=T),
           Tp = (pol/LN)*logLPoverLD,
           Td = (LD/LN)*log(LbarDj/LbarN),
           Tp_uw = (pol/LD)*log(pol/LbarDj)) %>%
    summarize(Tp = sum(Tp, na.rm=T),
              Td = Td[1],
              Tp_uw = sum(Tp_uw, na.rm=T),
              pol = mean(pol))

T.pol.within <- sum(df_t_pol$Tp)
T.pol.between <- sum(df_t_pol$Td)

ug1 <- ug %>%
    dplyr::select("id") %>%
    left_join(df_t_pol) %>%
    mutate(lTp = log(Tp),
           area=as.numeric(st_area(ug)))

pal1 <-  rev(brewer.pal(9, "YlOrRd"))
p.theil.pol <- ggplot() +
    geom_sf(data=ug1,
          color="#586e75",
          size=.2,
          aes(fill=pol),
          show.legend=T) + 
    scale_fill_gradientn(colors=rev(pal1),
                         na.value="white",
                         values=c(0,1),
                         name="") +
    theme_map() +
    theme(legend.direction="vertical",
          legend.position=c(.05,.65)) +
    ggtitle(expression("A: Mean Subcounty PM"[2.5]))  
## p.theil.pol

p.theil.pol1 <- ggplot() +
    geom_sf(data=ug1,
          color="#586e75",
          size=.2,
          aes(fill=Tp_uw),
          show.legend=T) + 
    scale_fill_gradientn(colors=rev(pal1),
                         na.value="white",
                         values=c(0,1),
                         name="") +
    theme_map() +
    theme(legend.direction="vertical",
          legend.position=c(.05,.65)) +
    ggtitle(expression(paste("B: Within Subcounty ",
                             PM[2.5],
                             " Inequality", sep="")))
## p.theil.pol1

## p.theil.pol + p.theil.pol1
ggsave("figures/pol_theil.png", p.theil.pol + p.theil.pol1,
       width=9, height=5)


p.pol <- ggplot(df_pol, aes(x=log(light/pop), y=pol)) +
    stat_summary_bin(shape="square", color="red", aes(fill="pol"), 
                     size=3, fun='mean', bins=200, geom='point',
                     show.legend=F) +
    ylab(expression("Binned PM"[2.5])) +
    xlab("Pixel luminosity per capita (log)") + 
    theme_bw()

ggsave("figures/pm25.png", p.pol, scale=.75)
