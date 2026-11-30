# View site attributes and create a site visualization:

library(tidyverse)
library(sf)
library(rnaturalearth)   # country outlines (packaged Natural Earth 1:110m); replaces AOI

metadata <- read.csv(paste0(localdir, "/Ameriflux_NEON field-sites.csv")) %>% 
  mutate(EcoType = case_when( Vegetation.Abbreviation..IGBP. == 'ENF' ~ 'Forest',
                               Vegetation.Abbreviation..IGBP. == 'DBF' ~ 'Forest', 
                               Vegetation.Abbreviation..IGBP. == 'MF' ~ 'Forest',
                               Vegetation.Abbreviation..IGBP. == 'EBF' ~ 'Forest',
                               Vegetation.Abbreviation..IGBP. == 'SAV' ~ 'Forest',
                               Vegetation.Abbreviation..IGBP. == 'WET' ~ 'Wetland',
                               
                               Vegetation.Abbreviation..IGBP. == 'GRA' ~ 'Grassland',
                               
                               Vegetation.Abbreviation..IGBP. == 'CVM' ~ 'Cropland',
                               Vegetation.Abbreviation..IGBP. == 'CRO' ~ 'Cropland',
                               Vegetation.Abbreviation..IGBP. == 'OSH' ~ 'Shrubland')) %>% rename( Site = Site_Id.NEON)

site.att.sf <- st_as_sf(x = metadata,                         
               coords = c("Longitude..degrees.", "Latitude..degrees."),
               crs = 4326) 



summary.igbp <-  metadata %>% reframe( .by = c(Vegetation.Abbreviation..IGBP., EcoType), towers = length(Vegetation.Abbreviation..IGBP.))  %>% 
  reframe( .by = EcoType, towers = sum(towers))


canopy <- read.csv(file.path(paste(localdir, "canopy_commbined.csv", sep="/"))) %>% distinct
# Site canopy height hc = NEON AOP lidar CHM mean (NEON site value where no lidar), as in the manuscript (Fig. 1)
canopy <- canopy %>% mutate(canopyHeight_m = coalesce(CHM.mean, canopyHeight_m))

canopy.Ht <- canopy %>% reframe( .by= Site,
                         canopyHeight_m = mean(canopyHeight_m))

canopy.Ht$canopyHeight_m %>% range

plot.tower.counts <- ggplot(data=site.att.sf, aes(x=EcoType)) +
  geom_bar(stat="count", width=0.7, fill='black') + theme_bw() + ylab('Towers') +
  xlab('') + scale_y_continuous(breaks = scales::breaks_pretty(n = 5)) +
  theme(axis.text.x = element_text(size = 8))

site.att.sf.ht <- site.att.sf %>% left_join(canopy.Ht, by = 'Site')

N.America <- rnaturalearth::ne_countries(scale = 110, continent = "North America", returnclass = "sf")
# (AOI lookup of PR/USA was unused)

library(colorspace)
plot.map <- ggplot() + geom_sf(data = N.America) + 
  geom_sf(data = site.att.sf.ht,  aes( color = canopyHeight_m )) + 
  theme_bw() + 
  scale_color_continuous_sequential(palette = "Viridis", begin = 0.15, end = 0.9, name="Mean Canopy Height (m)" ) +
  theme(legend.position="top")
  
library(ggpubr)

canopy.ML <- canopy %>% mutate( Canopy_L1 = as.factor(Canopy_L1)) %>% reframe( .by=Canopy_L1,
                                 Count = length(Canopy_L1))

canopy.ML2 <- canopy %>% mutate( Canopy_L2 = as.factor(Canopy_L2)) %>% reframe( .by=Canopy_L2,
                                                                               Levels = length(Canopy_L2),  
                                                                               Towers = length(Site %>% unique),)

canopy.summary <- canopy %>% reframe( .by=Site, canopyHeight_m = mean(canopyHeight_m), EVI.mean= mean(EVI.mean),EVI.sd= mean(EVI.sd), NDVI.mean= mean(NDVI.mean), NDVI.sd= mean(NDVI.sd), LAI.mean= mean(LAI.sd), LAI.sd= mean(LAI.sd), CHM.sd = mean(CHM.sd), SDSDH.mean = mean(Cutoff05.SDSDH), TopRugosity= mean(Cutoff05.TopRugosity))

site.lter <- c('JORN', 'KONZ', 'HARV', 'GUAN')
canopy.summary.lter <- canopy.summary %>% filter( Site %in% site.lter)

plot.canopy <-  ggplot(data= canopy.summary.lter) + 
  geom_point( data= canopy.summary.lter, aes(x= canopyHeight_m, y = TopRugosity), shape=21, size=5) +
  geom_text(x= canopy.summary.lter$canopyHeight_m, 
            y = canopy.summary.lter$TopRugosity, 
            label= canopy.summary.lter$Site, position = "nudge",
            hjust = -0.7, vjust = -0.1, size=2, fontface=2) +
  geom_point( data= canopy.summary, aes(x= canopyHeight_m, y = TopRugosity, col = SDSDH.mean )) +
    scale_color_continuous_sequential(palette = "Plasma", begin = 0.15, end = 0.9) +
  ylab("Rugosity") + xlab("Mean Canopy Height (m)") +   
  labs(color = "Height Variance")  + theme_bw() + theme(legend.position = "top")


# Panel (b) is intentionally left blank: space for a conceptual drawing added after export
library(patchwork)
plot.drawing <- ggplot() + theme_void()

final.plot <- (plot.map + plot.drawing) / (plot.canopy + plot.tower.counts) +
  plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")") &
  theme(plot.tag = element_text(face = "bold", size = 14))

ggsave(paste0(DirRepo.eval, "/Figures/Map_plot", run.tag, ".png"), plot = final.plot, width = 7.6, height = 7, units = "in", bg = "white")

