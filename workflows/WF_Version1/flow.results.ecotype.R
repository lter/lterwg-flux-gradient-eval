if (!exists("run.tag")) run.tag <- "_AA_AW_2021_2026_v3b" # output-name tag of the manuscript run; set in flow.evaluation.batch_V1.R ("_AA_AW" = preprint run)
message("flow.results.ecotype.R: run.tag = ", run.tag, " (reads SITES_One2One", run.tag, ".RData)")
if (!exists("localdir")) localdir <- "/Volumes/MaloneLab/Research/FluxGradient"
if (!exists("DirRepo.eval")) DirRepo.eval <- "/Users/sm3466/Library/CloudStorage/Dropbox-YSE/Sparkle Malone/Research/FluxGradient/lterwg-flux-gradient-eval"

# Ecosystem Based Figures: 

library(tidyverse)
library(dplyr)
library(colorspace)
library(ggpubr)
library(ggplot2)

load(fs::path(localdir,paste0(paste0("/NEON_GradientFlux_Data_Filter/SITES_One2One", run.tag, ".RData"))))
load( fs::path(localdir,paste0(paste0("/NEON_GradientFlux_Data_Filter/SITE_DATA_FILTERED_CCC", run.tag, ".RData"))))

source(fs::path(DirRepo.eval,'workflows/flow.igbp.R'))

SITES_One2One_canopy <- SITES_One2One %>% left_join( metadata.igbp, by='Site') %>% 
  mutate(counter=1) %>% filter(CCC >= 0.5, Canopy_L1 != "WW") 

Summary.approach.ecotype <- SITES_One2One_canopy %>% reframe( .by=c(EcoType, gas), 
                                  Total.counter = sum(counter)) %>% 
  left_join(SITES_One2One_canopy %>% 
              reframe( .by=c(EcoType, gas, Approach), 
                       Approach.counter = sum(counter)),
          by= c('EcoType', 'gas')) %>% mutate(percent =Approach.counter/Total.counter*100 ) %>% 
  ggplot() +
  geom_col( aes( x = EcoType, y = percent , fill = Approach))  +
  labs(x = "",
       y = "Reliable Sampling Height Pairs (%)",
       title = "",
       fill = "Approach")  +
  theme_bw()  + scale_fill_manual(values=c("goldenrod", "aquamarine4", "darkmagenta"))  +
  facet_wrap(~gas, scales = "free_x")+
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust=1))+
  theme(strip.background = element_rect(fill = 'white'))




my_colors <- c("AA" = "violetred2" , "AW" = "salmon1")


# Canopy Level:

Summary.canopyL.ecotype <- SITES_One2One_canopy %>% reframe( .by=c(EcoType, gas), 
                                                              Total.counter = sum(counter)) %>% 
  left_join(SITES_One2One_canopy %>% 
              reframe( .by=c(EcoType, gas, Canopy_L1), 
                       Canopy_L1.counter = sum(counter)),
            by= c('EcoType', 'gas')) %>% mutate(percent =Canopy_L1.counter/Total.counter*100 ) %>% 
  ggplot() +
  geom_col( aes( x = EcoType, y = percent , fill = Canopy_L1))  +
  labs(x = "",
       y = "Reliable Sampling Height Pairs (%)",
       title = "",
       fill = "Canopy Level")  +
  theme_bw()  + scale_fill_manual(values=my_colors)  +
  facet_wrap(~gas, scales = "free_x")+
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust=1))+
  theme(strip.background = element_rect(fill = 'white'))




 
RSHP.CCC.ecotype <- SITES_One2One_canopy %>% filter(CCC >= 0.5) %>% ggplot() + 
  geom_boxplot( aes(x= EcoType, y= CCC)) + facet_wrap(~gas) + theme_bw() + 
  ylab("CCC (EC)") + xlab("")+
  theme(strip.background = element_rect(fill = 'white'))+
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust=1))




total.RSHP <- SITES_One2One_canopy %>% filter(CCC >= 0.5) %>% reframe( .by=c(Site, gas), 
                                                   Total.RSHP = sum(counter) %>% as.numeric) %>% left_join( SITES_One2One_canopy , by=c("Site", "gas")) %>% 
  reframe( .by=c( EcoType, gas), mean.rshp = mean(Total.RSHP, na.rm = T ),
           sd.rshp_p = sd(Total.RSHP, na.rm = T ) + mean.rshp,
           sd.rshp_m =  mean.rshp-sd(Total.RSHP, na.rm = T ) )

total.RSHP.plot <- total.RSHP %>% ggplot() + 
  geom_col(aes( x= EcoType, y=mean.rshp)) + 
  facet_wrap(~gas) + theme_bw() + ylab('Reliable Sampling Height Pairs (Site)') + 
  geom_errorbar(aes(x=EcoType, ymin=sd.rshp_m, ymax=sd.rshp_p),
                width=0.4, colour="orange", alpha=0.9, size=1.3) +
  theme(strip.background = element_rect(fill = 'white'))+
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust=1))+ xlab("")


eco.plot.final <- ggarrange( Summary.approach.ecotype ,
                             Summary.canopyL.ecotype ,
                             RSHP.CCC.ecotype,
                             total.RSHP.plot, labels=c("(a)", "(b)", "(c)", "(d)"))

# Panel (e): mean number of reliable flux values per site by ecosystem type (same counts as
# plot.flux.count.ecotype in flow.flux.counts.R: 9-min values of pairs with CCC >= 0.5, no CH4, no WW).
flux.counts.total <- bind_rows(lapply(names(SITE_DATA_FILTERED_CCC), function(site) {
  SITE_DATA_FILTERED_CCC[[site]] %>% filter(CCC >= 0.5, gas != "CH4") %>%
    mutate(count = as.numeric(!is.na(FG_mean))) %>% distinct() %>% filter(Canopy_L1 != "WW") %>%
    reframe(.by = gas, count.total = sum(count)) %>% mutate(Site = site)
}))
flux.counts.ecotype <- flux.counts.total %>% full_join(metadata.igbp, by = "Site") %>%
  reframe(.by = c(gas, EcoType), counts = mean(count.total, na.rm = TRUE), counts.SD = sd(count.total, na.rm = TRUE),
          counts.min = counts - counts.SD, counts.max = counts + counts.SD)
flux.count.plot <- flux.counts.ecotype %>% na.omit() %>%
  ggplot(aes(y = counts/10000, x = EcoType)) +
  geom_col(fill = "transparent", col = "black") +
  geom_errorbar(aes(ymin = counts.min/10000, ymax = counts.max/10000), width = 0.2, col = "red") +
  labs(y = expression(paste("Flux Measurements Site"^-1, "(Counts/10,000)")), x = "Ecosystem Type", title = "") +
  theme_bw() + facet_wrap(~gas, scales = "free_x") +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1), strip.background = element_rect(fill = "transparent"))

# Fig. A8 as it appears in the manuscript: panels (a)-(d) above panel (e).
figA8 <- ggarrange(eco.plot.final, ggarrange(flux.count.plot, labels = "(e)"), ncol = 1, heights = c(7, 4))
figA8.png <- paste0(DirRepo.eval, "/Figures/WF_Version1/Fig_A8_EcoType", run.tag, ".png")
ggsave(figA8.png, plot = figA8, width = 8, height = 11, units = "in")
message("Fig. A8 (a)-(e) written to ", figA8.png)

out.png <- paste0(DirRepo.eval, "/Figures/WF_Version1/EcoType_Results", run.tag, ".png")
ggsave(out.png, plot = eco.plot.final , width =8, height = 7, units = "in")
message("Fig. A8 (a)-(d) written to ", out.png, " (run.tag = ", run.tag, "); panel (e) is SamplingFluxesEcotype", run.tag, ".png from flow.flux.counts.R")


             
