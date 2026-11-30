if (!exists("run.tag")) run.tag <- "_AA_AW_2021_2026_v3b" # output-name tag; set in flow.evaluation.batch_V1.R
# Builds the Filtered dataframe:

# The Diel analysis is currently set up by CCC threshold:
library(ggpubr)
library(ggplot2)
library(tidyverse)
library(gtools)
library(ggplot2)
library(ggpmisc)

source(fs::path(DirRepo.eval,'functions/calc.diel.R' ))
metadata <- read.csv(paste0(localdir, "/Ameriflux_NEON field-sites.csv")) 
site.list <- metadata$Site_Id.NEON %>% unique

# Need to bring in new canopy file with all the canopy_L1 options
canopy.info <- read.csv(file.path(paste(localdir, "canopy_commbined.csv", sep="/"))) %>% distinct

# Data Prep:
approach.df <- data.frame( Approach=c("MBR", "AE", "WP"))

canopy <- read.csv(file.path(paste(localdir, "canopy_commbined.csv", sep="/"))) %>% 
  cross_join(approach.df ) %>% 
  distinct %>% mutate(RelativeDistB = MeasurementHeight_m_B - CanopyHeight, 
                      RelativeDistA = MeasurementHeight_m_A - CanopyHeight, 
                      MeasurementDist = MeasurementHeight_m_A - MeasurementHeight_m_B) %>% 
  filter(Canopy_L1 != "WW") %>% select(Site, Canopy_L1, dLevelsAminusB, Approach)


SITE_DATA_FILTERED <- list() # Save all the data here:
SITES_MBR_9min_FILTER <- list()
SITES_AE_9min_FILTER <- list()
SITES_WP_9min_FILTER <- list()

# Filtered Data:
for( site in site.list){
  
  print(paste("Working on " , site))
  
  message( paste("Importing the data for ", site))
  
  localdir.site <- paste(localdir, "/NEON_GradientFlux_Data_Filter/", site, sep="" )
  
  load(paste(localdir.site, "/", site, paste0("_FILTER", run.tag, ".RData"), sep=""))
  
  canopy.sub <- canopy %>% filter( Site == site) %>% select(Site, dLevelsAminusB, Approach)
 
  MBR_9min_FILTER_canopy <- canopy.sub %>% filter( Approach == "MBR") %>% 
    full_join( MBR_9min_FILTER , by = c('dLevelsAminusB'), relationship = "many-to-many")  %>% 
    select( timeEnd_A, timeBgn_B, timeEndA.local,FG_mean ,Approach, Canopy_L1, gas, 
            TowerPosition_A, TowerPosition_B,  EC_mean, cross_grad_flag, dLevelsAminusB)
 
  WP_9min_FILTER_canopy <- canopy.sub %>% filter( Approach == "WP") %>% 
    full_join( WP_9min_FILTER , by = c('dLevelsAminusB'), relationship = "many-to-many" )  %>% 
    select( timeEnd_A, timeBgn_B, timeEndA.local,FG_mean ,Approach, Canopy_L1, gas, 
            TowerPosition_A, TowerPosition_B,  EC_mean, cross_grad_flag, dLevelsAminusB)
  
  AE_9min_FILTER_canopy <- canopy.sub %>% 
    filter( Approach == "AE") %>% 
    full_join( AE_9min_FILTER , by = c('dLevelsAminusB'), 
               relationship = "many-to-many")  %>% 
    select( timeEnd_A, timeBgn_B, timeEndA.local,FG_mean, Approach, Canopy_L1, gas, 
            TowerPosition_A, TowerPosition_B,  EC_mean, cross_grad_flag, dLevelsAminusB)
  
  Data <- rbind( MBR_9min_FILTER_canopy,  AE_9min_FILTER_canopy, WP_9min_FILTER_canopy) %>% as.data.frame() 
 
  SITE_DATA_FILTERED[[site]] <- Data
  
  SITES_MBR_9min_FILTER[[site]] <- MBR_9min_FILTER_canopy
  SITES_AE_9min_FILTER[[site]] <- AE_9min_FILTER_canopy
  SITES_WP_9min_FILTER[[site]] <- WP_9min_FILTER_canopy
}

print("Create Site List by approach and reports")

# REPORTS: ####

filter.report.CO2 <- data.frame()
filter.report.stability.CO2 <- data.frame()

filter.report.H2O <- data.frame()
filter.report.stability.H2O <- data.frame()

#  filter report
for( site in site.list){
  
  print( site)
  
  # Load the files:
  localdir.site <- paste(localdir, "/NEON_GradientFlux_Data_Filter/", site, sep="" )
  
  files.CO2 <- paste(site, paste0("_9min.report.CO2", run.tag, ".csv"), sep = "")
  
  report.CO2 <- read.csv( paste( localdir.site,"/", files.CO2, sep="" ))
  
  filter.report.CO2 <- rbind(filter.report.CO2,  report.CO2 )
  
  files.H2O <- paste(site, paste0("_9min.report.H2O", run.tag, ".csv"), sep = "")
  
  report.H2O <- read.csv( paste( localdir.site,"/", files.H2O, sep="" ))
  
  filter.report.H2O <- rbind(filter.report.H2O,  report.H2O )
  
  message("Done with ", site)
}
# Report with Stability
for( site in site.list){
  
  print( site)
  
  # Load the files:
  localdir.site <- paste(localdir, "/NEON_GradientFlux_Data_Filter/", site, sep="" )
  
  files.CO2 <- paste(site, paste0("_9min.report.stability.CO2", run.tag, ".csv"), sep = "")
  report.CO2 <- read.csv( paste( localdir.site,"/", files.CO2, sep="" ))
  filter.report.stability.CO2 <- rbind(filter.report.stability.CO2,  report.CO2 )
  
  files.H2O <- paste(site, paste0("_9min.report.stability.H2O", run.tag, ".csv"), sep = "")
  report.H2O <- read.csv( paste( localdir.site,"/", files.H2O, sep="" ))
  filter.report.stability.H2O <- rbind(filter.report.stability.H2O,  report.H2O )
  
  message("Done with ", site)
}