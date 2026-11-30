if (!exists("run.tag")) run.tag <- "_AA_AW_2021_2026_v3b" # output-name tag; set in flow.evaluation.batch_V1.R ("_AA_AW" = preprint run)
if (!exists("localdir")) localdir <- "/Volumes/MaloneLab/Research/FluxGradient"
if (!exists("DirRepo.eval")) DirRepo.eval <- "/Users/sm3466/Library/CloudStorage/Dropbox-YSE/Sparkle Malone/Research/FluxGradient/lterwg-flux-gradient-eval"

library(dplyr)
library(readr)
library(tidyr)

if (!exists("localdir")) localdir <- "/Volumes/MaloneLab/Research/FluxGradient"
if (!exists("figdir")) figdir <- paste0(DirRepo.eval, "/Figures/WF_Version1")

load(file.path(localdir, "NEON_GradientFlux_Data_Filter", paste0("SITES_One2One", run.tag, ".RData")))
# Site canopy height hc = NEON AOP lidar CHM mean (NEON site value at DCFS, KONA, LAJA, TREE without lidar), as in the manuscript
SITES_One2One <- SITES_One2One %>% mutate(canopyHeight_m = coalesce(CHM.mean, canopyHeight_m))

delta_z_site_detail_all <- SITES_One2One %>%
  mutate(delta_z = abs(MeasurementHeight_m_B - MeasurementHeight_m_A)) %>%
  filter(Canopy_L1 != "WW") %>%
  select(Site, Canopy_L1, Canopy_L2, gas, Approach, dLevelsAminusB, canopyHeight_m, delta_z, CCC, R2) %>%
  drop_na(delta_z, CCC, R2) %>%
  group_by(Site, Canopy_L1, Canopy_L2, gas, Approach) %>%
  group_modify(~ {
    d <- .x

    if (nrow(d) < 3 || dplyr::n_distinct(d$delta_z) < 2) {
      return(tibble(
        n_pairs = nrow(d),
        delta_z_min = min(d$delta_z),
        delta_z_max = max(d$delta_z),
        canopyHeight_m = mean(d$canopyHeight_m, na.rm = TRUE),
        CCC_mean = mean(d$CCC),
        R2_mean = mean(d$R2),
        CCC_slope = NA_real_,
        CCC_p = NA_real_,
        CCC_rho = NA_real_,
        R2_slope = NA_real_,
        R2_p = NA_real_,
        R2_rho = NA_real_
      ))
    }

    ccc_fit <- summary(lm(CCC ~ delta_z, data = d))$coefficients["delta_z", ]
    r2_fit <- summary(lm(R2 ~ delta_z, data = d))$coefficients["delta_z", ]

    tibble(
      n_pairs = nrow(d),
      delta_z_min = min(d$delta_z),
      delta_z_max = max(d$delta_z),
      canopyHeight_m = mean(d$canopyHeight_m, na.rm = TRUE),
      CCC_mean = mean(d$CCC),
      R2_mean = mean(d$R2),
      CCC_slope = unname(ccc_fit["Estimate"]),
      CCC_p = unname(ccc_fit["Pr(>|t|)"]),
      CCC_rho = suppressWarnings(cor(d$delta_z, d$CCC, method = "spearman")),
      R2_slope = unname(r2_fit["Estimate"]),
      R2_p = unname(r2_fit["Pr(>|t|)"]),
      R2_rho = suppressWarnings(cor(d$delta_z, d$R2, method = "spearman"))
    )
  }) %>%
  ungroup() %>%
  mutate(
    abs_CCC_slope = abs(CCC_slope),
    abs_R2_slope = abs(R2_slope)
  ) %>%
  arrange(Canopy_L2, desc(abs_CCC_slope), desc(abs_R2_slope), Site, gas, Approach)

delta_z_site_summary_all <- delta_z_site_detail_all %>%
  filter(!is.na(abs_CCC_slope) | !is.na(abs_R2_slope)) %>%
  group_by(Canopy_L2, Site) %>%
  summarise(
    combos_tested = n(),
    strongest_CCC_change = max(abs_CCC_slope, na.rm = TRUE),
    strongest_CCC_combo = paste(gas[which.max(abs_CCC_slope)], Approach[which.max(abs_CCC_slope)], sep = " / "),
    strongest_CCC_direction = if_else(CCC_slope[which.max(abs_CCC_slope)] < 0, "decrease", "increase"),
    strongest_R2_change = max(abs_R2_slope, na.rm = TRUE),
    strongest_R2_combo = paste(gas[which.max(abs_R2_slope)], Approach[which.max(abs_R2_slope)], sep = " / "),
    strongest_R2_direction = if_else(R2_slope[which.max(abs_R2_slope)] < 0, "decrease", "increase"),
    delta_z_min = min(delta_z_min, na.rm = TRUE),
    delta_z_max = max(delta_z_max, na.rm = TRUE),
    canopyHeight_m = mean(canopyHeight_m, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(Canopy_L2, desc(strongest_CCC_change), desc(strongest_R2_change), Site)

write_csv(delta_z_site_detail_all, file.path(figdir, paste0("delta_z_all_canopy_site_trend_detail", run.tag, ".csv")))
write_csv(delta_z_site_summary_all, file.path(figdir, paste0("delta_z_all_canopy_site_trend_summary", run.tag, ".csv")))
