# One set of row flags drives both the filter and its rejection report.
flux_filter_flags <- function(df, dConcSNR.min, approach) {
  df <- as.data.frame(df)
  if (approach != "MBR") {
    df$dConc.tracer <- dConcSNR.min
    df$dConc.tracer_sd <- 1
  }
  df %>%
    mutate(dConcSNR = abs(dConc) / dConc_sd,
           dConcTSNR = abs(dConc.tracer) / dConc.tracer_sd,
           flag.dConcSNR = as.integer(!coalesce(dConcSNR >= dConcSNR.min, FALSE)),
           flag.dConcTSNR = as.integer(!coalesce(dConcTSNR >= dConcSNR.min, FALSE)),
           flag.ustar_interp = as.integer(!coalesce(ustar_interp >= ustar_threshold, FALSE)),
           flag.missing = as.integer(is.na(dConcSNR) | is.na(dConcTSNR) |
                                     is.na(ustar_interp) | is.na(ustar_threshold)),
           flag.interaction.ALL = as.integer(flag.dConcSNR + flag.dConcTSNR + flag.ustar_interp > 0))
}
filter_fluxes <- function(df, dConcSNR.min, approach) {
  flux_filter_flags(df, dConcSNR.min, approach) %>%
    filter(TowerPosition_A != TowerPosition_B, flag.interaction.ALL == 0L) %>%
    select(-any_of(c("flag.dConcSNR", "flag.dConcTSNR", "flag.ustar_interp", "flag.missing", "flag.interaction.ALL")))
}

Apply.filter <- function( site.tibble,
                          dConcSNR.min, 
                          approach){
  
  sites <- names(site.tibble)
  site.tibble_FILTER <- list()
  
  for ( i in sites){
    print(i)
    filtered.data <- filter_fluxes( df = site.tibble[i],
                                    dConcSNR.min = dConcSNR.min,
                                    approach = approach) 
    
    filtered.data.new <- filtered.data %>% mutate(time='timeEnd_A', dLevelsAminusB.colname = 'dLevelsAminusB' )
    site.tibble_FILTER[i] <- list(filtered.data.new )
    
  }
  
  return(site.tibble_FILTER )  
}

# Percentages retain their existing names; counts reconcile with filter_fluxes().
flux_filter_report <- function(df, dConcSNR.min, approach, groups) {
  flux_filter_flags(df, dConcSNR.min, approach) %>%
    filter(TowerPosition_A != TowerPosition_B) %>%
    group_by(across(all_of(groups))) %>%
    summarise(total = n(),
              flag.ustar_interp = mean(flag.ustar_interp) * 100,
              flag.dConcTSNR = mean(flag.dConcTSNR) * 100,
              flag.dConcSNR = mean(flag.dConcSNR) * 100,
              flag.cross_grad = sum(cross_grad_flag, na.rm = TRUE) / n() * 100,
              rejected = sum(flag.interaction.ALL),
              retained = sum(flag.interaction.ALL == 0L),
              missing_inputs = sum(flag.missing),
              .groups = "drop") %>%
    mutate(flag.interaction.ALL = rejected / total * 100)
}
filter_report <- function(df, dConcSNR.min, approach) {
  flux_filter_report(df, dConcSNR.min, approach, "dLevelsAminusB")
}
filter_report_stability <- function(df, dConcSNR.min, approach) {
  flux_filter_report(df, dConcSNR.min, approach, c("dLevelsAminusB", "Stability_500"))
}

# Reconcile every stage, including spike removal, by gas and sampling-height pair.
filter_stage_report <- function(input, filtered, despiked, approach) {
  count_stage <- function(x, name) {
    x %>% filter(TowerPosition_A != TowerPosition_B) %>%
      count(gas, dLevelsAminusB, name = name)
  }
  count_stage(input, "input") %>%
    left_join(count_stage(filtered, "after_snr_ustar"), by = c("gas", "dLevelsAminusB")) %>%
    left_join(count_stage(despiked, "retained"), by = c("gas", "dLevelsAminusB")) %>%
    mutate(across(c(after_snr_ustar, retained), ~coalesce(.x, 0L)),
           rejected_snr_ustar = input - after_snr_ustar,
           rejected_spikes = after_snr_ustar - retained,
           rejected_total = input - retained,
           Approach = approach)
}

Generate.filter.report <- function( site.tibble,
                                    dConcSNR.min,
                                    approach){
  
  sites <- names(site.tibble)
  
  REPORT <- data.frame()
  
  for ( i in sites){
    print(i)
    
    filtered.data <- filter_report ( df = site.tibble[i],
                                     dConcSNR.min =  dConcSNR.min,
                                     approach = approach) %>% mutate(site = i)
    
    REPORT <-  REPORT %>% rbind(filtered.data )
    
  }
  
  
  return(REPORT  )  
}


# Gradient-flux spike removal ------------------------------------------------
# Applied after filter_fluxes(). Drops gradient fluxes (FG_mean) farther than
# k * MAD from the median, computed within gas x sampling-height pair x
# day/night x season strata. Stratifying matters: pooled across the diel cycle,
# the MAD is set by small night-time fluxes and real midday H2O peaks get removed
# (~25% of midday MBR H2O). Uses the GF only (no EC information).
# With k = 6, removes ~2-3% of filtered GF by day and by night (NEON 2021-2026).
# Strata with fewer than min.n values are left untouched.
despike_fluxes <- function(df, k = 6, flux.col = "FG_mean",
                           time.col = "timeEndA.local",
                           group.cols = c("gas", "dLevelsAminusB"),
                           day.hours = 7:18, by.season = TRUE, min.n = 20) {
  df <- as.data.frame(df)
  if (nrow(df) == 0) return(df)
  hr <- as.numeric(format(df[[time.col]], "%H"))
  mo <- as.numeric(format(df[[time.col]], "%m"))
  df$.daynight <- ifelse(hr %in% day.hours, "day", "night")
  df$.season <- if (by.season) {
    dplyr::case_when(mo %in% c(12, 1, 2) ~ "Winter", mo %in% 3:5 ~ "Spring",
                     mo %in% 6:8 ~ "Summer", TRUE ~ "Autumn")
  } else "all"
  df %>%
    group_by(across(all_of(c(group.cols, ".daynight", ".season")))) %>%
    mutate(.med = median(.data[[flux.col]], na.rm = TRUE),
           .mad = mad(.data[[flux.col]], na.rm = TRUE),
           .n = sum(!is.na(.data[[flux.col]]))) %>%
    filter(is.na(.data[[flux.col]]) | .n < min.n |
             abs(.data[[flux.col]] - .med) <= k * pmax(.mad, 1e-6)) %>%
    ungroup() %>%
    select(-.med, -.mad, -.n, -.daynight, -.season) %>%
    as.data.frame()
}
