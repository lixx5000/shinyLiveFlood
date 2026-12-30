# load 15 watersheds' data. 
# There are 15 watersheds: 
# BlueEarth, 


# load shapefiles. 
library(sf)
library(leaflet)
library(data.table)
library(ggplot2)
library(dplyr)


# platform-independent loading shp file
wtsd_shp_lst <- st_read(
  file.path("data", "prj_shp", "HUC8.shp"),
  quiet = TRUE
)



# load monthly data=============
load_mnth_data <- function(DATA_FLD){
  
  watersheds <- strsplit(list.files(DATA_FLD), ".csv")
  
  loaded_df <- lapply(setNames(watersheds, watersheds), FUN = function(x){
    
    df <- fread(paste0(DATA_FLD, x, ".csv"))
    df[, DateTime:=as.Date(DateTime)]
    
    df
  })
  
  loaded_df
  
}


rcp45 <- load_mnth_data(DATA_FLD = ".\\data\\rcp45\\")
rcp85 <- load_mnth_data(DATA_FLD = ".\\data\\rcp85\\")
historical_q <- load_mnth_data(DATA_FLD = ".\\data\\historical\\")



# flood statistics. ============
df_peak_streamflow <- fread("./data/flood_stats/peak_streamflow.csv")
df_ff_analyses <- fread("./data/flood_stats/peak_ff_analyses.csv")

# force the site to be the same field name. => name
setnames(df_peak_streamflow, old = "site_name", new = "name")
setnames(df_ff_analyses, old = "site", new = "name")


# change the above table entries and then add those data into the server.R
lookup <- data.table(old = c("kettle", "lesueur", "blue_earth", "watonwan", "little_fork", "snake", "zumbro", 
                             "wild_rice", "cloquet", "crow", "two_rivers", "sauk", "cloq_5915", "cloq_5916", "cloq_5917"),
                     new = c("KettleRiverModels", "LeSueur", "BlueEarth", "Watonwan", "LittleFork", "SnakeSE", "Zumbro", 
                             "WildRiceMarsh", 
                             "Cloquet", "SFCrow",
                             "TwoRivers", 
                             "Sauk", "cloq_5915", "cloq_5916", "cloq_5917"
                     ))
df_peak_streamflow[lookup, on = .(name = old), name := i.new]
df_ff_analyses[lookup, on = .(name = old), name := i.new]


# flood frequency plots: 
plot_peak_time_series <- function(site_nm, df_peak_data, df_peak_ff, append_historic) {
  
  #' @description
  #' Plot annual peak streamflow for RCP4.5 and RCP8.5 together with
  #' stationary or nonstationary mean peak flow.
  #'
  #' @param site_nm Site name from the peak data file.
  #' @param df_peak_data data.table containing:
  #'   site_name, scenario, pkYear, flow.
  #' @param df_peak_ff Flood-frequency data.table containing:
  #'   site, scenario, analysis, pkYear, qtile,
  #'   estimate, lower_ci, upper_ci.
  #' @param append_historic Logical indicating whether historical data
  #'   should be appended to each future scenario.
  
  # ==============================================================
  # 1. Future scenarios for selected site
  # ==============================================================
  
  df_scenarios <- df_peak_data[
    (name == site_nm) & (scenario != "historic"),
    .(name, scenario, pkYear, flow)
  ]
  
  
  # ==============================================================
  # 2. Get flood-frequency analysis type
  # ==============================================================
  df_ff <- unique(
    df_peak_ff[
      name == site_nm,
      .(name, scenario, analysis)
    ]
  )
  
  
  # ==============================================================
  # 3. Join analysis information onto peak-flow data
  # ==============================================================
  df_plot_scenario <- merge(
    df_scenarios,
    df_ff[, .(scenario, analysis)],
    by = "scenario",
    all.x = TRUE,
    sort = FALSE
  )
  
  
  # ==============================================================
  # 4. Calculate stationary mean or nonstationary trend
  # ==============================================================
  
  df_plot_scenario[
    ,
    mean_peak := {
      
      if (analysis[1] == "stationary") {
        
        # Geometric mean of annual peak flows
        rep(
          10^mean(log10(flow), na.rm = TRUE),
          .N
        )
        
      } else {
        
        # Robust linear regression on log10(flow)
        fit <- MASS::rlm(
          log10(flow) ~ pkYear
        )
        
        10^predict(
          fit,
          newdata = data.frame(pkYear = pkYear)
        )
      }
      
    },
    by = scenario
  ]
  
  
  # ==============================================================
  # 5. Plot WITHOUT historical observations
  # ==============================================================
  
  if (!append_historic) {
    
    p1 <- ggplot(df_plot_scenario, aes(pkYear, flow)) +
      geom_point() + facet_wrap( ~ scenario, nrow = 2 ) +
      scale_y_log10(labels = scales::label_comma()) + theme_bw() +
      geom_line(aes(pkYear, mean_peak, color = analysis,
                    group = analysis),
                size = 1) + scale_color_manual(
                  values = c("stationary" = "black","nonstationary" = "coral"))
  }
  
  
  # ==============================================================
  # 6. Plot WITH historical observations
  # ==============================================================
  if (append_historic) {
    
    # ------------------------------------------------------------
    # Historical data for selected site
    # ------------------------------------------------------------
    
    df_historic <- df_peak_data[(name == site_nm) & (scenario == "historic")]
    
    
    # Historical period always uses stationary flood frequency
    df_historic[, `:=`(
      mean_peak = 10^mean(log10(flow)),
      analysis = "stationary"
    )]
    
    df_historic <- df_historic[, .(name, scenario, pkYear, flow, mean_peak, analysis)]
    
    
    # ------------------------------------------------------------
    # Duplicate historic record for both RCP scenarios
    # ------------------------------------------------------------
    hist_rcp45 <- copy(df_historic)
    hist_rcp45[, `:=`(scenario = "rcp4_5", period = "historic")]
    
    
    hist_rcp85 <- copy(df_historic)
    hist_rcp85[, `:=`(scenario = "rcp8_5",period = "historic")]
    
    
    df_historic_scenarios <- rbindlist(list(hist_rcp45,hist_rcp85),
                                       use.names = TRUE,fill = TRUE)
    
    
    # ------------------------------------------------------------
    # Mark future observations
    # ------------------------------------------------------------
    df_plot_scenario[, period := "scenario"]
    
    
    # ------------------------------------------------------------
    # Combine historical + future
    # ------------------------------------------------------------
    
    df_plot_scenario <- data.table::rbindlist(list(df_historic_scenarios,
                                                   df_plot_scenario),
                                              use.names = TRUE,
                                              fill = TRUE
    )
    
    
    # ------------------------------------------------------------
    # Plot
    # ------------------------------------------------------------
    
    p1 <- ggplot(df_plot_scenario, aes(pkYear, flow)) + geom_point() + facet_wrap(~ scenario, nrow = 2) +
      scale_y_log10(labels = scales::label_comma()) +
      theme_bw() + geom_line(aes(pkYear,mean_peak,
                                 color = analysis,
                                 group = interaction(scenario, period)),
                             size = 1
      ) + scale_color_manual(
        values = c(
          "stationary" = "black",
          "nonstationary" = "coral"
        )
      )
  }
  
  
  # ==============================================================
  # 7. Common plot formatting
  # ==============================================================
  
  p1 <- p1 + ggtitle(site_nm) +
    labs(
      x = "Year",
      y = "Peak streamflow, cfs"
    ) + theme(
      legend.position = "bottom"
    )
  
  
  return(p1)
}
plot_ff_curves <- function(site_nm, df_ff_analyses, include_historic = FALSE){
  
  #' @description
  #' Plot flood-frequency curves for RCP4.5 and RCP8.5.
  #' If peak flows are nonstationary, there will be a curve for each year
  #' in the data. If peak flows are stationary, there will be no year
  #' associated with the curve.
  #'
  #' @param site_nm Site name.
  #' @param df_ff_analyses data.table containing:
  #'   site, scenario, analysis, pkYear, qtile,
  #'   estimate, lower_ci, upper_ci.
  #' @param include_historic Logical indicating whether the historical
  #'   period should be included.
  
  
  # ==============================================================
  # 1. AEP breaks used in PeakFQ
  # ==============================================================
  
  # Values > 0.6 are excluded because they are generally below
  # bankfull conditions and are less relevant for extreme-flood analysis.
  aep_breaks <- c(0.002, 0.01, 0.02, 0.05, 0.1, 0.2, 0.4, 0.6)
  
  
  # ==============================================================
  # 3. Subset selected site
  # ==============================================================
  
  df_site <- df_ff_analyses[name == site_nm]
  
  
  # ==============================================================
  # 4. Calculate AEP and return period
  # ==============================================================
  df_site[, `:=`(AEP = 1 - qtile, return_per = round(1 / (1 - qtile), 1))]
  
  
  # ==============================================================
  # 5. Keep AEP <= 0.6
  # ==============================================================
  df_site <- df_site[AEP <= 0.6]
  
  
  # ==============================================================
  # 6. Optionally remove historic scenario
  # ==============================================================
  if (!include_historic) {
    df_site <- df_site[scenario != "historic"]
  }
  
  
  # ==============================================================
  # 7. Plot flood-frequency curves
  # ==============================================================
  
  p1 <- ggplot() +
    # ------------------------------------------------------------
  # Confidence interval
  # ------------------------------------------------------------
  geom_ribbon(data = df_site,
              aes(x = stats::qnorm(1 - AEP / 100),
                  ymin = lower_ci,
                  ymax = upper_ci,
                  fill = factor(pkYear)), alpha = 0.3) +
    
    
    # ------------------------------------------------------------
  # Flood-frequency estimate
  # ------------------------------------------------------------
  geom_line(data = df_site,
            aes(x = stats::qnorm(1 - AEP / 100),
                y = estimate, color = factor(pkYear))) +
    # ------------------------------------------------------------
  # Separate panel for each scenario
  # ------------------------------------------------------------
  facet_wrap(~ scenario, ncol = 1) +
    # ------------------------------------------------------------
  # AEP axis
  # ------------------------------------------------------------
  scale_x_continuous(
    breaks = stats::qnorm(1 - aep_breaks / 100),
    labels = aep_breaks * 100) +
    # ------------------------------------------------------------
  # Labels and theme
  # ------------------------------------------------------------
  ggtitle(site_nm) +
    labs(
      x = "Annual exceedance probability",
      y = "Peak streamflow, cfs",
      color = "year",
      fill = "year"
    ) + theme_bw() +
    theme(legend.position = "bottom")
  
  
  return(p1)
}


# nday min max statistics =====================
plot_nday_time_series <- function(site_nm , metric_nm, df_nday_ts, 
                                  df_nday_freq, outdir){
  #'@description this function plots the annual peak streamflow for rcp4_5 and 
  #'rcp8_5 along with the stationary or nonstationary mean. If the peaks are 
  #'nonstationary, mean is estimated with robust linear regression.
  #'@param site_nm a site name 
  #'@param metric_nm nday metric name
  #'@param df_nday_ts time series data for nday low or high with site_name, scenario, value, 
  #'start_date, year, metric.  Includes min or max annual 7day, 30-day, and 90-day rolling means
  #'@param df_nday_freq frequency analysis data frame with site_name, scenario, metric,
  #'return_period, analysis (stationary or nonstationary), estimate, lower_ci, upper_ci
  
  df_site_data <- df_nday_ts %>%
    filter(site_name == site_nm,
           metric == metric_nm) %>%
    filter(!scenario == "historic") %>%
    select(site_name, scenario, metric,year, value) %>%
    left_join(.,df_nday_freq %>% select(site_name, scenario, metric, analysis) %>%
                distinct(),
              by = c("site_name" ,"scenario", "metric"))



  df_plot_scenario <-   df_site_data  %>%
    group_by(scenario) %>%
    mutate(
      mean_flow = if (first(analysis) == "stationary") {
        10^mean(log10(value), na.rm = TRUE)
      } else {
        predict(loess(log10(value) ~ year,
                      span = 1, family = "symmetric"),
                newdata = data.frame(year = year)) %>%
          10^.}

    ) %>%
    ungroup()
  
  # df_site_data <- df_nday_ts[
  #   site_name == site_nm & metric == metric_nm & scenario != "historic",
  #   .(site_name, scenario, metric, year, value)
  # ]
  # 
  # # Remove repeated analysis labels across return periods only for this plot.
  # analysis_lookup <- unique(df_nday_freq[
  #   site_name == site_nm & metric == metric_nm & scenario != "historic",
  #   .(site_name, scenario, metric, analysis)
  # ])
  # 
  # # In x[i], all rows of i (the time series) are retained by default.
  # df_plot_scenario <- analysis_lookup[
  #   df_site_data, on = .(site_name, scenario, metric)
  # ]
  # 
  # df_plot_scenario[, mean_flow := {
  #   if (is.na(analysis[1L])) {
  #     stop("Missing analysis for scenario ", .BY$scenario)
  #   }
  #   if (analysis[1L] == "stationary") {
  #     10^mean(log10(value), na.rm = TRUE)
  #   } else {
  #     fit <- stats::loess(
  #       log10(value) ~ year, data = .SD, span = 1, family = "symmetric"
  #     )
  #     10^stats::predict(fit, newdata = .SD)
  #   }
  # }, by = scenario]
  
  
  p1 <-  ggplot(df_plot_scenario, aes(year, value)) + 
    geom_point() +
    facet_wrap(~ scenario, nrow = 2) +
    scale_y_log10(labels = scales::label_comma()) + 
    theme_bw() + 
    geom_line(
      aes(year, mean_flow, color = analysis, group =analysis ),
      size = 1) +
    scale_color_manual(
      values = c(
        "stationary" = "black",
        "nonstationary" = "coral" ))+
    ggtitle(paste(site_nm , metric_nm) )+ 
    labs(x = "Year", y = "Streamflow, cfs")+
    theme(legend.position = "bottom")
  
  return(p1)
  
}



plot_nday_ff_curves<-function(site_nm, df_ff_analyses,
                              metric_nm){
  
  #'@description this function plots the frequncy curve for nday min/max metrics
  #'scenarios rcp4.5 and rcp8.5. 
  #'@param site_nm site name 
  #'@param df_ff_analyses data frame with site, scenario, analysis,metric, year,
  #'return_period, estimate, lower_ci, and upper_ci. 
  #'@param metric_nm metric name. needs to match a value in the metric column of 
  #'the data frame.  For our data, one of: 7day_min, 30day_min, 90day_min or
  #' 7day_max, 30day_max, 90day_max.
  #'@return returns a ggplot 
  
  
  df_site <- df_ff_analyses %>% 
    filter(site_name == site_nm) %>% 
    filter(metric == metric_nm) %>% 
    select(site_name, scenario, metric, year, analysis, 
           estimate, return_period, lower_ci, upper_ci) %>% 
    mutate(year = ifelse(analysis == "stationary", NA, year), 
           curve = ifelse(analysis == "stationary", "Stationary", as.character(year))) %>% 
    distinct()
  
  # A stationary curve has no year but always has a named colour.
  curve_colors <- c(Stationary = "grey50")
  years <- sort(unique(df_site$year[!is.na(df_site$year)]))
  if (length(years) > 0L) {
    curve_colors[as.character(years)] <- scales::hue_pal()(length(years))
  }
  
  # print(df_site)
  df_site <- df_site[!is.na(df_site$curve), ]
  
  p1 <- ggplot(df_site, aes(x = factor(return_period), group = curve)) +
    facet_wrap(~ scenario, ncol = 1) +
    geom_ribbon(
      aes(ymin = lower_ci, ymax = upper_ci, fill = curve),
      alpha = 0.3
    ) +
    geom_line(aes(y = estimate, color = curve)) +
    geom_point(aes(y = estimate, color = curve)) +
    scale_colour_manual(
      aesthetics = c("colour", "fill"),
      values = curve_colors,
      name = "Year / analysis"
    ) +
    ggtitle(paste(site_nm, metric_nm)) +
    labs(x = "Return period (years)", y = "Streamflow (cfs)") +
    theme_bw() +
    theme(legend.position = "bottom")
  
  return(p1)
  
}


df_nday_low_ts <- fread("./data/flood_stats/nday_low_ts.csv")
df_nday_high_ts <- fread("./data/flood_stats/nday_high_ts.csv")

# force the site to be the same field name. => name
setnames(df_nday_low_ts, old = "site_name", new = "name")
setnames(df_nday_high_ts, old = "site_name", new = "name")

df_nday_low_ts[lookup, on = .(name = old), name := i.new]
df_nday_high_ts[lookup, on = .(name = old), name := i.new]

setnames(df_nday_low_ts, old = "name", new = "site_name")
setnames(df_nday_high_ts, old = "name", new = "site_name")

df_nday_high_ts <- as.data.frame(df_nday_high_ts)
df_nday_low_ts <- as.data.frame(df_nday_low_ts)


##frequency analyses for minimum n-day rolling means.  I put these frequency 
#analyses in terms of return periods rather than annual exceedance probabilities because
#I think that is more typical terminology for these metrics. 
df_nday_low_analyses <- fread("./data/flood_stats/nday_low_freq.csv")
df_nday_high_analyses <- fread("./data/flood_stats/nday_high_freq.csv")

setnames(df_nday_low_analyses, old = "site_name", new = "name")
setnames(df_nday_high_analyses, old = "site_name", new = "name")

df_nday_low_analyses[lookup, on = .(name = old), name := i.new]
df_nday_high_analyses[lookup, on = .(name = old), name := i.new]

setnames(df_nday_low_analyses, old = "name", new = "site_name")
setnames(df_nday_high_analyses, old = "name", new = "site_name")

df_nday_high_analyses <- as.data.frame(df_nday_high_analyses)
df_nday_low_analyses <- as.data.frame(df_nday_low_analyses)




# ##nday low examples.  Acceptable metric_nm values are 7day_min, 30day_min, 90day_min
# ##Plot time series with trends
# plot_nday_time_series(site_nm = "crow", 
#                       metric_nm = "30day_max", 
#                       df_nday_ts = df_nday_high_ts , 
#                       df_nday_freq = df_nday_high_analyses)
# 
# 
# ##plot frequency analyses
# plot_nday_ff_curves(site_nm = "kettle",
#                     df_ff_analyses = df_nday_low_analyses ,
#                     metric_nm = "7day_min")
# 
# # one by one debug. 
# # Must request at least one colour from a hue palette.
# plot_nday_ff_curves(site_nm = "LittleFork",
#                     df_ff_analyses = df_nday_high_analyses ,
#                     metric_nm = "30day_max")

