# This function produces a plot with monthly airT and snow cover info.
# We will add that plot underneath each time series plot.
func_plot_meteo_monthly <- function(param,
                                    gvt_id,
                                    dat_Tair_daily_local) {
  
  
  # Aggregate daily temperature to monthly means.
  months_all <- seq.POSIXt(from = as.POSIXct(format(dat_Tair_daily_local$timestamp[1], "%Y-%m-15"), tz = "UTC"), # We always use 15 as middle of the month.
                           to = dat_Tair_daily_local$timestamp[nrow(dat_Tair_daily_local)],
                           by = "1 month",)
  dat_Tair_monthly <- data.frame(timestamp = months_all,
                                 Tair      = NA_real_)
  for (m_id in 1:length(months_all)) {
    ids <- which(format(dat_Tair_daily_local$timestamp, "%Y-%m") == format(dat_Tair_monthly$timestamp[m_id], "%Y-%m"))
    dat_Tair_monthly$Tair[m_id] <- mean(dat_Tair_daily_local$Tair[ids], na.rm = T)
  }
  
  # Prepare ribbon plot.
  # Refined version: we (linearly) estimate the time of overshoot of the 0 °C threshold.
  i <- 2
  while (i <= length(dat_Tair_monthly[,1])) {
    if (dat_Tair_monthly$Tair[i-1] * dat_Tair_monthly$Tair[i] < 0) {
      crossing_point <- abs(dat_Tair_monthly$Tair[i-1]) / (abs(dat_Tair_monthly$Tair[i-1]) + abs(dat_Tair_monthly$Tair[i]))
      dat_Tair_monthly <- rbind(dat_Tair_monthly[1:(i-1),],
                                data.frame(timestamp = dat_Tair_monthly$timestamp[i-1] + (dat_Tair_monthly$timestamp[i] - dat_Tair_monthly$timestamp[i-1]) * crossing_point,
                                           Tair = 0),
                                dat_Tair_monthly[i:length(dat_Tair_monthly[,1]),])
    }
    i <- i+1
  }
  dat_Tair_monthly$Tair_pos <- pmax(dat_Tair_monthly$Tair,0)
  dat_Tair_monthly$Tair_neg <- pmin(dat_Tair_monthly$Tair,0)
  p_meteo_monthly <- ggplot(dat_Tair_monthly) +
    pl_snow_cover_tile(gvt_id,
                       y0 = -18.5,
                       height = 3,
                       param = param) +
    geom_ribbon(aes(x = timestamp, ymin = 0, ymax = Tair_pos), fill = "#FF0000") +
    geom_ribbon(aes(x = timestamp, ymin = Tair_neg, ymax = 0), fill = "#0000FF") +
    scale_x_datetime(limits = as.POSIXct(c(param$date_start,
                                           param$date_end),
                                         tz = "UTC"),
                     breaks = seq.POSIXt(as.POSIXct("2022/08/01", tz = "UTC"),
                                         as.POSIXct("2025/08/01", tz = "UTC"),
                                         "8 months"),
                     date_minor_breaks = "2 months",
                     date_labels = "%Y/%m/%d") +
    scale_y_continuous(limits = c(-20,10),
                       expand = expansion(0,0),
                       oob = scales::oob_keep) +
    xlab("Date") +
    ylab("Mean monthly T<sub>air</sub> [°C]") +
    theme_bw() +
    theme(axis.title.y = element_markdown()) +
    theme_common # Bold text.
  
  return(p_meteo_monthly)
  
}



# This function produces a plot with daily airT and snow cover info.
# We will add that plot underneath each time series plot.
func_plot_meteo_daily <- function(param,
                                  gvt_id,
                                  dat_Tair_daily_local) {
  
  # Prepare ribbon plot.
  i <- 2
  while (i <= length(dat_Tair_daily_local[,1])) {
    if (dat_Tair_daily_local$Tair[i-1] * dat_Tair_daily_local$Tair[i] < 0) {
      crossing_point <- abs(dat_Tair_daily_local$Tair[i-1]) / (abs(dat_Tair_daily_local$Tair[i-1]) + abs(dat_Tair_daily_local$Tair[i]))
      dat_Tair_daily_local <- rbind(dat_Tair_daily_local[1:(i-1),],
                        data.frame(timestamp = dat_Tair_daily_local$timestamp[i-1] + (dat_Tair_daily_local$timestamp[i] - dat_Tair_daily_local$timestamp[i-1]) * crossing_point,
                                   Tair = 0),
                        dat_Tair_daily_local[i:length(dat_Tair_daily_local[,1]),])
    }
    i <- i+1
  }
  dat_Tair_daily_local$Tair_pos <- pmax(dat_Tair_daily_local$Tair,0)
  dat_Tair_daily_local$Tair_neg <- pmin(dat_Tair_daily_local$Tair,0)
  p_meteo_daily <- ggplot(dat_Tair_daily_local) +
    pl_snow_cover_tile(gvt_id,
                       y0 = -28.5,
                       height = 3,
                       param = param) +
    geom_ribbon(aes(x = timestamp, ymin = 0, ymax = Tair_pos), fill = "#FF0000") +
    geom_ribbon(aes(x = timestamp, ymin = Tair_neg, ymax = 0), fill = "#0000FF") +
    scale_x_datetime(limits = as.POSIXct(c(param$date_start,
                                           param$date_end), tz = "UTC"),
                     breaks = seq.POSIXt(as.POSIXct("2022/08/01", tz = "UTC"),
                                         as.POSIXct("2025/08/01", tz = "UTC"),
                                         "8 months"),
                                         # "4 months"), # For poster
                     date_minor_breaks = "2 months",
                     date_labels = "%Y/%m/%d") +
    scale_y_continuous(limits = c(-30,12),
                       # breaks = c(-30,-10,10), # For poster
                       expand = expansion(0,0),
                       oob = scales::oob_keep) +
    xlab("Date") +
    ylab("Daily T<sub>air</sub> [°C]") +
    # ylab("T<sub>air</sub> [°C]") + # For poster
    theme_bw() +
    # theme_bw(base_size = 22) + # For poster
    theme(axis.title.y = element_markdown()) +
    theme_common # Bold text.
  
  return(p_meteo_daily)
  
}



# This is a component of time-series plots, to show
# blue-shaded background over the snow-covered period.
pl_snow_cover_tile <- function(gvt_id,
                               y0,
                               height,
                               param) {
  list(geom_tile(data = param$snow_cover_dates_list[[gvt_id]],
                 aes(x = as.POSIXct(date, tz = "UTC"),
                     y = y0,
                     width = 86400,
                     height = height),
                 fill = param$color_snowcover),
       geom_tile(data = param$snow_cover_deep_dates_list[[gvt_id]],
                 aes(x = as.POSIXct(date, tz = "UTC"),
                     y = y0,
                     width = 86400,
                     height = height),
                 fill = param$color_snowcover_deep))
}
