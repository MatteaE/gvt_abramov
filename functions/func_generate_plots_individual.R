# This function generates the PDF with
# all plots relative to one unit.
func_generate_plots_individual <- function(gvt_id,
                                           loc_df_list,
                                           velocities_df_list,
                                           velocities_monthly_df_list,
                                           outfile_p,
                                           param,
                                           dat_Tair_daily) {
  
  
  # We save ids of locations and velocities coming from interpolation.
  ids_locations_measured <- which(loc_df_list[[gvt_id]]$type == "measured")
  ids_locations_interpolated <- which(loc_df_list[[gvt_id]]$type == "interpolated")
  ids_velocities_interpolated <- which(velocities_df_list[[gvt_id]]$type == "interpolated")
  
  # We will exclude outliers from scatterplots and their linear regressions, so we save their indices.
  ids_velocities_outliers     <- which(velocities_df_list[[gvt_id]]$valid_logi == FALSE)
  ids_velocities_not_outliers <- which(velocities_df_list[[gvt_id]]$valid_logi == TRUE)
  
  
  # Common plot elements --------------------------------------------------------------------------
  # Vertical line to mark the start of the tilt-corrected data.
  start_tiltcorr_vline <- geom_vline(xintercept = param$tilt_correction_start,
                                     linetype = "dashed",
                                     color = param$vline_purple,
                                     linewidth = param$vline_linewidth)
  
  
  
  # For better plot of snow cover, we calculate RLE of snow cover dates.
  # Then we can use single rectangles of variable width instead of multiple daily tiles.
  # Here we work with a subset of the dates - from the first snow covered day ever to the last snow covered day ever.
  date_snow_min <- min(param$snow_cover_dates_list[[gvt_id]]$date)
  date_snow_max <- max(param$snow_cover_dates_list[[gvt_id]]$date)
  dates_snow_ts <- seq.Date(date_snow_min, date_snow_max, "1 day")
  dates_snow_logi <- rep(0, length(dates_snow_ts))
  dates_snow_logi[dates_snow_ts %in% param$snow_cover_dates_list[[gvt_id]]$date] <- 1
  # In this RLE, the first and last elements are snow covered, because of the period selected at the start of this code block.
  dates_snow_rle <- rle(dates_snow_logi)
  # Select periods WITH snow cover.
  dates_snow_rle_ids <- which(dates_snow_rle$values == 1)
  dates_snow_rle_lengths_cumsum <- c(0,cumsum(dates_snow_rle$lengths))
  dates_snow_compact_df <- data.frame(date_start = rep(as.Date(NA_integer_), length(dates_snow_rle_ids)),
                                      date_end   = as.Date(NA_integer_))
  for (snow_period_id in 1:length(dates_snow_rle_ids)) {
    snow_period_length <- dates_snow_rle$lengths[dates_snow_rle_ids[snow_period_id]]
    snow_period_start_id <- dates_snow_rle_lengths_cumsum[dates_snow_rle_ids[snow_period_id]] + 1
    snow_period_end_id <- dates_snow_rle_lengths_cumsum[dates_snow_rle_ids[snow_period_id]+1]
    dates_snow_compact_df$date_start[snow_period_id] <- dates_snow_ts[snow_period_start_id]
    dates_snow_compact_df$date_end[snow_period_id] <- dates_snow_ts[snow_period_end_id]
  }
  
  snowcover_bg <- geom_rect(data = dates_snow_compact_df,
                            aes(xmin = as.Date(date_start, tz = "UTC"),
                                xmax = as.Date(date_end, tz = "UTC")+1, # +1 because we assume snow ends at the end of the day (otherwise it is impossible to visualize single-day snowfall in this compact rectangle way)
                                ymin = -1000,
                                ymax = 1000),
                            fill = param$color_snowcover,
                            alpha = 0.1)
  
  #### Daily and monthly time series of air temperature and snow cover ----------------------------
  # Extrapolate temperature to elevation of the current unit.
  gvt_ele <- c(3983, 3847, 3742, 3942)[gvt_id] # To extrapolate temperature to GVT elevation.
  aws_ele <- 4091.6
  tgrad   <- -0.005 # As used in Kronenberg et al. (2022), citing an old Kislov paper.
  
  dat_Tair_daily_local <- dat_Tair_daily
  dat_Tair_daily_local$Tair <- dat_Tair_daily_local$Tair + tgrad * (gvt_ele - aws_ele)
  
  p_meteo_daily <- func_plot_meteo_daily(param,
                                         gvt_id,
                                         dat_Tair_daily_local)
  
  p_meteo_monthly <- func_plot_meteo_monthly(param,
                                             gvt_id,
                                             dat_Tair_daily_local)
  
  
  
  #### XY map plot of the daily point locations -------------------------------------------------
  df_loc_cur              <- loc_df_list[[gvt_id]]
  ids_snow                <- which(df_loc_cur$date %in% param$snow_cover_dates_list[[gvt_id]]$date)
  ids_snow_deep           <- which(df_loc_cur$date %in% param$snow_cover_deep_dates_list[[gvt_id]]$date)
  df_loc_cur$snow         <- "0"
  df_loc_cur$snow[ids_snow] <- "1"
  df_loc_cur$snow[ids_snow_deep] <- "2"
  df_loc_firsts_of_month  <- df_loc_cur[which(format(df_loc_cur$date, "%d") == "01"),] # Used to place labels of firsts of month
  month_label_nudge_x     <- c(0,2,1,1)[gvt_id] # Manual placement of first-of-month labels.
  month_label_nudge_y     <- c(3,-1,0,0)[gvt_id] # Manual placement of first-of-month labels.
  p_loc_xy <- ggplot() +
    geom_text_repel(data = df_loc_firsts_of_month,
                    aes(x = x_utm, y = y_utm, label = format(date, "1 %b")),
                    nudge_x = month_label_nudge_x,
                    nudge_y = month_label_nudge_y,
                    min.segment.length = 0,
                    segment.size = 0.2) +
    # geom_path(data = loc_df_list[[gvt_id]],
    # aes(x = x_utm, y = y_utm), linewidth = 0.1, color = "black") +
    geom_point(data = df_loc_cur,
               aes(x = x_utm, y = y_utm, shape = type, color = snow), size = 1.0, stroke = 0.1) +
    scale_x_continuous(labels = waiver(),
                       # limits = c(719617,719621),                   # For zoomed-in plot of GVT 2 jump in early summer 2023.
                       # limits = c(719843,719845),                   # For zoomed-in plot of GVT 3 loop in early summer 2023.
                       # breaks = seq(718500,720000,1.0)) +           # Metric grid, for zoomed-in plots.
                       # labels = function(x) {sprintf("%.1f", x)},
                       breaks = pretty(df_loc_cur$x_utm, n = min(c(5, floor(0.5*(diff(range(loc_df_list[[gvt_id]]$x_utm, na.rm = T)))))))) + # Very empirical formula to get decent X axis breaks at all units.
    scale_y_continuous(labels = waiver(),
                       # limits = c(4390049,4390055),                 # For zoomed-in plot of GVT 2 jump in early summer 2023.
                       # limits = c(4391358.5,4391362.5),             # For zoomed-in plot of GVT 3 loop in early summer 2023.
                       # breaks = seq(4388500,4391500,1.0)) +         # Metric grid, for zoomed-in plots.
                       # labels = function(x) {sprintf("%.1f", x)},
                       breaks = pretty(df_loc_cur$y_utm, n = 10)) +
    scale_fill_distiller(type = "seq",
                         palette = "YlGnBu",
                         name = "Point id",
                         guide = "none") +
    scale_shape_manual(name = "Location type",
                       values = c("measured" = 19,
                                  "interpolated" = 1),
                       labels = c("measured" = "Measured",
                                  "interpolated" = "Interpolated")) +
    scale_color_manual(name = "Snow cover",
                       values = c("0" = "404040",
                                  "1" = param$color_snowcover,
                                  "2" = param$color_snowcover_deep),
                       labels = c("0" = "No snow",
                                  "1" = "Snow",
                                  "2" = "Snow > 3 m")) +
    guides(shape = "none") +
    # guides(shape = guide_legend(override.aes = list(size=10))) +
    guides(color = guide_legend(override.aes = list(size=10))) +
    coord_sf(datum = 32642) +
    xlab(paste0("Unit ", gvt_id, " UTM 42N Easting [m]")) +
    ylab(paste0("Unit ", gvt_id, " UTM 42N Northing [m]")) +
    theme_bw() +
    theme_common
  # ggsave("location_problem_gvt3.pdf", width = 5, height = 6)
  
  
  
  #### Time series of the daily horizontal velocities -------------------------------------------
  p_ts_vel_xy <- ggplot(velocities_df_list[[gvt_id]]) +
    snowcover_bg +
    start_tiltcorr_vline +
    # geom_ribbon(aes(x = date_from + 0.5, ymin = vxy_lower*365.25, ymax = vxy_upper*365.25),
    #             fill = param$color_ribbon_vxy_fill, color = param$color_ribbon_vxy_color) +
    geom_line(aes(x = date_from + 0.5, y = vxy_final*365.25), linewidth = param$velocity_linewidth) +
    geom_point(aes(x = date_from + 0.5, y = vxy_final*365.25, color = valid_logi, shape = valid_logi), size = 0.5, stroke = 0.5) +
    # geom_line(aes(x = date_from + 0.5, y = vxy_5day_mean*365.25), linewidth = 0.5, color = "#F06060FF") + # Ready to plot rolling mean, but not very informative.
    scale_x_date(breaks = seq.Date(as.Date("2022/08/01"),
                                   as.Date("2025/08/01"),
                                   "8 months"),
                 # "8 months"), # For poster
                 date_minor_breaks = "2 months",
                 date_labels = "%Y/%m/%d",
                 oob = scales::oob_keep) +
    scale_y_continuous(limits = c(0,param$velocity_annual_xy_limit_plot[gvt_id]),
                       expand = expansion(0,0),
                       oob = scales::oob_keep) +
    scale_color_manual(name = "Quality",
                       values = c("TRUE" = "black",
                                  "FALSE" = "red"),
                       labels = c("TRUE" = "Valid",
                                  "FALSE" = "Outlier"),
                       limits = c("TRUE", "FALSE")) +
    scale_shape_manual(name = "Quality",
                       values = c("TRUE" = 19,
                                  "FALSE" = 4),
                       labels = c("TRUE" = "Valid",
                                  "FALSE" = "Outlier"),
                       limits = c("TRUE", "FALSE")) +
    guides(shape = "none",
           color = "none") +
    xlab("Date") +
    ylab(paste0("Unit ", gvt_id, " horizontal velocity [m/yr]")) +
    # ylab(paste0("GVT", gvt_id, " XY velocity [m/yr]")) + # For poster
    theme_bw() +
    # theme_bw(base_size = 22) + # For poster
    theme(legend.position = c(0.3,0.95),
          # legend.position = "none", # For poster
          legend.justification = c(0.5,1.0)) +
    theme_no_x_axis +
    theme_common
  
  
  
  #### Time series of the daily horizontal velocities, along-track component ----------------------
  p_ts_vel_xy_along <- ggplot(velocities_df_list[[gvt_id]]) +
    
    # Version #1: uncertainty ribbon with combined (gnss + tilt) uncertainties
    geom_ribbon(aes(x = date_from + 0.5, ymin = (vxy_along_final + vxy_along_error95_lower)*100, ymax = (vxy_along_final + vxy_along_error95_upper)*100),
                fill = param$color_ribbon_vxy_fill, color = param$color_ribbon_vxy_color) +
    # Version #2: uncertainty ribbon with gnss uncertainties
    # geom_ribbon(aes(x = date_from + 0.5, ymin = (vxy_along_final + vxy_along_gnss_error95_lower)*100, ymax = (vxy_along_final + vxy_along_gnss_error95_upper)*100),
    #             fill = param$color_ribbon_vxy_fill, color = param$color_ribbon_vxy_color) +
    # Version #3: uncertainty ribbon with tilt uncertainties
    # geom_ribbon(aes(x = date_from + 0.5, ymin = (vxy_along_final + vxy_along_tilt_error95_lower)*100, ymax = (vxy_along_final + vxy_along_tilt_error95_upper)*100),
    #             fill = param$color_ribbon_vxy_fill, color = param$color_ribbon_vxy_color) +
    snowcover_bg +
    start_tiltcorr_vline +
    geom_line(aes(x = date_from + 0.5, y = vxy_along_final*100), linewidth = param$velocity_linewidth) +
    geom_point(aes(x = date_from + 0.5, y = vxy_along_final*100, color = valid_logi, shape = valid_logi), size = 0.5, stroke = 0.5) +
    scale_x_date(breaks = seq.Date(as.Date("2022/08/01"),
                                   as.Date("2025/08/01"),
                                   "8 months"),
                 # "8 months"), # For poster
                 date_minor_breaks = "2 months",
                 date_labels = "%Y/%m/%d") +
    scale_y_continuous(limits = c(0,param$velocity_annual_xy_limit_plot[gvt_id]*100/365.25),
                       expand = expansion(0,0),
                       oob = scales::oob_keep) +
    scale_color_manual(name = "Quality",
                       values = c("TRUE" = "black",
                                  "FALSE" = "red"),
                       labels = c("TRUE" = "Valid",
                                  "FALSE" = "Outlier"),
                       limits = c("TRUE", "FALSE")) +
    scale_shape_manual(name = "Quality",
                       values = c("TRUE" = 19,
                                  "FALSE" = 4),
                       labels = c("TRUE" = "Valid",
                                  "FALSE" = "Outlier"),
                       limits = c("TRUE", "FALSE")) +
    guides(shape = "none",
           color = "none") +
    xlab("Date") +
    ylab(paste0("Unit ", gvt_id, " along-track velocity [cm/d]")) +
    # ylab(paste0("GVT", gvt_id, " XY velocity [m/yr]")) + # For poster
    theme_bw() +
    # theme_bw(base_size = 22) + # For poster
    theme(legend.position = c(0.3,0.95),
          # legend.position = "none", # For poster
          legend.justification = c(0.5,1.0)) +
    theme_no_x_axis +
    theme_common
  
  
  
  #### Time series of the daily horizontal velocities, across-track component ---------------------
  p_ts_vel_xy_across <- ggplot(velocities_df_list[[gvt_id]]) +
    # Version #1: uncertainty ribbon with combined (gnss + tilt) uncertainties
    geom_ribbon(aes(x = date_from + 0.5, ymin = (vxy_across_final + vxy_across_error95_lower)*100, ymax = (vxy_across_final + vxy_across_error95_upper)*100),
                fill = param$color_ribbon_vxy_fill, color = param$color_ribbon_vxy_color) +
    # Version #2: uncertainty ribbon with gnss uncertainties
    # geom_ribbon(aes(x = date_from + 0.5, ymin = (vxy_across_final + vxy_across_gnss_error95_lower)*100, ymax = (vxy_across_final + vxy_across_gnss_error95_upper)*100),
    #             fill = param$color_ribbon_vxy_fill, color = param$color_ribbon_vxy_color) +
    # Version #3: uncertainty ribbon with tilt uncertainties
    # geom_ribbon(aes(x = date_from + 0.5, ymin = (vxy_across_final + vxy_across_tilt_error95_lower)*100, ymax = (vxy_across_final + vxy_across_tilt_error95_upper)*100),
    #             fill = param$color_ribbon_vxy_fill, color = param$color_ribbon_vxy_color) +
    snowcover_bg +
    start_tiltcorr_vline +
    geom_line(aes(x = date_from + 0.5, y = vxy_across_final*100), linewidth = param$velocity_linewidth) +
    geom_point(aes(x = date_from + 0.5, y = vxy_across_final*100, color = valid_logi, shape = valid_logi), size = 0.5, stroke = 0.5) +
    scale_x_date(breaks = seq.Date(as.Date("2022/08/01"),
                                   as.Date("2025/08/01"),
                                   "8 months"),
                 # "8 months"), # For poster
                 date_minor_breaks = "2 months",
                 date_labels = "%Y/%m/%d") +
    scale_y_continuous(limits = c(-10, 10),
                       expand = expansion(0,0),
                       oob = scales::oob_keep) +
    scale_color_manual(name = "Quality",
                       values = c("TRUE" = "black",
                                  "FALSE" = "red"),
                       labels = c("TRUE" = "Valid",
                                  "FALSE" = "Outlier"),
                       limits = c("TRUE", "FALSE")) +
    scale_shape_manual(name = "Quality",
                       values = c("TRUE" = 19,
                                  "FALSE" = 4),
                       labels = c("TRUE" = "Valid",
                                  "FALSE" = "Outlier"),
                       limits = c("TRUE", "FALSE")) +
    guides(shape = "none",
           color = "none") +
    xlab("Date") +
    ylab(paste0("Unit ", gvt_id, " across-track velocity [cm/d]")) +
    # ylab(paste0("GVT", gvt_id, " XY velocity [m/yr]")) + # For poster
    theme_bw() +
    # theme_bw(base_size = 22) + # For poster
    theme(legend.position = c(0.3,0.95),
          # legend.position = "none", # For poster
          legend.justification = c(0.5,1.0)) +
    theme_no_x_axis +
    theme_common
  
  
  
  #### Time series of the daily horizontal velocities, ratio of across/along-track components -----
  p_ts_vel_xy_across_along_ratio <- ggplot(velocities_df_list[[gvt_id]]) +
    snowcover_bg +
    start_tiltcorr_vline +
    geom_line(aes(x = date_from + 0.5, y = vxy_across_final/vxy_along_final), linewidth = param$velocity_linewidth) +
    geom_point(aes(x = date_from + 0.5, y = vxy_across_final/vxy_along_final, color = valid_logi, shape = valid_logi), size = 0.5, stroke = 0.5) +
    scale_x_date(breaks = seq.Date(as.Date("2022/08/01"),
                                   as.Date("2025/08/01"),
                                   "8 months"),
                 # "8 months"), # For poster
                 date_minor_breaks = "2 months",
                 date_labels = "%Y/%m/%d") +
    scale_y_continuous(limits = c(-0.5, 0.5),
                       expand = expansion(0,0),
                       oob = scales::oob_keep) +
    scale_color_manual(name = "Quality",
                       values = c("TRUE" = "black",
                                  "FALSE" = "red"),
                       labels = c("TRUE" = "Valid",
                                  "FALSE" = "Outlier"),
                       limits = c("TRUE", "FALSE")) +
    scale_shape_manual(name = "Quality",
                       values = c("TRUE" = 19,
                                  "FALSE" = 4),
                       labels = c("TRUE" = "Valid",
                                  "FALSE" = "Outlier"),
                       limits = c("TRUE", "FALSE")) +
    guides(shape = "none",
           color = "none") +
    xlab("Date") +
    ylab(paste0("Unit ", gvt_id, " across to along-track ratio [-]")) +
    # ylab(paste0("GVT", gvt_id, " XY velocity [m/yr]")) + # For poster
    theme_bw() +
    # theme_bw(base_size = 22) + # For poster
    theme(legend.position = c(0.3,0.95),
          # legend.position = "none", # For poster
          legend.justification = c(0.5,1.0)) +
    theme_no_x_axis +
    theme_common
  
  
  #### Time series of 11-day mean along-track velocities, cm/d ----------------------------------------------------------
  p_ts_vel_xy_along_11d <- ggplot(velocities_df_list[[gvt_id]]) +
    snowcover_bg +
    start_tiltcorr_vline +
    geom_line(aes(x = date_from + 0.5, y = vxy_along_final_11d*100), linewidth = param$velocity_linewidth) +
    geom_point(aes(x = date_from + 0.5, y = vxy_along_final_11d*100), size = 0.5, stroke = 0.5) +
    scale_x_date(breaks = seq.Date(as.Date("2022/08/01"),
                                   as.Date("2025/08/01"),
                                   "8 months"),
                 date_minor_breaks = "2 months",
                 date_labels = "%Y/%m/%d") +
    scale_y_continuous(limits = c(0,param$velocity_annual_xy_limit_plot[gvt_id]*100/365.25),
                       expand = expansion(0,0),
                       oob = scales::oob_keep) +
    guides(shape = "none",
           color = "none") +
    xlab("Date") +
    ylab(paste0("Unit ", gvt_id, " along-track velocity, 11-day mean [cm/d]")) +
    theme_bw() +
    theme(legend.position = c(0.3,0.95),
          legend.justification = c(0.5,1.0)) +
    theme_no_x_axis +
    theme_common
  
  
  
  
  #### Time series of 11-day mean across-track velocities, cm/d ---------------------------------------------------------
  p_ts_vel_xy_across_11d <- ggplot(velocities_df_list[[gvt_id]]) +
    snowcover_bg +
    start_tiltcorr_vline +
    geom_line(aes(x = date_from + 0.5, y = vxy_across_final_11d*100), linewidth = param$velocity_linewidth) +
    geom_point(aes(x = date_from + 0.5, y = vxy_across_final_11d*100), size = 0.5, stroke = 0.5) +
    scale_x_date(breaks = seq.Date(as.Date("2022/08/01"),
                                   as.Date("2025/08/01"),
                                   "8 months"),
                 date_minor_breaks = "2 months",
                 date_labels = "%Y/%m/%d") +
    scale_y_continuous(limits = c(-5,5),
                       expand = expansion(0,0),
                       oob = scales::oob_keep) +
    guides(shape = "none",
           color = "none") +
    xlab("Date") +
    ylab(paste0("Unit ", gvt_id, " across-track velocity, 11-day mean [cm/d]")) +
    theme_bw() +
    theme(legend.position = c(0.3,0.95),
          legend.justification = c(0.5,1.0)) +
    theme_no_x_axis +
    theme_common
  
  
  
  
  #### [NOT INCLUDED IN PDF] Time series of the daily X velocities, cm/d ------------------------------------------------
  p_ts_vel_x <- ggplot(velocities_df_list[[gvt_id]]) +
    snowcover_bg +
    start_tiltcorr_vline +
    geom_line(aes(x = date_from + 0.5, y = vx_final*100), linewidth = param$velocity_linewidth) +
    geom_point(aes(x = date_from + 0.5, y = vx_final*100), size = 0.5, stroke = 0.5) +
    scale_x_date(breaks = seq.Date(as.Date("2022/08/01"),
                                   as.Date("2025/08/01"),
                                   "8 months"),
                 # "8 months"), # For poster
                 date_minor_breaks = "2 months",
                 date_labels = "%Y/%m/%d") +
    # scale_y_continuous(limits = c(0,param$velocity_annual_xy_limit_plot[gvt_id]),
    #                    expand = expansion(0,0),
    #                    oob = scales::oob_keep) +
    guides(shape = "none",
           color = "none") +
    xlab("Date") +
    ylab(paste0("Unit ", gvt_id, " X velocity [cm/d]")) +
    theme_bw() +
    # theme_bw(base_size = 22) + # For poster
    theme(legend.position = c(0.3,0.95),
          # legend.position = "none", # For poster
          legend.justification = c(0.5,1.0)) +
    theme_no_x_axis +
    theme_common
  
  
  #### [NOT INCLUDED IN PDF] Time series of the daily Y velocities, cm/d ------------------------------------------------
  p_ts_vel_y <- ggplot(velocities_df_list[[gvt_id]]) +
    snowcover_bg +
    start_tiltcorr_vline +
    geom_line(aes(x = date_from + 0.5, y = vy_final*100), linewidth = param$velocity_linewidth) +
    geom_point(aes(x = date_from + 0.5, y = vy_final*100), size = 0.5, stroke = 0.5) +
    scale_x_date(breaks = seq.Date(as.Date("2022/08/01"),
                                   as.Date("2025/08/01"),
                                   "8 months"),
                 # "8 months"), # For poster
                 date_minor_breaks = "2 months",
                 date_labels = "%Y/%m/%d") +
    # scale_y_continuous(limits = c(0,param$velocity_annual_xy_limit_plot[gvt_id]),
    #                    expand = expansion(0,0),
    #                    oob = scales::oob_keep) +
    guides(shape = "none",
           color = "none") +
    xlab("Date") +
    ylab(paste0("Unit ", gvt_id, " Y velocity [cm/d]")) +
    theme_bw() +
    # theme_bw(base_size = 22) + # For poster
    theme(legend.position = c(0.3,0.95),
          # legend.position = "none", # For poster
          legend.justification = c(0.5,1.0)) +
    theme_no_x_axis +
    theme_common
  
  
  
  #### Time series of the daily point elevations --------------------------------------------------
  # We also add a bar chart of daily elevation change.
  zoffset <- floor(min(loc_df_list[[gvt_id]]$z, na.rm=T)-0.5) # To have the bar chart baseline not at 0 (since we plot it alongside absolute elevations).
  zmult   <- 10 # To make the bars of daily change more visible: we upscale them by 10x.
  
  p_ts_z <- ggplot() +
    snowcover_bg +
    start_tiltcorr_vline +
    # geom_col(data = velocities_df_list[[gvt_id]], # Daily change as bar plot: nice also with small plot sizes, but no info on uncertainty (hard to read if we add uncertainties).
    # aes(x = date_from + 0.5,
    # y = vz_final * zmult,
    # fill = valid_logi),
    # width = 1) +
    geom_linerange(data = velocities_df_list[[gvt_id]],  # Daily change as point + uncertainty as line range.
                   aes(x = date_from + 0.5,
                       ymin = (vz_final + vz_error95_lower) * zmult,
                       ymax = (vz_final + vz_error95_upper) * zmult,
                       color = as.character(as.integer(valid_logi)+2)), # We add 2 to accommodate the color in the color scale (different color between main point and its uncertainty range)
                   linewidth = 0.1) +
    geom_point(data = velocities_df_list[[gvt_id]],
               aes(x = date_from + 0.5,
                   y = vz_final * zmult,
                   color = as.character(as.integer(valid_logi))),
               size = 0.3) +
    geom_ribbon(data = loc_df_list[[gvt_id]],            # Daily altitude as line + uncertainty as ribbon.
                aes(x = date, ymin = z - zoffset - z_sigma, ymax = z - zoffset + z_sigma),
                fill = param$color_ribbon_vxy_fill) +
    geom_line(data = loc_df_list[[gvt_id]],
              aes(x = date, y = z - zoffset), linewidth = 0.5, color = "black") +
    scale_x_date(breaks = seq.Date(as.Date("2022/08/01"),
                                   as.Date("2025/08/01"),
                                   "8 months"),
                 date_minor_breaks = "2 months",
                 date_labels = "%Y/%m/%d") +
    xlab("Date") +
    scale_y_continuous(labels = function(y) y + zoffset, # We manually find good limits for this scale.
                       limits = c(min(loc_df_list[[gvt_id]]$z-zoffset-3, na.rm=T), max(loc_df_list[[gvt_id]]$z-zoffset, na.rm=T)),
                       # breaks = pretty(range(z), n = 4),
                       sec.axis = sec_axis(trans=~./zmult,
                                           name=paste0("Unit ", gvt_id, " daily altitude change [m]")),
                       oob = scales::oob_keep) +
    scale_color_manual(name = "Quality",
                       values = c("3" = param$color_daily_dz_bg_valid,
                                  "2" = param$color_daily_dz_bg_outlier,
                                  "1" = param$color_daily_dz_point_valid,
                                  "0" = param$color_daily_dz_point_outlier),
                       labels = c("3" = "Valid",
                                  "2" = "Outlier",
                                  "1" = "Valid",
                                  "0" = "Outlier"),
                       limits = as.character(0:3)) +
    guides(color = "none") +
    ylab(paste0("Unit ", gvt_id, " GPS altitude [m]")) +
    theme_bw() +
    theme(legend.position = c(0.3,0.95),
          legend.justification = c(0.5,1.0)) +
    theme_no_x_axis +
    theme_common
  
  
  
  #### Time series of the daily point elevations, corrected for downslope flow (version 1) --------
  # We also add a bar chart of daily change.
  zoffset_corr1 <- floor(min(loc_df_list[[gvt_id]]$z_corr1, na.rm=T)-0.5) # To have the bar chart baseline not at 0 (since we plot it alongside absolute elevations).
  zmult_corr1   <- 10 # To make the bars of daily change more visible: we upscale them by 10x.
  
  p_ts_z_corr1 <- ggplot() +
    snowcover_bg +
    start_tiltcorr_vline +
    # geom_col(data = velocities_df_list[[gvt_id]], # Daily change as bar plot: nice also with small plot sizes, but no info on uncertainty (hard to read if we add uncertainties).
    # aes(x = date_from + 0.5,
    # y = vz_corr1_final * zmult_corr1,
    # fill = valid_logi),
    # width = 1) +
    geom_linerange(data = velocities_df_list[[gvt_id]],  # Daily change as point + uncertainty as line range.
                   aes(x = date_from + 0.5,
                       ymin = (vz_corr1_final + vz_error95_lower) * zmult_corr1, # We need to relocate the uncertainty range to be around the vz_corr1.
                       ymax = (vz_corr1_final + vz_error95_upper) * zmult_corr1,
                       color = as.character(as.integer(valid_logi)+2)), # We add 2 to accommodate the color in the color scale (different color between main point and its uncertainty range)
                   linewidth = 0.1) +
    geom_point(data = velocities_df_list[[gvt_id]],
               aes(x = date_from + 0.5,
                   y = vz_corr1_final * zmult_corr1,
                   color = as.character(as.integer(valid_logi))),
               size = 0.3) +
    geom_ribbon(data = loc_df_list[[gvt_id]],            # Daily altitude as line + uncertainty as ribbon.
                aes(x = date, ymin = z_corr1 - zoffset_corr1 - z_sigma, ymax = z_corr1 - zoffset_corr1 + z_sigma),
                fill = param$color_ribbon_vxy_fill) +
    geom_line(data = loc_df_list[[gvt_id]],
              aes(x = date, y = z_corr1 - zoffset_corr1), linewidth = 0.5, color = "black") +
    scale_x_date(breaks = seq.Date(as.Date("2022/08/01"),
                                   as.Date("2025/08/01"),
                                   "8 months"),
                 date_minor_breaks = "2 months",
                 date_labels = "%Y/%m/%d") +
    xlab("Date") +
    scale_y_continuous(labels = function(y) y + zoffset_corr1,
                       limits = c(min(loc_df_list[[gvt_id]]$z_corr1-zoffset_corr1-2.5, na.rm=T), max(loc_df_list[[gvt_id]]$z_corr1-zoffset_corr1, na.rm=T)),
                       # breaks = pretty(range(z), n = 4),
                       sec.axis = sec_axis(trans=~./zmult_corr1,
                                           name=paste0("Unit ", gvt_id, " daily altitude change, DEM correction v1 [m]")),
                       oob = scales::oob_keep) +
    scale_color_manual(name = "Quality",
                       values = c("3" = param$color_daily_dz_bg_valid,
                                  "2" = param$color_daily_dz_bg_outlier,
                                  "1" = param$color_daily_dz_point_valid,
                                  "0" = param$color_daily_dz_point_outlier),
                       labels = c("3" = "Valid",
                                  "2" = "Outlier",
                                  "1" = "Valid",
                                  "0" = "Outlier"),
                       limits = as.character(0:3)) +
    guides(color = "none") +
    ylab(paste0("Unit ", gvt_id, " GPS altitude, DEM correction v1 [m]")) +
    theme_bw() +
    theme(legend.position = c(0.3,0.95),
          legend.justification = c(0.5,1.0)) +
    theme_no_x_axis +
    theme_common
  
  
  
  #### Time series of the daily point elevations, corrected for downslope flow (version 2) --------
  # We also add a bar chart of daily change.
  zoffset_corr2 <- floor(min(loc_df_list[[gvt_id]]$z_corr2, na.rm=T)-0.5) # To have the bar chart baseline not at 0 (since we plot it alongside absolute elevations).
  zmult_corr2   <- 10 # To make the bars of daily change more visible: we upscale them by 10x.
  
  p_ts_z_corr2 <- ggplot() +
    snowcover_bg +
    start_tiltcorr_vline +
    # geom_col(data = velocities_df_list[[gvt_id]], # Daily change as bar plot: nice also with small plot sizes, but no info on uncertainty (hard to read if we add uncertainties).
    # aes(x = date_from + 0.5,
    # y = vz_corr2_final * zmult_corr2,
    # fill = valid_logi),
    # width = 1) +
    geom_linerange(data = velocities_df_list[[gvt_id]],  # Daily change as point + uncertainty as line range.
                   aes(x = date_from + 0.5,
                       ymin = (vz_corr2_final+ vz_error95_lower) * zmult_corr2, # We need to relocate the uncertainty range to be around the vz_corr2.
                       ymax = (vz_corr2_final+ vz_error95_upper) * zmult_corr2,
                       color = as.character(as.integer(valid_logi)+2)), # We add 2 to accommodate the color in the color scale (different color between main point and its uncertainty range)
                   linewidth = 0.1) +
    geom_point(data = velocities_df_list[[gvt_id]],
               aes(x = date_from + 0.5,
                   y = vz_corr2_final * zmult_corr2,
                   color = as.character(as.integer(valid_logi))),
               size = 0.3) +
    geom_ribbon(data = loc_df_list[[gvt_id]],            # Daily altitude as line + uncertainty as ribbon.
                aes(x = date, ymin = z_corr2 - zoffset_corr2 - z_sigma, ymax = z_corr2 - zoffset_corr2 + z_sigma),
                fill = param$color_ribbon_vxy_fill) +
    geom_line(data = loc_df_list[[gvt_id]],
              aes(x = date, y = z_corr2 - zoffset_corr2), linewidth = 0.5, color = "black") +
    scale_x_date(breaks = seq.Date(as.Date("2022/08/01"),
                                   as.Date("2025/08/01"),
                                   "8 months"),
                 date_minor_breaks = "2 months",
                 date_labels = "%Y/%m/%d") +
    xlab("Date") +
    scale_y_continuous(labels = function(y) y + zoffset_corr2,
                       limits = c(min(loc_df_list[[gvt_id]]$z_corr2-zoffset_corr2-2.5, na.rm=T), max(loc_df_list[[gvt_id]]$z_corr2-zoffset_corr2, na.rm=T)),
                       # breaks = pretty(range(z), n = 4),
                       sec.axis = sec_axis(trans=~./zmult_corr2,
                                           name=paste0("Unit ", gvt_id, " daily altitude change, DEM correction v2 [m]")),
                       # name=paste0("Altitude change [m]")), # For poster
                       oob = scales::oob_keep) +
    scale_color_manual(name = "Quality",
                       values = c("3" = param$color_daily_dz_bg_valid,
                                  "2" = param$color_daily_dz_bg_outlier,
                                  "1" = param$color_daily_dz_point_valid,
                                  "0" = param$color_daily_dz_point_outlier),
                       labels = c("3" = "Valid",
                                  "2" = "Outlier",
                                  "1" = "Valid",
                                  "0" = "Outlier"),
                       limits = as.character(0:3)) +
    guides(color = "none") +
    ylab(paste0("Unit ", gvt_id, " GPS altitude [m], DEM correction v2")) +
    # ylab(paste0("Altitude [m]")) + # For poster
    theme_bw() +
    # theme_bw(base_size = 22) + # For poster
    theme(legend.position = c(0.3,0.95),
          # legend.position = "none", # For poster
          legend.justification = c(0.5,1.0)) +
    theme_no_x_axis +
    theme_common
  
  
  
  
  #### Time series of daily XY velocities, with small inset of daily Z velocities (corr2) ---------
  p_ts_vel_xy_inset_z <- p_ts_vel_xy +
    snowcover_bg +
    start_tiltcorr_vline +
    annotation_custom(ggplotGrob(p_ts_z_corr2 +
                                   ylab ("Altitude [m]") +
                                   scale_y_continuous(labels = function(y) y + zoffset_corr2,
                                                      limits = c(min(loc_df_list[[gvt_id]]$z_corr2-zoffset_corr2-2.5, na.rm=T), max(loc_df_list[[gvt_id]]$z_corr2-zoffset_corr2, na.rm=T)),
                                                      sec.axis = sec_axis(trans=~./zmult_corr2,
                                                                          name=paste0("Daily dh [m]")),
                                                      oob = scales::oob_keep)),
                      xmin = as.Date("2023/10/01"),
                      xmax = as.Date("2024/09/01"),
                      ymin = param$velocity_annual_xy_limit_plot[gvt_id]*0.6,
                      ymax = param$velocity_annual_xy_limit_plot[gvt_id]*1.0)
  
  
  
  
  #### Time series of 11-day mean vertical velocity, mm/d -----------------------------------------
  p_ts_vel_z_11d <- ggplot(velocities_df_list[[gvt_id]]) +
    snowcover_bg +
    start_tiltcorr_vline +
    geom_line(aes(x = date_from + 0.5, y = vz_final_11d*1000), linewidth = param$velocity_linewidth) +
    geom_point(aes(x = date_from + 0.5, y = vz_final_11d*1000), size = 0.5, stroke = 0.5) +
    scale_x_date(breaks = seq.Date(as.Date("2022/08/01"),
                                   as.Date("2025/08/01"),
                                   "8 months"),
                 date_minor_breaks = "2 months",
                 date_labels = "%Y/%m/%d") +
    scale_y_continuous(limits = c(-150,150),
                       expand = expansion(0,0),
                       oob = scales::oob_keep) +
    guides(shape = "none",
           color = "none") +
    xlab("Date") +
    ylab(paste0("Unit ", gvt_id, " vertical velocity, 11-day mean [mm/d]")) +
    theme_bw() +
    theme(legend.position = c(0.3,0.95),
          legend.justification = c(0.5,1.0)) +
    theme_no_x_axis +
    theme_common
  
  
  
  #### Time series of 11-day mean vertical velocity with DEM correction 1, mm/d -----------------------------------------
  p_ts_vel_z_corr1_11d <- ggplot(velocities_df_list[[gvt_id]]) +
    snowcover_bg +
    start_tiltcorr_vline +
    geom_line(aes(x = date_from + 0.5, y = vz_corr1_final_11d*1000), linewidth = param$velocity_linewidth) +
    geom_point(aes(x = date_from + 0.5, y = vz_corr1_final_11d*1000), size = 0.5, stroke = 0.5) +
    scale_x_date(breaks = seq.Date(as.Date("2022/08/01"),
                                   as.Date("2025/08/01"),
                                   "8 months"),
                 date_minor_breaks = "2 months",
                 date_labels = "%Y/%m/%d") +
    scale_y_continuous(limits = c(-150,150),
                       expand = expansion(0,0),
                       oob = scales::oob_keep) +
    guides(shape = "none",
           color = "none") +
    xlab("Date") +
    ylab(paste0("Unit ", gvt_id, " vertical velocity corr1, 11-day mean [mm/d]")) +
    theme_bw() +
    theme(legend.position = c(0.3,0.95),
          legend.justification = c(0.5,1.0)) +
    theme_no_x_axis +
    theme_common
  
  
  
  #### Time series of 11-day mean vertical velocity with DEM correction 2, mm/d -----------------------------------------
  p_ts_vel_z_corr2_11d <- ggplot(velocities_df_list[[gvt_id]]) +
    snowcover_bg +
    start_tiltcorr_vline +
    geom_line(aes(x = date_from + 0.5, y = vz_corr2_final_11d*1000), linewidth = param$velocity_linewidth) +
    geom_point(aes(x = date_from + 0.5, y = vz_corr2_final_11d*1000), size = 0.5, stroke = 0.5) +
    scale_x_date(breaks = seq.Date(as.Date("2022/08/01"),
                                   as.Date("2025/08/01"),
                                   "8 months"),
                 date_minor_breaks = "2 months",
                 date_labels = "%Y/%m/%d") +
    scale_y_continuous(limits = c(-150,150),
                       expand = expansion(0,0),
                       oob = scales::oob_keep) +
    guides(shape = "none",
           color = "none") +
    xlab("Date") +
    ylab(paste0("Unit ", gvt_id, " vertical velocity corr2, 11-day mean [mm/d]")) +
    theme_bw() +
    theme(legend.position = c(0.3,0.95),
          legend.justification = c(0.5,1.0)) +
    theme_no_x_axis +
    theme_common
  
  
  #### Time series of 5-day mean XY velocities, m/yr --------------------------------------------------------------------
  p_ts_vel_xy_5d <- ggplot(velocities_df_list[[gvt_id]]) +
    snowcover_bg +
    start_tiltcorr_vline +
    geom_line(aes(x = date_from + 0.5, y = vxy_final_5d*365.25), linewidth = param$velocity_linewidth) +
    geom_point(aes(x = date_from + 0.5, y = vxy_final_5d*365.25), size = 0.5, stroke = 0.5) +
    scale_x_date(breaks = seq.Date(as.Date("2022/08/01"),
                                   as.Date("2025/08/01"),
                                   "8 months"),
                 date_minor_breaks = "2 months",
                 date_labels = "%Y/%m/%d") +
    scale_y_continuous(limits = c(0,param$velocity_annual_xy_limit_plot[gvt_id]),
                       expand = expansion(0,0),
                       oob = scales::oob_keep) +
    guides(shape = "none",
           color = "none") +
    xlab("Date") +
    ylab(paste0("Unit ", gvt_id, " XY velocity, 5-day mean [m/yr]")) +
    theme_bw() +
    theme(legend.position = c(0.3,0.95),
          legend.justification = c(0.5,1.0)) +
    theme_no_x_axis +
    theme_common
  
  
  
  
  #### XY-along and Z velocity, zoomed in on 2023 spring ------------------------------------------
  # Unit: cm/d
  
  # 3 plots in the list (1 per year)
  p_ts_spring_l <- list()
  
  
  for (pl_id in 1:3) {
    
    # Quirk for GVT 2
    if ((gvt_id == 2) && (pl_id > 1)) {
      p_ts_spring_l[[pl_id]] <- ggplot(data = data.frame(x=1,y=1)) +
        geom_point(aes(x = x, y = y)) +
        theme_void()
      next
    }
    
    date1 <- param$dates_spring_list[[gvt_id]][(pl_id-1)*2+1]
    date2 <- param$dates_spring_list[[gvt_id]][(pl_id-1)*2+2]
    
    ids_vel_sel <- which((velocities_df_list[[gvt_id]]$date_from >= date1) & (velocities_df_list[[gvt_id]]$date_to <= date2))
    ids_loc_sel <- which((loc_df_list[[gvt_id]]$date >= date1) & (loc_df_list[[gvt_id]]$date <= date2))
    df_xy <- velocities_df_list[[gvt_id]][ids_vel_sel,]
    df_z  <- loc_df_list[[gvt_id]][ids_loc_sel,]
    
    yrange1 <- c(0,max(df_xy$vxy_along_final, na.rm=T)*1.1)
    
    # Rescale to prepare for secondary axis in plot.
    fact1 <-  - min(df_z$z_corr1, na.rm = T)
    fact2 <- 1 / diff(range(df_z$z_corr1, na.rm = T)) * 0.25*yrange1[2]*100
    df_z$z_plot <- (df_z$z_corr1 + fact1) * fact2
    
    
    p_ts_spring_l[[pl_id]] <- ggplot(df_xy) +
      geom_ribbon(aes(x = date_from + 0.5, ymin = (vxy_along_final + vxy_along_error95_lower)*100, ymax = (vxy_along_final + vxy_along_error95_upper)*100),
                  fill = param$color_ribbon_vxy_fill, color = param$color_ribbon_vxy_color) +
      # snowcover_bg +
      # start_tiltcorr_vline +
      geom_line(aes(x = date_from + 0.5, y = vxy_along_final*100, color = "vxy"), linewidth = param$velocity_linewidth) +
      geom_line(data = df_z, aes(x = date, y = z_plot, color = "z"), linewidth = param$velocity_linewidth*2) +
      scale_x_date(breaks = seq.Date(date1, date2, "1 month"),
                   limits = c(date1, date2),
                   oob = scales::oob_keep,
                   # "8 months"), # For poster
                   # date_minor_breaks = "2 months",
                   date_labels = "%Y/%m/%d") +
      scale_y_continuous(limits = yrange1*100,
                         expand = expansion(0,0),
                         oob = scales::oob_keep,
                         sec.axis = sec_axis(~./fact2-fact1, name="Downslope-corrected elevation [m asl]")) +
      scale_color_manual(name = "Legend",
                         labels = c("vxy" = "XY velocity",
                                    "z" = "Elevation"),
                         values = c("vxy" = "black",
                                    "z" = "#8888DD")) +
      guides(shape = "none") +
      xlab("Date") +
      ylab(paste0("Unit ", gvt_id, " along-track velocity [cm/d]")) +
      # ylab(paste0("GVT", gvt_id, " XY velocity [m/yr]")) + # For poster
      theme_bw() +
      # theme_bw(base_size = 22) + # For poster
      theme(legend.position = c(0.2,0.95),
            # legend.position = "none", # For poster
            legend.justification = c(0.5,1.0)) +
      theme_no_x_axis +
      theme_common
    
    
  }
  
  
  #### Time series of the daily XYZ sigmas --------------------------------------------------------
  df_sigmas_melt <- melt(loc_df_list[[gvt_id]],
                         id.vars = c("date"),
                         measure.vars = c("x_sigma", "y_sigma", "z_sigma"))
  p_sigmas <- ggplot(df_sigmas_melt) +
    geom_line(aes(x = date, y = value, color = variable), linewidth = param$velocity_linewidth) +
    geom_point(aes(x = date, y = value, color = variable), size = 0.5, stroke = 0.5) +
    scale_x_date(breaks = seq.Date(as.Date("2022/08/01"),
                                   as.Date("2025/08/01"),
                                   "8 months"),
                 date_minor_breaks = "2 months",
                 date_labels = "%Y/%m/%d") +
    scale_y_continuous(limits = c(0,0.10),
                       expand = expansion(c(0,0.03)),
                       oob = scales::oob_keep) +
    scale_color_brewer(name = "Component",
                       type = "qual",
                       palette = "Dark2",
                       labels = c("x_sigma" = "Longitude",
                                  "y_sigma" = "Latitude",
                                  "z_sigma" = "Altitude")) +
    xlab("Date") +
    ylab(paste0("Unit ", gvt_id, " XYZ sigmas (95 %) [m]")) +
    theme_bw() +
    theme(legend.position = c(0.3,0.95),
          legend.justification = c(0.5,1.0)) +
    theme_no_x_axis +
    theme_common
  
  
  
  #### Time series of the mean monthly velocities -------------------------------------------------
  # We exclude the very first month (July 2022) as incomplete.
  p_ts_monthly_vxy <- ggplot(velocities_monthly_df_list[[gvt_id]]) +
    snowcover_bg +
    start_tiltcorr_vline +
    geom_line(aes(x = date_ref, y = vxy_along*365.25), linewidth = param$velocity_linewidth) +
    geom_point(aes(x = date_ref, y = vxy_along*365.25), size = 0.5, stroke = 0.5) +
    scale_x_date(limits = c(param$date_start,
                            param$date_end),
                 breaks = seq.Date(as.Date("2022/08/01"),
                                   as.Date("2025/08/01"),
                                   "8 months"),
                 date_minor_breaks = "2 months",
                 date_labels = "%Y/%m/%d") +
    scale_y_continuous(limits = c(0,param$monthly_velocity_limit_plot[gvt_id]),
                       expand = expansion(0,0),
                       oob = scales::oob_keep) +
    xlab("Date") +
    ylab(paste0("Unit ", gvt_id, " mean monthly along-track velocity [m/yr]")) +
    theme_bw() +
    theme(plot.margin = margin(14, 28, 14, 7, "pt")) +
    theme_no_x_axis +
    theme_common
  
  
  
  #### Scatterplot of X vs Y velocity -----------------------------------------------------------
  mod_scatter <- lm(data = velocities_df_list[[gvt_id]][ids_velocities_not_outliers,],
                    formula = vy~vx)
  mod_lab <- grobTree(textGrob(paste0("R^2 = ", sprintf("%.3f", summary(mod_scatter)$r.squared)), x = 0.95,  y = 0.05, hjust = 1, vjust = 0,
                               gp = gpar(col="black", fontsize = 10)))
  p_scatter_vel_x_y <- ggplot(velocities_df_list[[gvt_id]][ids_velocities_not_outliers,]) +
    geom_point(aes(x = vx, y = vy, color = type), size = 0.5, stroke = 0.5) +
    geom_abline(slope = mod_scatter$coefficients[2], intercept = mod_scatter$coefficients[1], linewidth = 0.2) +
    annotation_custom(mod_lab) +
    xlab(paste0("Unit ", gvt_id, " East-West velocity [m/day]")) +
    ylab(paste0("Unit ", gvt_id, " North-South velocity [m/day]")) +
    scale_color_manual(values = c("measured" = "#808080",
                                  "interpolated" = param$color_interpolated)) +
    theme_bw() +
    theme_common # Bold text.
  
  
  
  #### Scatterplot of horizontal vs vertical velocities -----------------------------------------
  mod_scatter <- lm(data = velocities_df_list[[gvt_id]][ids_velocities_not_outliers,],
                    formula = vz~vxy)
  mod_lab <- grobTree(textGrob(paste0("R^2 = ", sprintf("%.3f", summary(mod_scatter)$r.squared)), x = 0.05,  y = 0.05, hjust = 0, vjust = 0,
                               gp = gpar(col="black", fontsize = 10)))
  p_scatter_vel_xy_z <- ggplot(velocities_df_list[[gvt_id]][ids_velocities_not_outliers,]) +
    geom_point(aes(x = vxy, y = vz, color = type), size = 0.5, stroke = 0.5) +
    # geom_abline(slope = mod_scatter$coefficients[2], intercept = mod_scatter$coefficients[1], linewidth = 0.2) +
    annotation_custom(mod_lab) +
    xlim(0,0.5) +
    xlab(paste0("Unit ", gvt_id, " horizontal velocity [m/day]")) +
    ylab(paste0("Unit ", gvt_id, " vertical movement [m/day]")) +
    scale_color_manual(values = c("measured" = "#808080",
                                  "interpolated" = param$color_interpolated)) +
    theme_bw() +
    theme_common # Bold text.
  
  
  
  #### Combine plots ----------------------------------------------------------------------------
  p_all_list <- list(p_loc_xy,
                     p_ts_vel_xy,
                     p_meteo_daily,
                     p_ts_vel_xy_along,
                     p_meteo_daily,
                     p_ts_vel_xy_across,
                     p_meteo_daily,
                     p_ts_vel_xy_across_along_ratio,
                     p_meteo_daily,
                     p_ts_vel_xy_along_11d,
                     p_meteo_daily,
                     p_ts_vel_xy_across_11d,
                     p_meteo_daily,
                     p_ts_z,
                     p_meteo_daily,
                     p_ts_z_corr1,
                     p_meteo_daily,
                     p_ts_z_corr2,
                     p_meteo_daily,
                     p_ts_vel_xy_inset_z,
                     p_meteo_daily,
                     p_ts_vel_z_11d,
                     p_meteo_daily,
                     p_ts_vel_z_corr1_11d,
                     p_meteo_daily,
                     p_ts_vel_z_corr2_11d,
                     p_meteo_daily,
                     p_ts_vel_xy_5d,
                     p_meteo_daily,
                     
                     p_ts_spring_l[[1]],
                     p_ts_spring_l[[2]],
                     p_ts_spring_l[[3]],
                     
                     p_sigmas,
                     p_meteo_daily,
                     p_ts_monthly_vxy,
                     p_meteo_monthly,
                     p_scatter_vel_x_y,
                     p_scatter_vel_xy_z)
  
  p_out_p1 <- egg::ggarrange(plots = p_all_list[1], draw = FALSE)
  p_out_p2 <- egg::ggarrange(plots = p_all_list[2:5], ncol = 1, heights = c(0.8,0.2,0.8,0.2), draw = FALSE)
  p_out_p3 <- egg::ggarrange(plots = p_all_list[6:9], ncol = 1, heights = c(0.8,0.2,0.8,0.2), draw = FALSE)
  p_out_p4 <- egg::ggarrange(plots = p_all_list[10:13], ncol = 1, heights = c(0.8,0.2,0.8,0.2), draw = FALSE) # X and Y velocities, not interesting
  p_out_p5 <- egg::ggarrange(plots = p_all_list[14:17], ncol = 1, heights = c(0.8,0.2,0.8,0.2), draw = FALSE)
  p_out_p6 <- egg::ggarrange(plots = p_all_list[18:21], ncol = 1, heights = c(0.8,0.2,0.8,0.2), draw = FALSE)
  p_out_p7 <- egg::ggarrange(plots = p_all_list[22:25], ncol = 1, heights = c(0.8,0.2,0.8,0.2), draw = FALSE)
  p_out_p8 <- egg::ggarrange(plots = p_all_list[26:29], ncol = 1, heights = c(0.8,0.2,0.8,0.2), draw = FALSE)
  p_out_p9 <- egg::ggarrange(plots = p_all_list[30:32], ncol = 1, heights = c(0.8,0.8,0.8), draw = FALSE)
  p_out_p10 <- egg::ggarrange(plots = p_all_list[33:36], ncol = 1, heights = c(0.8,0.2,0.8,0.2), draw = FALSE)
  p_out_p11 <- egg::ggarrange(plots = p_all_list[37:38], ncol = 1, draw = FALSE)
  
  ggexport(list(p_out_p1, p_out_p2, p_out_p3, p_out_p4, p_out_p5, p_out_p6, p_out_p7, p_out_p8, p_out_p9, p_out_p10, p_out_p11),
           filename = outfile_p,
           width = 21 * param$plot_size_mult,
           height = 29.7 * param$plot_size_mult)
  
}


# To remove X axis from plots which receive it from the meteo plot.
theme_no_x_axis <- theme(
  axis.title.x = element_blank(),
  axis.text.x = element_blank(),
  axis.ticks.length.x = unit(0,"pt"),
  axis.ticks.x = element_blank()
)


# To have bold text. Used also within func_plot_meteo.R.
theme_common <- theme(
  text = element_text(face = "bold")
)
