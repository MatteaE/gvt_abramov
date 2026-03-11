# Here we set the parameters used during the analysis of Cryologger data.

# Parameters:
# number of units,
# start and end date,
# dates to consider as "winter" (for scatterplots)
# path to raster DEM,
# whether to load velocity sigmas from RData,
# number of Montecarlo points to estimate velocity 95 % uncertainty,
# upper velocity threshold (and heading deviation) for accepting a value,
# plot options,
# information on snow cover,
# indices of velocity outliers.

func_set_params <- function() {
  
  param <- list()
  
  
  # . Parameters for velocity uncertainties -------------------------------------------------------
  # Load velocity sigmas from RData?
  param$vel_sigma_rdata_logi <- FALSE
  
  # Number of points to compute velocity uncertainties.
  param$montecarlo_points_n <- 1e5 # Use at least 1e4 for decent results (but slower!)
  
  
  
  
  # . Thresholds for outliers ---------------------------------------------------------------------
  param$dem_dz_thresh <- 0.05 # If the DEM correction (from XY movement) has an absolute change by more than this amount [m] in a single day, discard it and linearly interpolate (used for unit relocation/straightening, when XY movement is big - velocities are discarded on those days, but the vertical jump still affects the cumsum() and thus all later values of z_corr1 and z_corr2).
  
  # . . Automated detection of velocity outliers --------------------------------------------------
  # Should we try to recover consecutive daily outliers with aggregation?
  # If yes, we try replacing each set of 2+ outliers with the respective
  # multi-day average and we check whether that one is better behaved
  # (i.e., not an across/along outlier) than the two individual days.
  # If it is for every single day, then we adopt it.
  param$aggregate_to_recover_outliers_logi <- TRUE
  
  
  # . Plotting parameters -------------------------------------------------------------------------
  param$color_daily_dz_point_valid    <- "#505050FF"
  param$color_daily_dz_point_outlier  <- "#D02020"
  param$color_daily_dz_bg_valid       <- "#B0B0B0FF"
  param$color_daily_dz_bg_outlier     <- "#E04040"
  param$color_interpolated            <- "#D6808080"
  param$color_snowcover               <- "#0080FF"
  param$color_snowcover_deep          <- "#000080"
  # param$color_snowcover             <- "#A0D0F080"
  # param$color_snowcover_deep        <- "#7090C880"
  param$color_ribbon_vxy_fill         <- "#D0D0D0FF"
  param$color_ribbon_vxy_color        <- "#C0C0C000"
  param$monthly_velocity_limit_plot   <- c(120, 80, 50, 80)
  param$velocity_annual_xy_limit_plot <- c(150, 100, 100, 150)
  param$velocity_linewidth            <- 0.2
  param$vline_linewidth               <- 0.5 # Thickness of vertical lines (e.g. to mark the start of tilt correction)
  param$vline_purple                  <- "#FF00FF" # Color of vertical line to mark start of tilt correction
  param$plot_size_mult                <- 0.4
  
  
  
  
  # . Dates parameters ----------------------------------------------------------------------------
  # . . Overall dates to consider -----------------------------------------------------------------
  param$date_start   <- as.Date("2022/07/27")
  param$date_end     <- as.Date("2025/07/22")
  
  
  
  # . . Normal snow cover -------------------------------------------------------------------------
  # Days when each GVT unit was snow-covered, from satellite pictures.
  # We add a blue shaded background for these.
  param$snow_cover_dates_list <- list(
    data.frame(date = c(seq.Date(as.Date("2022/10/01"), as.Date("2023/07/22"), "1 day"), # GVT 1
                        seq.Date(as.Date("2023/08/27"), as.Date("2023/09/05"), "1 day"),
                        seq.Date(as.Date("2023/09/20"), as.Date("2024/07/27"), "1 day"),
                        seq.Date(as.Date("2024/08/28"), as.Date("2024/08/31"), "1 day"),
                        seq.Date(as.Date("2024/09/09"), as.Date("2024/09/21"), "1 day"),
                        seq.Date(as.Date("2024/09/25"), as.Date("2025/07/04"), "1 day"),
                        seq.Date(as.Date("2025/07/10"), as.Date("2025/07/10"), "1 day"))),
    data.frame(date = c(seq.Date(as.Date("2022/10/01"), as.Date("2023/07/03"), "1 day"), # GVT 2
                        seq.Date(as.Date("2023/07/06"), as.Date("2023/07/09"), "1 day"),
                        seq.Date(as.Date("2023/08/27"), as.Date("2023/09/02"), "1 day"),
                        seq.Date(as.Date("2023/09/04"), as.Date("2023/09/05"), "1 day"),
                        seq.Date(as.Date("2023/09/20"), as.Date("2024/07/03"), "1 day"),
                        seq.Date(as.Date("2024/08/28"), as.Date("2024/08/31"), "1 day"),
                        seq.Date(as.Date("2024/09/09"), as.Date("2024/09/14"), "1 day"),
                        seq.Date(as.Date("2024/09/16"), as.Date("2024/09/20"), "1 day"),
                        seq.Date(as.Date("2024/09/25"), as.Date("2025/06/22"), "1 day"))),
    data.frame(date = c(seq.Date(as.Date("2022/10/01"), as.Date("2023/06/21"), "1 day"), # GVT 3
                        seq.Date(as.Date("2023/07/06"), as.Date("2023/07/09"), "1 day"),
                        seq.Date(as.Date("2023/08/27"), as.Date("2023/08/31"), "1 day"),
                        seq.Date(as.Date("2023/09/04"), as.Date("2023/09/04"), "1 day"),
                        seq.Date(as.Date("2023/09/20"), as.Date("2024/06/22"), "1 day"),
                        seq.Date(as.Date("2024/08/28"), as.Date("2024/08/30"), "1 day"),
                        seq.Date(as.Date("2024/09/09"), as.Date("2024/09/12"), "1 day"),
                        seq.Date(as.Date("2024/09/16"), as.Date("2024/09/20"), "1 day"),
                        seq.Date(as.Date("2024/09/25"), as.Date("2025/06/13"), "1 day"))),
    data.frame(date = c(seq.Date(as.Date("2022/10/01"), as.Date("2023/07/19"), "1 day"), # GVT 4
                        seq.Date(as.Date("2023/08/27"), as.Date("2023/09/05"), "1 day"),
                        seq.Date(as.Date("2023/09/20"), as.Date("2024/07/19"), "1 day"),
                        seq.Date(as.Date("2024/08/28"), as.Date("2024/08/31"), "1 day"),
                        seq.Date(as.Date("2024/09/09"), as.Date("2024/09/21"), "1 day"),
                        seq.Date(as.Date("2024/09/25"), as.Date("2025/07/02"), "1 day"),
                        seq.Date(as.Date("2025/07/10"), as.Date("2025/07/10"), "1 day")))
  )
  
  
  
  # . . Deep snow cover ---------------------------------------------------------------------------
  # Days when each GVT unit was snow-covered with more than 3 m of snow, from battery voltage.
  # We add a dark blue shaded background for these.
  param$snow_cover_deep_dates_list <- list(
    data.frame(date = seq.Date(as.Date("2023/02/16"), as.Date("2023/05/29"), "1 day")),
    data.frame(date = as.Date(integer(0))),
    data.frame(date = as.Date(integer(0))),
    data.frame(date = seq.Date(as.Date("2023/02/16"), as.Date("2023/05/31"), "1 day"))
  )
  
  
  
  # . . "Safety" snow cover (with margin) ---------------------------------------------------------
  # We extend the snow-free periods by this amount in both directions, only for the calculation of the tilt-derived
  # uncertainties so that we know that there is some thickness of snow cover
  # (otherwise, very close to the passing of the TSL, tilt-derived uncertainties
  # increase to non-snow-covered levels).
  param$tilt_sigma_extend_snowfree_days_n <- 3
  
  
  
  # . . Winter dates for emergence velocity -------------------------------------------------------
  # Winter days, over which we take the emergence amount as is
  # (to compute total emergence over the year).
  param$emergence_velocity_winter_dates <- seq.Date(
    as.Date("2022/10/01"),
    as.Date("2023/06/15"),
    "1 day"
  )
  
  # Early winter days, over which we compute emergence velocity
  # to compute emergence amount in the melt season before winter starts.
  param$emergence_velocity_earlywinter_dates <- seq.Date(
    as.Date("2022/10/15"),
    as.Date("2022/11/15"),
    "1 day"
  )
  
  # Late winter days, over which we compute emergence velocity
  # to compute emergence amount in the melt season after winter ends.
  param$emergence_velocity_latewinter_dates <- seq.Date(
    as.Date("2023/05/01"),
    as.Date("2023/06/01"),
    "1 day"
  )
  
  
  
  # . . Manually marked dates of velocity outliers ------------------------------------------------
  # These are matched as date_to (not date_from).
  # They correspond to relocations/straightening/servicing of the units.
  param$outliers_manual_dates_list <- list(
    # GVT 1
    as.Date(c("2023/07/24")  # Mast straightening
    ),
    # GVT 2
    c(as.Date(c("2023/06/28",
                "2023/07/13",
                "2023/07/26", "2023/07/27"
    )),
    seq.Date(as.Date("2023/08/27"),
             as.Date("2024/07/22"),
             "1 day")
    ),
    # GVT 3
    as.Date(c("2023/07/24", "2023/07/25",
              "2023/08/27", "2023/08/28", "2023/08/29",
              "2024/07/22")
    ),
    # GVT 4
    as.Date(c("2023/07/24")
    )
  )
  
  
  # . . Starting date_to for the tilt-corrected velocity data -------------------------------------
  # One day later than the first tilt measurement, since the correction is a *change* of tilt.
  param$tilt_correction_start <- as.Date("2024/07/23")
  
  
  
  # . . Dates for the zoomed-in spring plots ------------------------------------------------------
  param$dates_spring_list <- list(
    # GVT 1
    as.Date(c("2023/05/20", "2023/07/20",
              "2024/05/20", "2024/07/20",
              "2025/05/20", "2025/07/20")),
    # GVT 2
    as.Date(c("2023/05/20", "2023/07/20",
              "2024/05/20", "2024/07/20",
              "2025/05/20", "2025/07/20")),
    # GVT 3
    as.Date(c("2023/05/20", "2023/07/20",
              "2024/05/20", "2024/07/20",
              "2025/05/20", "2025/07/20")),
    # GVT 4
    as.Date(c("2023/05/20", "2023/07/20",
              "2024/05/20", "2024/07/20",
              "2025/05/20", "2025/07/20"))
  )
  
  
  
  
  # . Parameters for inclinometer processing ------------------------------------------------------
  param$tilt_data_p <- file.path("../../../../tilt/data/")
  
  # Dates for which we create an output df of angles.
  param$tilt_date_start <- as.Date("2024/07/22")
  param$tilt_date_end   <- as.Date("2025/07/22")
  
  # Earliest and latest time of day (UTC) to include in the aggregation of the angles.
  # These can be for example the same as the Cryologger logging times,
  # or we may want to only consider the latter part of the window, when PPP is converging.
  # Probably little difference.
  param$tilt_time_start_utc <- "11:00:00"
  param$tilt_time_end_utc   <- "14:00:00"
  
  # (Automatically-estimated) yaw angle for tilt calculations.
  param$tilt_yaws_deg <- c(170, NA_real_, 70, 90)
  
  # Antenna height for tilt calculations.
  param$tilt_antenna_heights <- c(3, 3, 3, 3)
  
  
  
  
  
  # . Other parameters ----------------------------------------------------------------------------
  # Correction for GVT2 displacement when it was
  # manually moved in early summer 2023.
  # We use this only for the (second-order) correction
  # of vertical velocity when we compute ice melt from lowering.
  # Value is as if displacement had an NA on the day
  # when the unit was moved, and were linearly interpolated for that day.
  param$corr_gvt2_displ <- 0.402182
  
  
  # Number of units, used to generate data structures.
  param$gvt_n <- 4
  
  # DEM path for DEM-based altitude correction.
  param$dem_ras_p <- "../../../../dems/dem_2022-09-05.tif"
  
  
  
  return(param)
  
}
