# This function computes daily velocities.
# Specifically, the output data.frame contains daily
# vx, vy, vz, vz_corr1, vz_corr2.
func_compute_daily_velocities <- function(loc_df_list,
                                          df_id_firstlast_meas,
                                          dates_blueprint,
                                          param) {
  
  
  days_n          <- length(dates_blueprint)
  
  #### Prepare empty data structures --------------------------------------------------------------
  velocities_df_list <- list()
  velocities_df_empty <- data.frame(
    day_from_id           = 1:(days_n-1),
    day_to_id             = 2:days_n,
    date_from             = dates_blueprint[1:(days_n-1)], # Succession of days: start of the 24h interval that the reported velocities refer to.
    date_to               = dates_blueprint[-1],           # Succession of days: end of the 24h interval that the reported velocities refer to.
    calculation_date_from = as.Date(NA_character_),        # Start of the period over which the reported velocities are calculated. This and the next one do not match date_from and date_to every time that one or more days have unmeasured position - there, calculation periods are two days or more.
    calculation_date_to   = as.Date(NA_character_),        # End of the period over which the reported velocities are calculated.
    type                  = "measured",  # Options (set later): "measured" (actual 24h velocity), "interpolated" (average velocity over a period of 2 days or more, when location data are gappy) and "missing" (leading/trailing NAs, velocities cannot be computed).
    valid_logi            = TRUE,        # During quality check we will set outliers to FALSE.
    vx                    = NA_real_,
    vy                    = NA_real_,
    vz                    = NA_real_,
    vz_corr1              = NA_real_,   # Vertical velocity corrected for downslope flow, version 1 (sampling the DEM at increasing distances)
    vz_corr2              = NA_real_   # Same as previous one, but always sampling the DEM in the vicinity of the initial location (since the surface also moves downslope with the tripod).
  )
  
  
  
  #### Loop on the GVT units to compute daily velocities ------------------------------------------
  vel_dt_list <- list() # Here we store the vel_dt that we use for the RLE, because we reuse it while postprocessing velocities.
  for (gvt_id in 1:param$gvt_n) {
    
    # Initialize the current unit's data frame within the list.
    velocities_df_list[[gvt_id]] <- velocities_df_empty
    
    
    loc_df_cur <- loc_df_list[[gvt_id]]
    
    
    # . Use RLE to support missing daily positions ------------------------------------------------
    
    # This RLE result will always start with FALSE (i.e. valid data)
    # because while loading data we have stripped all leading and trailing
    # NAs in the positions.
    na_rle <- rle(is.na(loc_df_cur$x_utm[df_id_firstlast_meas$id_first_meas[gvt_id]:df_id_firstlast_meas$id_last_meas[gvt_id]]))
    
    # vel_dt is the duration (in days) over which each velocity is calculated.
    vel_dt <- NULL
    for (rle_id in 1:length(na_rle$values)) {
      if (na_rle$values[rle_id] == FALSE) {
        if (na_rle$lengths[rle_id] != 1) {
          vel_dt <- append(vel_dt, rep(1, na_rle$lengths[rle_id] - 1))
        }
      } else {
        vel_dt <- append(vel_dt, na_rle$lengths[rle_id] + 1)
      }
    }
    vel_dt_list[[gvt_id]] <- vel_dt
    
    # These are the location numbers without any NA, for vectorized differencing.
    x_compact <- na.omit(loc_df_cur$x_utm)
    y_compact <- na.omit(loc_df_cur$y_utm)
    z_compact <- na.omit(loc_df_cur$z)
    z_corr1_compact <- na.omit(loc_df_cur$z_corr1)
    z_corr2_compact <- na.omit(loc_df_cur$z_corr2)
    compact_n <- length(x_compact)
    
    
    # . Reassemble velocity from RLE --------------------------------------------------------------
    # Now reassemble the full velocity series and insert them as appropriate
    # (i.e. between the first and last measured positions, the last
    # has a -1 since we are inserting velocities).
    insert_ids <- df_id_firstlast_meas$id_first_meas[gvt_id]:(df_id_firstlast_meas$id_last_meas[gvt_id]-1)
    
    vx <- inverse.rle(list(lengths = vel_dt,
                           values  = (x_compact[-1] - x_compact[-compact_n]) / vel_dt))
    velocities_df_list[[gvt_id]]$vx[insert_ids] <- vx
    
    vy <- inverse.rle(list(lengths = vel_dt,
                           values  = (y_compact[-1] - y_compact[-compact_n]) / vel_dt))
    velocities_df_list[[gvt_id]]$vy[insert_ids] <- vy
    
    vz <- inverse.rle(list(lengths = vel_dt,
                           values  = (z_compact[-1] - z_compact[-compact_n]) / vel_dt))
    velocities_df_list[[gvt_id]]$vz[insert_ids] <- vz
    
    vz_corr1 <- inverse.rle(list(lengths = vel_dt,
                                 values  = (z_corr1_compact[-1] - z_corr1_compact[-compact_n]) / vel_dt))
    velocities_df_list[[gvt_id]]$vz_corr1[insert_ids] <- vz_corr1
    
    vz_corr2 <- inverse.rle(list(lengths = vel_dt,
                                 values  = (z_corr2_compact[-1] - z_corr2_compact[-compact_n]) / vel_dt))
    velocities_df_list[[gvt_id]]$vz_corr2[insert_ids] <- vz_corr2
    
    
    # Compute dates of calculated velocities.
    location_valid_ids <- which(!is.na(loc_df_cur$x_utm))
    location_valid_dates_from <- velocities_df_list[[gvt_id]]$date_from[location_valid_ids[-length(location_valid_ids)]] # Remove last element (we want date_from).
    location_valid_dates_to   <- velocities_df_list[[gvt_id]]$date_from[location_valid_ids[-1]] # Remove first element (we want date_to).
    
    velocities_df_list[[gvt_id]]$calculation_date_from[insert_ids] <- rep(location_valid_dates_from, times = vel_dt)
    velocities_df_list[[gvt_id]]$calculation_date_to[insert_ids] <- rep(location_valid_dates_to, times = vel_dt)
    
    # Quirk for the calculation_date_to of the last day.
    # We need this because we have defined the calculation_date_to
    # as the date_from of the next period (for each period),
    # and there is no next period after the last one.
    # The last calculation period necessarily ends at the date_to of that day.
    velocities_df_list[[gvt_id]]$calculation_date_to[max(insert_ids)] <- velocities_df_list[[gvt_id]]$date_to[max(insert_ids)]
    
    # Find which velocities are "interpolated" (i.e. measured over 2 days or more)
    # and which are "missing" (i.e. leading/trailing NAs).
    vel_interpolated_ids <- which((velocities_df_list[[gvt_id]]$calculation_date_from != velocities_df_list[[gvt_id]]$date_from) | (velocities_df_list[[gvt_id]]$calculation_date_to != velocities_df_list[[gvt_id]]$date_to))
    vel_missing_ids      <- which(is.na(velocities_df_list[[gvt_id]]$calculation_date_from))
    velocities_df_list[[gvt_id]]$type[vel_interpolated_ids]   <- "interpolated"
    velocities_df_list[[gvt_id]]$type[vel_missing_ids]        <- "missing"
    velocities_df_list[[gvt_id]]$valid_logi[vel_missing_ids]  <- FALSE
    
  }
  
  
  return(list(velocities_df_list = velocities_df_list,
              vel_dt_list = vel_dt_list))
  
}
