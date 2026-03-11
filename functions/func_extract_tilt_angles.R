# This function extracts a daily time series of angles from the raw data of the Abramov GVTs tilt sensors.
# These angles are simply the ones measured by the sensors, i.e., still in the reference frame
# of the inclinometers.

func_extract_tilt_angles <- function(param) {
  
  names_df <- c("id_raw", "time_raw", "temp_raw", "X_raw", "Y_raw", "batt_raw")
  
  subdir1_p <- list.files(param$tilt_data_p)
  dates_seq <- seq.Date(param$tilt_date_start, param$tilt_date_end, "1 day")
  days_n    <- length(dates_seq)
  
  
  tilt_angles_daily_l <- list()
  for (gvt_id in 1:param$gvt_n) {
    
    
    raw_p  <- list.files(file.path(param$tilt_data_p, subdir1_p[gvt_id], "raw"), pattern = "\\.csv$")
    raw_df <- read.csv(file.path(param$tilt_data_p, subdir1_p[gvt_id], "raw", raw_p),
                       skip = 9)
    names(raw_df) <- names_df
    raw_df$id_int <- as.integer(raw_df$id_raw)
    
    v2_df <- raw_df[which(!is.na(raw_df$id_int)),]
    
    # Check that all measurements are there (possibly they are NA).
    stopifnot(all(v2_df$id_int == 1:nrow(v2_df)))
    
    
    # Get proper date/time objects.
    v2_df$ts_utc <- as.POSIXct(v2_df$time_raw,
                               format = "%d.%m.%Y %H:%M:%S",
                               tz = "UTC")
    
    v2_df$date_utc <- as.Date(v2_df$time_raw,
                              format = "%d.%m.%Y %H:%M:%S",
                              tz = "UTC")
    
    
    # Convert to numeric
    v2_df$X_deg     <- as.numeric(v2_df$X_raw)
    v2_df$Y_deg     <- as.numeric(v2_df$Y_raw)
    v2_df$temp_degc <- as.numeric(v2_df$temp_raw)
    v2_df$batt_v    <- v2_df$batt_raw
    
    
    
    # Select columns of interest
    v3_df <- v2_df[,c(7,9,8,10,11,12,13)]
    
    # Prepare output data.frame.
    # We record the mean/min/max of the reported X and Y angle values over the given period.
    out_df <- data.frame(date  = dates_seq,
                         X_mean_deg = NA_real_,
                         X_min_deg  = NA_real_,
                         X_max_deg = NA_real_,
                         Y_mean_deg = NA_real_,
                         Y_min_deg = NA_real_,
                         Y_max_deg = NA_real_)
    
    # Populate output data.frame, by selecting the proper timesteps
    for (day_id in 1:days_n) {
      
      start_ts <- as.POSIXct(paste0(dates_seq[day_id], " ", param$tilt_time_start_utc),
                             tz = "UTC")
      end_ts   <- as.POSIXct(paste0(dates_seq[day_id], " ", param$tilt_time_end_utc),
                             tz = "UTC")
      ids_cur <- which((v3_df$ts_utc >= start_ts) & (v3_df$ts_utc <= end_ts))
      
      if (length(ids_cur) > 0) {
        out_df$X_mean_deg[day_id] <- mean(v3_df$X_deg[ids_cur], na.rm = T)
        out_df$X_min_deg[day_id]  <- min(v3_df$X_deg[ids_cur], na.rm = T)
        out_df$X_max_deg[day_id]  <- max(v3_df$X_deg[ids_cur], na.rm = T)
        out_df$Y_mean_deg[day_id] <- min(v3_df$Y_deg[ids_cur], na.rm = T)
        out_df$Y_min_deg[day_id]  <- mean(v3_df$Y_deg[ids_cur], na.rm = T)
        out_df$Y_max_deg[day_id]  <- max(v3_df$Y_deg[ids_cur], na.rm = T)
      }
      
    }
    
    
    tilt_angles_daily_l[[gvt_id]] <- out_df
    
  } 
  
  
  return(tilt_angles_daily_l)
  
}
