# This function calculates the 95 % confidence intervals of the deviations in vxy_along, vxy_across, and vz,
# induced by uncompensated tilt during the first two years.
# It does so by looking at the third year.
# NOTE: the calculated _lower and _upper values need to be summed to
# mean velocity in order to get the 95 % confidence interval for velocity.
func_compute_tilt_uncertainties <- function(velocities_df_list,
                                            param) {
  
  q_type <- 7 # R default
  
  # Here we store all error estimations calculated at this step.
  # One row per GVT, one column per estimate (vxy_along_lower_snowcover,
  # vxy_along_lower_nosnowcover, vxy_along_upper_snowcover, vxy_along_upper_nosnowcover,
  # vxy_across_lower (2x), vxy_across_upper (2x), vz_lower (2x), vz_upper(2x)).
  tilt_errors_m <- matrix(data = NA_real_, nrow = 4, ncol = 12)
  
  
  for (gvt_id in c(1,3,4)) {
    
    # Find safe days of snow cover.
    ids_nosnowcover_proc <- func_find_snow_good_ids(velocities_df_list, param, gvt_id)
    ids_snowcover_proc <- setdiff(1:nrow(velocities_df_list[[gvt_id]]), ids_nosnowcover_proc)
    
    
    # The velocities for which we have tilt data receive zero error from tilt since it is compensated.
    ids_tiltdata_valid <- which(!is.na(velocities_df_list[[gvt_id]]$vxy_along_tiltcorr))
    
    
    
    # Calculation for vxy_along -------------------------------------------------------------------
    velocities_df_list[[gvt_id]]$vxy_along_tilt_error95_lower                  <- NA_real_
    velocities_df_list[[gvt_id]]$vxy_along_tilt_error95_upper                  <- NA_real_
    
    tilt_errors_m[gvt_id, 1] <- as.numeric(quantile(velocities_df_list[[gvt_id]]$vxy_along_tiltcorr[ids_snowcover_proc] - velocities_df_list[[gvt_id]]$vxy_along[ids_snowcover_proc], 0.025, na.rm = T, type = q_type))
    velocities_df_list[[gvt_id]]$vxy_along_tilt_error95_lower[ids_snowcover_proc] <- tilt_errors_m[gvt_id, 1]
    
    tilt_errors_m[gvt_id, 2] <- as.numeric(quantile(velocities_df_list[[gvt_id]]$vxy_along_tiltcorr[ids_nosnowcover_proc] - velocities_df_list[[gvt_id]]$vxy_along[ids_nosnowcover_proc], 0.025, na.rm = T, type = q_type))
    velocities_df_list[[gvt_id]]$vxy_along_tilt_error95_lower[ids_nosnowcover_proc] <- tilt_errors_m[gvt_id, 2]
    
    tilt_errors_m[gvt_id, 3] <- as.numeric(quantile(velocities_df_list[[gvt_id]]$vxy_along_tiltcorr[ids_snowcover_proc] - velocities_df_list[[gvt_id]]$vxy_along[ids_snowcover_proc], 0.975, na.rm = T, type = q_type))
    velocities_df_list[[gvt_id]]$vxy_along_tilt_error95_upper[ids_snowcover_proc] <- tilt_errors_m[gvt_id, 3]
    
    tilt_errors_m[gvt_id, 4] <- as.numeric(quantile(velocities_df_list[[gvt_id]]$vxy_along_tiltcorr[ids_nosnowcover_proc] - velocities_df_list[[gvt_id]]$vxy_along[ids_nosnowcover_proc], 0.975, na.rm = T, type = q_type))
    velocities_df_list[[gvt_id]]$vxy_along_tilt_error95_upper[ids_nosnowcover_proc] <- tilt_errors_m[gvt_id, 4]
    
    
    
    # Calculation for vxy_across ------------------------------------------------------------------
    velocities_df_list[[gvt_id]]$vxy_across_tilt_error95_lower                  <- NA_real_
    velocities_df_list[[gvt_id]]$vxy_across_tilt_error95_upper                  <- NA_real_
    
    tilt_errors_m[gvt_id, 5] <- as.numeric(quantile(velocities_df_list[[gvt_id]]$vxy_across_tiltcorr[ids_snowcover_proc] - velocities_df_list[[gvt_id]]$vxy_across[ids_snowcover_proc], 0.025, na.rm = T, type = q_type))
    velocities_df_list[[gvt_id]]$vxy_across_tilt_error95_lower[ids_snowcover_proc] <- tilt_errors_m[gvt_id, 5]
    
    tilt_errors_m[gvt_id, 6] <- as.numeric(quantile(velocities_df_list[[gvt_id]]$vxy_across_tiltcorr[ids_nosnowcover_proc] - velocities_df_list[[gvt_id]]$vxy_across[ids_nosnowcover_proc], 0.025, na.rm = T, type = q_type))
    velocities_df_list[[gvt_id]]$vxy_across_tilt_error95_lower[ids_nosnowcover_proc] <- tilt_errors_m[gvt_id, 6]
    
    tilt_errors_m[gvt_id, 7] <- as.numeric(quantile(velocities_df_list[[gvt_id]]$vxy_across_tiltcorr[ids_snowcover_proc] - velocities_df_list[[gvt_id]]$vxy_across[ids_snowcover_proc], 0.975, na.rm = T, type = q_type))
    velocities_df_list[[gvt_id]]$vxy_across_tilt_error95_upper[ids_snowcover_proc] <- tilt_errors_m[gvt_id, 7]
    
    tilt_errors_m[gvt_id, 8] <- as.numeric(quantile(velocities_df_list[[gvt_id]]$vxy_across_tiltcorr[ids_nosnowcover_proc] - velocities_df_list[[gvt_id]]$vxy_across[ids_nosnowcover_proc], 0.975, na.rm = T, type = q_type))
    velocities_df_list[[gvt_id]]$vxy_across_tilt_error95_upper[ids_nosnowcover_proc] <- tilt_errors_m[gvt_id, 8]
    
    
    
    # Calculation for vz --------------------------------------------------------------------------
    velocities_df_list[[gvt_id]]$vz_tilt_error95_lower                  <- NA_real_
    velocities_df_list[[gvt_id]]$vz_tilt_error95_upper                  <- NA_real_
    
    tilt_errors_m[gvt_id, 9] <- as.numeric(quantile(velocities_df_list[[gvt_id]]$vz_tiltcorr[ids_snowcover_proc] - velocities_df_list[[gvt_id]]$vz[ids_snowcover_proc], 0.025, na.rm = T, type = q_type))
    velocities_df_list[[gvt_id]]$vz_tilt_error95_lower[ids_snowcover_proc] <- tilt_errors_m[gvt_id, 9]
    
    tilt_errors_m[gvt_id, 10] <- as.numeric(quantile(velocities_df_list[[gvt_id]]$vz_tiltcorr[ids_nosnowcover_proc] - velocities_df_list[[gvt_id]]$vz[ids_nosnowcover_proc], 0.025, na.rm = T, type = q_type))
    velocities_df_list[[gvt_id]]$vz_tilt_error95_lower[ids_nosnowcover_proc] <- tilt_errors_m[gvt_id, 10]
    
    tilt_errors_m[gvt_id, 11] <- as.numeric(quantile(velocities_df_list[[gvt_id]]$vz_tiltcorr[ids_snowcover_proc] - velocities_df_list[[gvt_id]]$vz[ids_snowcover_proc], 0.975, na.rm = T, type = q_type))
    velocities_df_list[[gvt_id]]$vz_tilt_error95_upper[ids_snowcover_proc] <- tilt_errors_m[gvt_id, 11]
    
    tilt_errors_m[gvt_id, 12] <- as.numeric(quantile(velocities_df_list[[gvt_id]]$vz_tiltcorr[ids_nosnowcover_proc] - velocities_df_list[[gvt_id]]$vz[ids_nosnowcover_proc], 0.975, na.rm = T, type = q_type))
    velocities_df_list[[gvt_id]]$vz_tilt_error95_upper[ids_nosnowcover_proc] <- tilt_errors_m[gvt_id, 12]
    
    
    # Set to 0 the errors for tilt-compensated days -----------------------------------------------
    velocities_df_list[[gvt_id]]$vxy_along_tilt_error95_lower[ids_tiltdata_valid] <- 0.0
    velocities_df_list[[gvt_id]]$vxy_along_tilt_error95_upper[ids_tiltdata_valid] <- 0.0
    velocities_df_list[[gvt_id]]$vxy_across_tilt_error95_lower[ids_tiltdata_valid] <- 0.0
    velocities_df_list[[gvt_id]]$vxy_across_tilt_error95_upper[ids_tiltdata_valid] <- 0.0
    velocities_df_list[[gvt_id]]$vz_tilt_error95_lower[ids_tiltdata_valid] <- 0.0
    velocities_df_list[[gvt_id]]$vz_tilt_error95_upper[ids_tiltdata_valid] <- 0.0
    
  }
  
  
  
  # Quirk for GVT 2, where tilt compensation never worked ---------------------------------------
  # We calculate the error for GVT 2 as the mean error at the other units,
  # specifically for each situation (along/across track, lower (2.5 %) and upper (97.5 %), snow cover and snow free).
  gvt_id <- 2
  velocities_df_list[[gvt_id]]$vxy_along_tilt_error95_lower  <- NA_real_
  velocities_df_list[[gvt_id]]$vxy_along_tilt_error95_upper  <- NA_real_
  velocities_df_list[[gvt_id]]$vxy_across_tilt_error95_lower <- NA_real_
  velocities_df_list[[gvt_id]]$vxy_across_tilt_error95_upper <- NA_real_
  velocities_df_list[[gvt_id]]$vz_tilt_error95_lower         <- NA_real_
  velocities_df_list[[gvt_id]]$vz_tilt_error95_upper         <- NA_real_
  
  
  ids_snowcover_raw   <- which(velocities_df_list[[gvt_id]]$date_to %in% param$snow_cover_dates_list[[gvt_id]]$date)
  ids_nosnowcover_raw <- setdiff(1:nrow(velocities_df_list[[gvt_id]]), ids_snowcover_raw)
  # Extend the snow-free dates by 7 days, to be well away from passing TSL.
  # This gives a better uncertainty estimation for snow-covered days (less uncertainty from tilt).
  ids_nosnowcover_proc <- pmin(nrow(velocities_df_list[[gvt_id]]), pmax(1, unique(as.numeric(sapply(ids_nosnowcover_raw, `+`, param$tilt_sigma_extend_snowfree_days_n)))))
  ids_snowcover_proc <- setdiff(1:nrow(velocities_df_list[[gvt_id]]), ids_nosnowcover_proc)
  
  velocities_df_list[[gvt_id]]$vxy_along_tilt_error95_lower[ids_snowcover_proc] <- mean(tilt_errors_m[,1], na.rm = T)
  velocities_df_list[[gvt_id]]$vxy_along_tilt_error95_lower[ids_nosnowcover_proc] <- mean(tilt_errors_m[,2], na.rm = T)
  
  velocities_df_list[[gvt_id]]$vxy_along_tilt_error95_upper[ids_snowcover_proc] <- mean(tilt_errors_m[,3], na.rm = T)
  velocities_df_list[[gvt_id]]$vxy_along_tilt_error95_upper[ids_nosnowcover_proc] <- mean(tilt_errors_m[,4], na.rm = T)
  
  velocities_df_list[[gvt_id]]$vxy_across_tilt_error95_lower[ids_snowcover_proc] <- mean(tilt_errors_m[,5], na.rm = T)
  velocities_df_list[[gvt_id]]$vxy_across_tilt_error95_lower[ids_nosnowcover_proc] <- mean(tilt_errors_m[,6], na.rm = T)
  
  velocities_df_list[[gvt_id]]$vxy_across_tilt_error95_upper[ids_snowcover_proc] <- mean(tilt_errors_m[,7], na.rm = T)
  velocities_df_list[[gvt_id]]$vxy_across_tilt_error95_upper[ids_nosnowcover_proc] <- mean(tilt_errors_m[,8], na.rm = T)
  
  velocities_df_list[[gvt_id]]$vz_tilt_error95_lower[ids_snowcover_proc] <- mean(tilt_errors_m[,9], na.rm = T)
  velocities_df_list[[gvt_id]]$vz_tilt_error95_lower[ids_nosnowcover_proc] <- mean(tilt_errors_m[,10], na.rm = T)
  
  velocities_df_list[[gvt_id]]$vz_tilt_error95_upper[ids_snowcover_proc] <- mean(tilt_errors_m[,11], na.rm = T)
  velocities_df_list[[gvt_id]]$vz_tilt_error95_upper[ids_nosnowcover_proc] <- mean(tilt_errors_m[,12], na.rm = T)
  
  
  return(velocities_df_list)
  
}
