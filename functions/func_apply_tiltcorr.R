# This function corrects the measured velocities based on changes of the mast tilt.
# It does not do anything on GVT 2, since it was toppled over or non-functional during
# the entire time of availability of tilt data.

func_apply_tiltcorr <- function(tilt_angles_daily_l,
                                velocities_df_list,
                                param) {
  
  
  conv <- pi / 180
  
  # GVT 2 has no tilt correction possible.
  # We later process its velocity data frame
  # to add the respective columns, filled with NA.
  for (gvt_id in c(1,3,4)) {
    
    yaw_cur_deg      <- param$tilt_yaws_deg[gvt_id]
    antenna_height_m <- param$tilt_antenna_heights[gvt_id]
    
    # Extract data frames of the current GVT.
    angle_cur_df <- tilt_angles_daily_l[[gvt_id]] # This df wìll be copied for each yaw attempt.
    vel_cur_df <- velocities_df_list[[gvt_id]]
    
    # Extract velocities for which we have tilt data.
    vel_id1 <- which(vel_cur_df$date_to == angle_cur_df$date[1])
    vel_id2 <- which(vel_cur_df$date_to == angle_cur_df$date[nrow(angle_cur_df)])
    vel_cur_df <- vel_cur_df[vel_id1:vel_id2,] # This data.frame has the same number of rows as the tilt one.
    
    # Convert degrees to radians.
    angle_cur_df$X_mean_rad <- angle_cur_df$X_mean_deg * conv
    angle_cur_df$Y_mean_rad <- angle_cur_df$Y_mean_deg * conv
    yaw_cur_rad <- yaw_cur_deg * conv
    
    # In this df we calculate the yaw-dependent offsets.
    offset_cur_df <- angle_cur_df
    
    # Calculate XY distance components of mast head from vertical mast, accounting for the tripod yaw.
    # This assumes a constant tripod yaw over the period.
    # NOTE: the minus sign for the y correction is empirical but confirmed at all units
    #       (otherwise, the correction is backward on the across-track velocities).
    offset_cur_df$x_m <- antenna_height_m * (sin(offset_cur_df$Y_mean_rad) * cos(yaw_cur_rad) + sin(offset_cur_df$X_mean_rad) * sin(yaw_cur_rad))
    offset_cur_df$y_m <- -antenna_height_m * (sin(offset_cur_df$Y_mean_rad) * sin(yaw_cur_rad) - sin(offset_cur_df$X_mean_rad) * cos(yaw_cur_rad))
    
    # Calculate difference in height between our mast and a vertical one. This is independent of tripod yaw.
    # It is a negative number (our antenna is lower than vertical).
    offset_cur_df$z_m <- antenna_height_m * (cos(atan(sqrt((tan(offset_cur_df$X_mean_rad)^2) + (tan(offset_cur_df$Y_mean_rad)^2)))) - 1)
    
    # Calculate change in distance components from previous day.
    offset_cur_df$dx_m <- c(0.0, diff(offset_cur_df$x_m))
    offset_cur_df$dy_m <- c(0.0, diff(offset_cur_df$y_m))
    
    # Calculate change in vertical displacement of the antenna head from the previous day's orientation to the present day's.
    # This is the maximum error in the vertical velocities.
    offset_cur_df$dz_m <- c(0.0, diff(offset_cur_df$z_m))
    
    
    # Apply tilt correction, assuming (for XY velocity) a fixed tripod yaw.
    # Yaw doesn't affect vertical velocity.
    vel_cur_df$vx_tiltcorr <- vel_cur_df$vx - offset_cur_df$dx_m
    vel_cur_df$vy_tiltcorr <- vel_cur_df$vy - offset_cur_df$dy_m
    vel_cur_df$vz_tiltcorr <- vel_cur_df$vz - offset_cur_df$dz_m
    
    
    # Put tilt-corrected data in the main (three-year) data.frame.
    vel_out_df <- velocities_df_list[[gvt_id]]
    vel_out_df$vx_tiltcorr <- NA_real_
    vel_out_df$vy_tiltcorr <- NA_real_
    vel_out_df$vz_tiltcorr <- NA_real_
    
    vel_out_df$vx_tiltcorr[vel_id1:vel_id2] <- vel_cur_df$vx_tiltcorr
    vel_out_df$vy_tiltcorr[vel_id1:vel_id2] <- vel_cur_df$vy_tiltcorr
    vel_out_df$vz_tiltcorr[vel_id1:vel_id2] <- vel_cur_df$vz_tiltcorr
    
    velocities_df_list[[gvt_id]] <- vel_out_df
    
  }
  
  
  
  # Quirk for GVT 2, to have the same number of columns for all GVT units.
  velocities_df_list[[2]]$vx_tiltcorr  <- NA_real_
  velocities_df_list[[2]]$vy_tiltcorr  <- NA_real_
  velocities_df_list[[2]]$vz_tiltcorr  <- NA_real_
  
  
  return(velocities_df_list)
  
}
