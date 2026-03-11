# This function calculates the along and across-track velocities from the X and Y ones.
# It is called twice - first to calculate the raw velocities, then to calculate the
# tilt-corrected velocities.
# suffix is either "" or "_tiltcorr", it is used to select the appropriate vx and vy.
# Return value: a data.frame with the same number of rows as the input vel_cur_df and
#               four columns: ex_along, ey_along, vel_along, and vel_across.
#               ex_along is the UTM X component of the along-track unit vector.
func_compute_alongacross <- function(vel_cur_df,
                                     suffix = "") {
  
  if (!(suffix %in% c("", "_tiltcorr"))) {
    stop("Problem with suffix in along/across calculation!")
  }
  
  # This we will return after filling.
  out_df <- data.frame(ex_ref_along = rep(NA_real_, nrow(vel_cur_df)),
                       ey_ref_along = NA_real_,
                       vxy_along = NA_real_,
                       vxy_across = NA_real_)
  
  # Select proper column (tilt-corrected or not).
  vx_str <- paste0("vx", suffix)
  vy_str <- paste0("vy", suffix)
  
  # Reference direction for along-track is computed as 31-day mean.
  # At the start and the end we just extrapolate.
  # We don't consider the tilt correction in this calculation, because we
  # want to avoid edge effects at the start of the tilt-corrected period.
  # This also keeps consistency with the non-tilt-corrected version.
  vx_ref_along <- rollapply(vel_cur_df$vx,
                            width = 31,
                            FUN = "mean",
                            na.rm = TRUE,
                            fill = NA_real_,
                            align = "center")
  vy_ref_along <- rollapply(vel_cur_df$vy,
                            width = 31,
                            FUN = "mean",
                            na.rm = TRUE,
                            fill = NA_real_,
                            align = "center")
  # Extend first and last valid values to start and end.
  vx_ref_along <- na.locf(
    na.locf(vx_ref_along, na.rm = FALSE),
    fromLast = TRUE)
  vy_ref_along <- na.locf(
    na.locf(vy_ref_along, na.rm = FALSE),
    fromLast = TRUE)
  
  vxy_ref_along <- sqrt(vx_ref_along^2 + vy_ref_along^2)
  
  # Convert to unit vector.
  ex_ref_along <- vx_ref_along / vxy_ref_along
  ey_ref_along <- vy_ref_along / vxy_ref_along
  
  
  out_df$ex_ref_along <- ex_ref_along
  out_df$ey_ref_along <- ey_ref_along
  
  # Compute along-track velocity using dot product.
  # NOTE: this would be negative in the unlikely case
  # that actual daily velocity went backwards w.r.t. along-flow direction.
  along_vx <- (vel_cur_df[[vx_str]] * ex_ref_along)
  along_vy <- (vel_cur_df[[vy_str]] * ey_ref_along)
  out_df$vxy_along <- along_vx + along_vy # NOTE: no sqrt() here, it is just the sum within the dot product calculation, which we have spread over the two lines above.
  
  
  # Across-track vector is positive to the left of the along-track direction.
  ex_ref_across <- -ey_ref_along
  ey_ref_across <- ex_ref_along
  
  # Dot product to compute the across-track speed.
  out_df$vxy_across <- (vel_cur_df[[vx_str]] * ex_ref_across) + (vel_cur_df[[vy_str]] * ey_ref_across)
    
  
  return(out_df)
  
  
} 
