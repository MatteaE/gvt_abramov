# This function computes mean monthly velocities from the daily ones.
# We compute these as the mean of the valid daily velocities (i.e. excluding velocity outliers),
# instead of using just the position on the first day of each month.
# For months with all valid values the result is the same;
# for months which include velocity outliers, our method is more robust
# (since using the position on the first day of each month would include
# displacement contributions from days of velocity outliers, which we consider
# as breaks in our position series).
func_compute_monthly_velocities <- function(velocities_df_list,
                                            param) {
  
  
  velocities_monthly_df_list  <- list()
  velocities_monthly_df_empty <- data.frame(date_from = seq.Date(from = as.Date(format(param$date_start, "%Y/%m/01")),
                                                                 to = as.Date(format(param$date_end, "%Y/%m/01")),
                                                                 by = "1 month"))
  velocities_monthly_df_empty$date_to   <- seq.Date(from = velocities_monthly_df_empty$date_from[2],
                                                   by = "1 month",
                                                   length.out = nrow(velocities_monthly_df_empty))
  velocities_monthly_df_empty$date_ref  <- as.Date(rowMeans(cbind(velocities_monthly_df_empty$date_from, velocities_monthly_df_empty$date_to)))
  velocities_monthly_df_empty$year      <- as.integer(format(velocities_monthly_df_empty$date_from, "%Y"))
  velocities_monthly_df_empty$month     <- as.integer(format(velocities_monthly_df_empty$date_from, "%m"))
  velocities_monthly_df_empty$vxy       <- NA_real_
  velocities_monthly_df_empty$vz        <- NA_real_
  velocities_monthly_df_empty$vxy_along <- NA_real_
  
  # Loop on the GVT units to compute monthly velocities.
  for (gvt_id in 1:param$gvt_n) {
    
    velocities_monthly_df_list[[gvt_id]] <- velocities_monthly_df_empty
    
    for (month_id in 1:nrow(velocities_monthly_df_empty)) {
      ids_days_cur <- which((format(velocities_df_list[[gvt_id]]$date_from, "%Y-%m") == sprintf("%d-%02d", velocities_monthly_df_empty$year[month_id], velocities_monthly_df_empty$month[month_id])) &
                              velocities_df_list[[gvt_id]]$valid_logi == TRUE)
      velocities_monthly_df_list[[gvt_id]]$vxy[month_id] <- mean(velocities_df_list[[gvt_id]]$vxy[ids_days_cur], na.rm = T)
      velocities_monthly_df_list[[gvt_id]]$vz[month_id]  <- mean(velocities_df_list[[gvt_id]]$vz[ids_days_cur], na.rm = T)
      velocities_monthly_df_list[[gvt_id]]$vxy_along[month_id] <- mean(velocities_df_list[[gvt_id]]$vxy_along_final[ids_days_cur], na.rm = T)
    }
    
  }
  
  return(velocities_monthly_df_list)
  
}
