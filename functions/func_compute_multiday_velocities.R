# This function calculates 11-day mean velocity
# (along-track, across-track, vz, vz_corr1, vz_corr2)
# and 5-day mean velocity (vxy, for ticoi comparison).
# Using tilt-corrected when possible.
func_compute_multiday_velocities <- function(velocities_df_list,
                                             param) {
  
  for (gvt_id in 1:param$gvt_n) {
    
    ## . Compute 11-day means of vxy_along(_final), vxy_across, vz, vz_corr1 and vz_corr2 -----------------
    # Explicitly make an outlier-free copy, in case we have kept outliers before for plotting.
    # We don't want outliers to contribute to these multi-day-means.
    ids_outliers <- which(velocities_df_list[[gvt_id]]$valid_logi == FALSE)
    vxy_along_valid <- velocities_df_list[[gvt_id]]$vxy_along_final
    vxy_along_valid[ids_outliers] <- NA_real_
    velocities_df_list[[gvt_id]]$vxy_along_final_11d  <- rollapply(vxy_along_valid,
                                                                   width = 11,
                                                                   FUN = "mean",
                                                                   na.rm = TRUE,
                                                                   fill = NA_real_,
                                                                   align = "center")
    
    vxy_across_valid <- velocities_df_list[[gvt_id]]$vxy_across_final
    vxy_across_valid[ids_outliers] <- NA_real_
    velocities_df_list[[gvt_id]]$vxy_across_final_11d <- rollapply(vxy_across_valid,
                                                                   width = 11,
                                                                   FUN = "mean",
                                                                   na.rm = TRUE,
                                                                   fill = NA_real_,
                                                                   align = "center")
    
    vz_valid <- velocities_df_list[[gvt_id]]$vz_final
    vz_valid[ids_outliers] <- NA_real_
    velocities_df_list[[gvt_id]]$vz_final_11d         <- rollapply(vz_valid,
                                                                   width = 11,
                                                                   FUN = "mean",
                                                                   na.rm = TRUE,
                                                                   fill = NA_real_,
                                                                   align = "center")
    
    vz_corr1_valid <- velocities_df_list[[gvt_id]]$vz_corr1_final
    vz_corr1_valid[ids_outliers] <- NA_real_
    velocities_df_list[[gvt_id]]$vz_corr1_final_11d   <- rollapply(vz_corr1_valid,
                                                                   width = 11,
                                                                   FUN = "mean",
                                                                   na.rm = TRUE,
                                                                   fill = NA_real_,
                                                                   align = "center")
    
    vz_corr2_valid <- velocities_df_list[[gvt_id]]$vz_corr2_final
    vz_corr2_valid[ids_outliers] <- NA_real_
    velocities_df_list[[gvt_id]]$vz_corr2_final_11d   <- rollapply(vz_corr2_valid,
                                                                   width = 11,
                                                                   FUN = "mean",
                                                                   na.rm = TRUE,
                                                                   fill = NA_real_,
                                                                   align = "center")
    
    
    # . Compute 5-day means of vxy_final ----------------------------------------------------------
    vxy_valid <- velocities_df_list[[gvt_id]]$vxy_final
    vxy_valid[ids_outliers] <- NA_real_
    velocities_df_list[[gvt_id]]$vxy_final_5d  <- rollapply(vxy_valid,
                                                            width = 5,
                                                            FUN = "mean",
                                                            na.rm = TRUE,
                                                            fill = NA_real_,
                                                            align = "center")
    
  }
  
  return(velocities_df_list)
  
}
