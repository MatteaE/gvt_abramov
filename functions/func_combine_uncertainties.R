# This function combines tilt and GNSS uncertainties.
func_combine_uncertainties <- function(velocities_df_list,
                                       param) {
  for (gvt_id in 1:param$gvt_n) {
    
    velocities_df_list[[gvt_id]]$vxy_along_error95_lower <- -sqrt(velocities_df_list[[gvt_id]]$vxy_along_migration_error95_lower^2 + velocities_df_list[[gvt_id]]$vxy_along_tilt_error95_lower^2 + velocities_df_list[[gvt_id]]$vxy_along_gnss_error95_lower^2)
    velocities_df_list[[gvt_id]]$vxy_along_error95_upper <- sqrt(velocities_df_list[[gvt_id]]$vxy_along_migration_error95_upper^2 + velocities_df_list[[gvt_id]]$vxy_along_tilt_error95_upper^2 + velocities_df_list[[gvt_id]]$vxy_along_gnss_error95_upper^2)
    velocities_df_list[[gvt_id]]$vxy_across_error95_lower <- -sqrt(velocities_df_list[[gvt_id]]$vxy_across_migration_error95_lower^2 + velocities_df_list[[gvt_id]]$vxy_across_tilt_error95_lower^2 + velocities_df_list[[gvt_id]]$vxy_across_gnss_error95_lower^2)
    velocities_df_list[[gvt_id]]$vxy_across_error95_upper <- sqrt(velocities_df_list[[gvt_id]]$vxy_across_migration_error95_upper^2 + velocities_df_list[[gvt_id]]$vxy_across_tilt_error95_upper^2 + velocities_df_list[[gvt_id]]$vxy_across_gnss_error95_upper^2)
    
    velocities_df_list[[gvt_id]]$vz_error95_lower <- -sqrt((velocities_df_list[[gvt_id]]$vz_migration_error95_lower)^2 + (velocities_df_list[[gvt_id]]$vz_tilt_error95_lower)^2 + (velocities_df_list[[gvt_id]]$vz_gnss_error95_lower)^2)
    velocities_df_list[[gvt_id]]$vz_error95_upper <- sqrt((velocities_df_list[[gvt_id]]$vz_migration_error95_upper)^2 + (velocities_df_list[[gvt_id]]$vz_tilt_error95_upper)^2 + (velocities_df_list[[gvt_id]]$vz_gnss_error95_upper)^2)
    
  } 
  
  return(velocities_df_list)
  
}
