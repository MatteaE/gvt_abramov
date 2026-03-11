# This function computes the derived velocities
# e.g. along-track, across-track, vxy, and so on.
func_compute_derived_velocities <- function(velocities_df_list,
                                            param) {
  
  for (gvt_id in 1:param$gvt_n) {
    
    # . . Without tilt correction -------------------------------------------------------------------
    velocities_df_list[[gvt_id]]$vxy <- sqrt(velocities_df_list[[gvt_id]]$vx^2 + velocities_df_list[[gvt_id]]$vy^2)
    vxy_alongacross_df <- func_compute_alongacross(velocities_df_list[[gvt_id]],
                                                   suffix = "")
    velocities_df_list[[gvt_id]]$vxy_along      <- vxy_alongacross_df$vxy_along
    velocities_df_list[[gvt_id]]$vxy_across     <- vxy_alongacross_df$vxy_across
    # The two unit vectors below are used in the estimation of GNSS-derived along-track sigma.
    velocities_df_list[[gvt_id]]$ex_ref_along   <- vxy_alongacross_df$ex_ref_along
    velocities_df_list[[gvt_id]]$ey_ref_along   <- vxy_alongacross_df$ey_ref_along
    
    
    # . . With tilt correction ----------------------------------------------------------------------
    velocities_df_list[[gvt_id]]$vxy_tiltcorr <- sqrt(velocities_df_list[[gvt_id]]$vx_tiltcorr^2 + velocities_df_list[[gvt_id]]$vy_tiltcorr^2)
    vxy_alongacross_df <- func_compute_alongacross(velocities_df_list[[gvt_id]],
                                                   suffix = "_tiltcorr")
    velocities_df_list[[gvt_id]]$vxy_along_tiltcorr  <- vxy_alongacross_df$vxy_along
    velocities_df_list[[gvt_id]]$vxy_across_tiltcorr <- vxy_alongacross_df$vxy_across
    velocities_df_list[[gvt_id]]$vz_corr1_tiltcorr   <- velocities_df_list[[gvt_id]]$vz_corr1 + velocities_df_list[[gvt_id]]$vz_tiltcorr - velocities_df_list[[gvt_id]]$vz
    velocities_df_list[[gvt_id]]$vz_corr2_tiltcorr   <- velocities_df_list[[gvt_id]]$vz_corr2 + velocities_df_list[[gvt_id]]$vz_tiltcorr - velocities_df_list[[gvt_id]]$vz
  }
  
  
  return(velocities_df_list)
}
