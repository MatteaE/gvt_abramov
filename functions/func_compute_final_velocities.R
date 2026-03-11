# This function computes the "final" velocities
# by combining the not-tilt-corrected ones and the
# tilt-corrected ones.
func_compute_final_velocities <- function(velocities_df_list,
                                          param) {
  
  for (gvt_id in 1:param$gvt_n) {
    ids_tiltcorr1 <- which(velocities_df_list[[gvt_id]]$date_to == param$tilt_correction_start)
    ids_tiltcorr2 <- nrow(velocities_df_list[[gvt_id]])
    velocities_df_list[[gvt_id]]$vxy_final                                     <- velocities_df_list[[gvt_id]]$vxy
    velocities_df_list[[gvt_id]]$vxy_final[ids_tiltcorr1:ids_tiltcorr2]        <- velocities_df_list[[gvt_id]]$vxy_tiltcorr[ids_tiltcorr1:ids_tiltcorr2]
    velocities_df_list[[gvt_id]]$vxy_along_final                               <- velocities_df_list[[gvt_id]]$vxy_along
    velocities_df_list[[gvt_id]]$vxy_along_final[ids_tiltcorr1:ids_tiltcorr2]  <- velocities_df_list[[gvt_id]]$vxy_along_tiltcorr[ids_tiltcorr1:ids_tiltcorr2]
    velocities_df_list[[gvt_id]]$vxy_across_final                              <- velocities_df_list[[gvt_id]]$vxy_across
    velocities_df_list[[gvt_id]]$vxy_across_final[ids_tiltcorr1:ids_tiltcorr2] <- velocities_df_list[[gvt_id]]$vxy_across_tiltcorr[ids_tiltcorr1:ids_tiltcorr2]
    velocities_df_list[[gvt_id]]$vz_final                                      <- velocities_df_list[[gvt_id]]$vz
    velocities_df_list[[gvt_id]]$vz_final[ids_tiltcorr1:ids_tiltcorr2]         <- velocities_df_list[[gvt_id]]$vz_tiltcorr[ids_tiltcorr1:ids_tiltcorr2]
    velocities_df_list[[gvt_id]]$vz_corr1_final                                <- velocities_df_list[[gvt_id]]$vz_corr1
    velocities_df_list[[gvt_id]]$vz_corr1_final[ids_tiltcorr1:ids_tiltcorr2]   <- velocities_df_list[[gvt_id]]$vz_corr1_tiltcorr[ids_tiltcorr1:ids_tiltcorr2]
    velocities_df_list[[gvt_id]]$vz_corr2_final                                <- velocities_df_list[[gvt_id]]$vz_corr2
    velocities_df_list[[gvt_id]]$vz_corr2_final[ids_tiltcorr1:ids_tiltcorr2]   <- velocities_df_list[[gvt_id]]$vz_corr2_tiltcorr[ids_tiltcorr1:ids_tiltcorr2]
  }
  
  
  return(velocities_df_list)
  
}
