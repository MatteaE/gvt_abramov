# This function post-processes the raw daily velocities.
# Specifically:
# - perform tilt correction of 2024/8 - 2025/8 on GVT 1, 3, 4 (new columns _tiltcorr, with NA for uncorrected data and for GVT 2)
# - compute derived tilt-corrected velocities (e.g. along/across track)

func_postprocess_daily_velocities <- function(loc_df_list,
                                              df_id_firstlast_meas,
                                              velocities_df_list,
                                              vel_dt_list,
                                              param) {
  
  
  
  # . Tilt correction -----------------------------------------------------------------------------
  # . . Extract measured (2024/8 - 2025/8) tilt angles --------------------------------------------
  # All GVT units (loop is in the function)
  tilt_angles_daily_l <- func_extract_tilt_angles(param)
  
  # . . Compute tilt-corrected vx, vy and vz  -----------------------------------------------------
  # All GVT units (loop is in the function)
  velocities_df_list  <- func_apply_tiltcorr(tilt_angles_daily_l,
                                             velocities_df_list,
                                             param)
  
  
  
  # . Velocity outliers ---------------------------------------------------------------------------
  # We remove manually marked velocity outliers (breaks in the series: relocations) and
  # automatically detected velocity outliers (too big across to along ratio).
  velocities_df_list <- func_process_velocity_outliers(velocities_df_list,
                                                       param)
  
  
  # . Compute derived velocities ------------------------------------------------------------------
  velocities_df_list <- func_compute_derived_velocities(velocities_df_list,
                                                        param)
  
  
  # . . Compute final (combined) velocities -------------------------------------------------------
  # These are the not-tilt-corrected ones before date_to = 2024/07/23, and the tilt-corrected ones from that date_to on.
  velocities_df_list <- func_compute_final_velocities(velocities_df_list,
                                                      param)
  
  
  
  # . Uncertainties -------------------------------------------------------------------------------
  # . . Compute tilt-induced uncertainties --------------------------------------------------------
  # Here we calculate the uncertainty of velocity due to uncorrected tilt (first two years).
  # We split periods (snow-covered vs snow-free) and we calculate the [2.5, 97.5] % interval
  # of the tilt-induced deviations observed in the last year for each unit.
  # We do this for vxy_along, vxy_across, and vz.
  velocities_df_list <- func_compute_tilt_uncertainties(velocities_df_list,
                                                        param)
  
  
  # . . Compute migration-induced uncertainties ---------------------------------------------------
  velocities_df_list <- func_compute_migration_uncertainties(velocities_df_list,
                                                             param)
  
  
  
  # . . Compute GNSS-induced uncertainties --------------------------------------------------------
  # The method is quite fancy (Montecarlo-based) because the 3D GNSS position uncertainty
  # has correlations (it is a probability ellipsoid).
  
  # . . . Load velocity sigmas from RData file if asked to ----------------------------------------
  # Otherwise prepare empty structure for computing them.
  if (param$vel_sigma_rdata_logi) {
    
    # This RData file contains only the dxyz_sigmas
    # list with one data.frame for each unit,
    # reporting the daily lower and upper estimates
    # for dxy and dz (only for valid location data points!)
    # at the GVT units.
    # We use it to experiment with plots without the
    # (slow) recomputation of sigmas every time.
    load("dxyz_sigmas.RData")
    
  } else {
    
    dxyz_sigmas <- list()
  }
  
  # . . . Actual calculation of GNSS-induced uncertainties ----------------------------------------
  velocities_df_and_dxyz_list <- func_compute_gnss_uncertainties(loc_df_list,
                                                                 velocities_df_list,
                                                                 vel_dt_list,
                                                                 df_id_firstlast_meas,
                                                                 dxyz_sigmas,
                                                                 param)
  velocities_df_list <- velocities_df_and_dxyz_list$velocities_df_list
  dxyz_sigmas <- velocities_df_and_dxyz_list$dxyz_sigmas
  
  # . . . If we recomputed velocity sigmas, save them to new RData --------------------------------
  if (!param$vel_sigma_rdata_logi) {
    save(dxyz_sigmas, file = "dxyz_sigmas.RData")
  }
  
  
  # . . Combine tilt and GNSS uncertainties -------------------------------------------------------
  velocities_df_list <- func_combine_uncertainties(velocities_df_list,
                                                   param)
  
  return(velocities_df_list)
  
}
