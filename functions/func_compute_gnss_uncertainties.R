# This function computes the uncertainties derived by GNSS uncertainty.
# It uses location uncertainties, either MonteCarlo-computed right now,
# or loaded from RData.
func_compute_gnss_uncertainties <- function(loc_df_list,
                                            velocities_df_list,
                                            vel_dt_list,
                                            df_id_firstlast_meas,
                                            dxyz_sigmas,
                                            param) {
  
  
  # . . . Loop on GVTs to compute velocity uncertainties ------------------------------------------
  for (gvt_id in 1:param$gvt_n) {
    # Compute lower and upper confidence estimates of
    # displacements: 2.5 % and 97.5 % quantiles, all in m.
    # NOTE: these displacements (and their intervals) can be
    # big in case of long data gaps in the positions (unit #2!).
    # Then we convert them to velocity intervals, and they become small again.
    
    
    # Compute dxy (along/across) and dz confidence intervals for current GVT,
    # but only if we have not loaded them all from file.
    if (!param$vel_sigma_rdata_logi) {
      dxyz_sigmas[[gvt_id]] <- func_compute_dxyz_uncertainties_all(loc_df_list[[gvt_id]],
                                                                   velocities_df_list[[gvt_id]],
                                                                   param)
    }
    
    
    # We compute the intervals of vxy_along, vxy_across and vz
    # the same way we did for vx, vy and vz: with inverse.rle,
    # recycling the vel_dt.
    # We don't compute intervals for vx and vy as we don't use them.
    insert_ids      <- df_id_firstlast_meas$id_first_meas[gvt_id]:(df_id_firstlast_meas$id_last_meas[gvt_id]-1)
    vel_dt          <- vel_dt_list[[gvt_id]]
    vxy_along_lower <- vxy_along_upper <- vxy_across_lower <- vxy_across_upper <- vz_lower <- vz_upper <- rep(NA_real_, nrow(velocities_df_list[[gvt_id]]))
    
    vxy_along_lower[insert_ids] <- inverse.rle(list(lengths = vel_dt,
                                                    values  = dxyz_sigmas[[gvt_id]]$dxy_along_lower / vel_dt))
    vxy_along_upper[insert_ids] <- inverse.rle(list(lengths = vel_dt,
                                                    values  = dxyz_sigmas[[gvt_id]]$dxy_along_upper / vel_dt))
    
    vxy_across_lower[insert_ids] <- inverse.rle(list(lengths = vel_dt,
                                                     values  = dxyz_sigmas[[gvt_id]]$dxy_across_lower / vel_dt))
    vxy_across_upper[insert_ids] <- inverse.rle(list(lengths = vel_dt,
                                                     values  = dxyz_sigmas[[gvt_id]]$dxy_across_upper / vel_dt))
    
    vz_lower[insert_ids] <- inverse.rle(list(lengths = vel_dt,
                                             values  = dxyz_sigmas[[gvt_id]]$dz_lower / vel_dt))
    vz_upper[insert_ids] <- inverse.rle(list(lengths = vel_dt,
                                             values  = dxyz_sigmas[[gvt_id]]$dz_upper / vel_dt))
    
    
    
    # Remove confidence-interval values corresponding to velocity outliers (we don't want to have
    # a confidence interval if we don't have the value itself!)
    ids_velocities_outliers_all <- which(velocities_df_list[[gvt_id]]$valid_logi == FALSE)
    vxy_along_lower[ids_velocities_outliers_all]  <- NA_real_
    vxy_along_upper[ids_velocities_outliers_all]  <- NA_real_
    
    vxy_across_lower[ids_velocities_outliers_all] <- NA_real_
    vxy_across_upper[ids_velocities_outliers_all] <- NA_real_
    
    vz_lower[ids_velocities_outliers_all] <- NA_real_
    vz_upper[ids_velocities_outliers_all] <- NA_real_
    
    
    
    # Store 95 % deviations, the _lower one is always negative, the _upper one is always positive.
    # We can later sqrt-combine them with the tilt 95 % deviations.
    velocities_df_list[[gvt_id]]$vxy_along_gnss_error95_lower <- vxy_along_lower - velocities_df_list[[gvt_id]]$vxy_along
    velocities_df_list[[gvt_id]]$vxy_along_gnss_error95_upper <- vxy_along_upper - velocities_df_list[[gvt_id]]$vxy_along
    
    velocities_df_list[[gvt_id]]$vxy_across_gnss_error95_lower <- vxy_across_lower - velocities_df_list[[gvt_id]]$vxy_across
    velocities_df_list[[gvt_id]]$vxy_across_gnss_error95_upper <- vxy_across_upper - velocities_df_list[[gvt_id]]$vxy_across
    
    velocities_df_list[[gvt_id]]$vz_gnss_error95_lower <- vz_lower - velocities_df_list[[gvt_id]]$vz
    velocities_df_list[[gvt_id]]$vz_gnss_error95_upper <- vz_upper - velocities_df_list[[gvt_id]]$vz
    
  }
  
  return(list(velocities_df_list = velocities_df_list,
              dxyz_sigmas = dxyz_sigmas))
  
}
