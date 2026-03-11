# This function marks velocity outliers.
# Types:
# - manually marked (manual interventions on tripod)
# - threshold on maximum across to along-track velocity ratio
func_process_velocity_outliers <- function(velocities_df_list,
                                           param) {
  
  
  for (gvt_id in 1:param$gvt_n) {
    
    # . Detect and mark velocity outliers (valid_logi = FALSE) ------------------------------------
    
    # . . Outliers marked manually ----------------------------------------------------------------
    # They are due to GVT straightening/relocation/obvious jumps.
    # We remove them immediately since they are the largest ones (relocations)
    # and they would pollute the along/across calculations of the next filter.
    # We consider these outliers as breaks in the series, thus we don't
    # try to interpolate them later.
    ids_velocities_outliers_manual <- match(x = param$outliers_manual_dates_list[[gvt_id]],
                                            table = velocities_df_list[[gvt_id]]$date_to)
    
    velocities_df_list[[gvt_id]]$type[ids_velocities_outliers_manual] <- "outlier_manual"
    velocities_df_list[[gvt_id]] <- func_set_to_na(velocities_df_list[[gvt_id]],
                                                   c("vx", "vy", "vz", "vz_corr1", "vz_corr2",
                                                     "vx_tiltcorr", "vy_tiltcorr", "vz_tiltcorr"),
                                                   ids_velocities_outliers_manual)
    
    
    # . . Outliers from across to along velocity ratio --------------------------------------------
    # Compute along and across velocities from the tilt-corrected ones (when available).
    # We make a temporary scratch data.frame df_vel, with tilt correction starting on date_to = 2024/07/23
    df_vel                  <- velocities_df_list[[gvt_id]][c("vx", "vy", "vz",
                                                              "vx_tiltcorr", "vy_tiltcorr", "vz_tiltcorr")]
    ids_tiltcorr            <- which(!is.na(df_vel$vx_tiltcorr))
    df_vel$vx[ids_tiltcorr] <- df_vel$vx_tiltcorr[ids_tiltcorr]
    df_vel$vy[ids_tiltcorr] <- df_vel$vy_tiltcorr[ids_tiltcorr]
    df_vel$vz[ids_tiltcorr] <- df_vel$vz_tiltcorr[ids_tiltcorr]
    df_alongacross          <- func_compute_alongacross(df_vel, suffix = "")
    acrossalong_ratio       <- df_alongacross$vxy_across / df_alongacross$vxy_along
    
    # acrossalong_ratio_thresh <- 3*IQR(acrossalong_ratio, na.rm = T)
    acrossalong_ratio_thresh1 <- quantile(acrossalong_ratio, 0.25, na.rm = T) - 3*IQR(acrossalong_ratio, na.rm = T)
    acrossalong_ratio_thresh2 <- quantile(acrossalong_ratio, 0.75, na.rm = T) + 3*IQR(acrossalong_ratio, na.rm = T)
    velocities_outliers_acrossalong_logi <- ((acrossalong_ratio < acrossalong_ratio_thresh1) | (acrossalong_ratio > acrossalong_ratio_thresh2))
    
    # Try to recover some across/along outliers via aggregation:
    # if the tripod "comes back" the day(s) after an outlier across-track deviation,
    # via another outlier across-track deviation, we can check whether these
    # compensate each other. We only aggregate the case in which all the contiguous
    # outliers compensate to make something which is not an outlier of the
    # across/along track ratio on any of the days anymore.
    # This does not have a huge impact but nicely fixes a few spikes, we keep it.
    # We also apply it to the vz calculation (we aggregate vz of those outliers too if
    # it is successful).
    if (param$aggregate_to_recover_outliers_logi) {
      outl_rle <- rle(velocities_outliers_acrossalong_logi)
      rle_t_ids <- which((outl_rle$values == TRUE) & (outl_rle$lengths > 1))
      if (length(rle_t_ids) > 0) {
        rle_t_start_ids <- c(1,1+cumsum(outl_rle$lengths))[-(length(outl_rle$lengths)+1)][rle_t_ids]
        rle_t_end_ids   <- rle_t_start_ids + outl_rle$lengths[rle_t_ids] - 1
        for (i in 1:length(rle_t_ids)) {
          after_tiltcorr_logi <- rle_t_start_ids[i] > 727 # Are we before or after the tilt correction? Important to put the aggregated data in the right column.
          vx_cur <- df_vel$vx[rle_t_start_ids[i]:rle_t_end_ids[i]]
          vy_cur <- df_vel$vy[rle_t_start_ids[i]:rle_t_end_ids[i]]
          vz_cur <- df_vel$vz[rle_t_start_ids[i]:rle_t_end_ids[i]]
          vx_aggr <- mean(vx_cur)
          vy_aggr <- mean(vy_cur)
          vz_aggr <- mean(vz_cur)
          df_vel_tmp <- df_vel
          # vx and vy are already tilt-corrected if needed, see definition of df_vel above.
          df_vel_tmp$vx[rle_t_start_ids[i]:rle_t_end_ids[i]] <- vx_aggr
          df_vel_tmp$vy[rle_t_start_ids[i]:rle_t_end_ids[i]] <- vy_aggr
          df_alongacross_tmp <- func_compute_alongacross(df_vel_tmp, suffix = "")
          acrossalong_ratio_tmp  <- df_alongacross_tmp$vxy_across / df_alongacross_tmp$vxy_along
          if (all((acrossalong_ratio_tmp[rle_t_start_ids[i]:rle_t_end_ids[i]] > acrossalong_ratio_thresh1) & 
                  (acrossalong_ratio_tmp[rle_t_start_ids[i]:rle_t_end_ids[i]] < acrossalong_ratio_thresh2))) {
            # We have managed to recover the outliers by aggregation! So we remove them from the list of outliers.
            cat("GVT", gvt_id, "-- recovered", length(rle_t_start_ids[i]:rle_t_end_ids[i]), "consecutive across/along outliers by aggregation. First date_to:", format(velocities_df_list[[gvt_id]]$date_to[rle_t_start_ids[i]], "%Y-%m-%d --"), "new ratio:", round(mean(acrossalong_ratio_tmp[rle_t_start_ids[i]:rle_t_end_ids[i]]), 3), "\n")
            velocities_df_list[[gvt_id]]$type[rle_t_start_ids[i]:rle_t_end_ids[i]] <- "interpolated"
            velocities_outliers_acrossalong_logi[rle_t_start_ids[i]:rle_t_end_ids[i]] <- FALSE
            if (after_tiltcorr_logi) {
              velocities_df_list[[gvt_id]]$vx_tiltcorr[rle_t_start_ids[i]:rle_t_end_ids[i]] <- vx_aggr
              velocities_df_list[[gvt_id]]$vy_tiltcorr[rle_t_start_ids[i]:rle_t_end_ids[i]] <- vy_aggr
              velocities_df_list[[gvt_id]]$vz_tiltcorr[rle_t_start_ids[i]:rle_t_end_ids[i]] <- vz_aggr
            } else {
              velocities_df_list[[gvt_id]]$vx[rle_t_start_ids[i]:rle_t_end_ids[i]] <- vx_aggr
              velocities_df_list[[gvt_id]]$vy[rle_t_start_ids[i]:rle_t_end_ids[i]] <- vy_aggr
              velocities_df_list[[gvt_id]]$vz[rle_t_start_ids[i]:rle_t_end_ids[i]] <- vz_aggr
            }
          }
        }
      }
    }
    
    
    ids_velocities_outliers_acrossalong <- which(velocities_outliers_acrossalong_logi)
    
    
    # . . Gather all outliers of current unit -----------------------------------------------------
    ids_velocities_outliers_all <- sort(unique(c(
      ids_velocities_outliers_manual,
      ids_velocities_outliers_acrossalong
    )))
    
    velocities_df_list[[gvt_id]]$type[ids_velocities_outliers_acrossalong] <- "across/along_outliers"
    velocities_df_list[[gvt_id]]$valid_logi[ids_velocities_outliers_all] <- FALSE
    
    
    
  } # End of loop on gvt_id
  
  
  return(velocities_df_list)
  
} 
