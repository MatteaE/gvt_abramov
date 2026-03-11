# This function computes uncertainty from potential migration of the GNSS stations.
# We use a value of 2.5 cm d-1, only to along_lower and only to snow-free periods, as found by Wells2004 (https://doi.org/10.1017/jog.2024.54).
func_compute_migration_uncertainties <- function(velocities_df_list,
                                                 param) {
  
  # Here we store all error estimations calculated at this step.
  # One row per GVT, one column per estimate (vxy_along_lower_snowcover,
  # vxy_along_lower_nosnowcover, vxy_along_upper_snowcover, vxy_along_upper_nosnowcover,
  # vxy_across_lower (2x), vxy_across_upper (2x), vz_lower (2x), vz_upper(2x)).
  migration_errors_m <- matrix(data = NA_real_, nrow = 4, ncol = 12)
  
  
  for (gvt_id in 1:param$gvt_n) {
    
    # Find safe days of snow cover.
    ids_nosnowcover_proc <- func_find_snow_good_ids(velocities_df_list, param, gvt_id)
    ids_snowcover_proc <- setdiff(1:nrow(velocities_df_list[[gvt_id]]), ids_nosnowcover_proc)
    
    
    # Calculation for vxy_along -------------------------------------------------------------------
    velocities_df_list[[gvt_id]]$vxy_along_migration_error95_lower                  <- NA_real_
    velocities_df_list[[gvt_id]]$vxy_along_migration_error95_upper                  <- NA_real_
    
    migration_errors_m[gvt_id, 1] <- 0.0
    velocities_df_list[[gvt_id]]$vxy_along_migration_error95_lower[ids_snowcover_proc] <- migration_errors_m[gvt_id, 1]
    
    migration_errors_m[gvt_id, 2] <- -0.025 # Maybe the tripod was 2.5 cm/d slower, if it slid during the day.
    velocities_df_list[[gvt_id]]$vxy_along_migration_error95_lower[ids_nosnowcover_proc] <- migration_errors_m[gvt_id, 2]
    
    migration_errors_m[gvt_id, 3] <- 0.0
    velocities_df_list[[gvt_id]]$vxy_along_migration_error95_upper[ids_snowcover_proc] <- migration_errors_m[gvt_id, 3]
    
    migration_errors_m[gvt_id, 4] <- 0.0 # No upper uncertainty contribution since migration is only forward (downstream).
    velocities_df_list[[gvt_id]]$vxy_along_migration_error95_upper[ids_nosnowcover_proc] <- migration_errors_m[gvt_id, 4]
    
    
    
    # Calculation for vxy_across ------------------------------------------------------------------
    velocities_df_list[[gvt_id]]$vxy_across_migration_error95_lower                  <- NA_real_
    velocities_df_list[[gvt_id]]$vxy_across_migration_error95_upper                  <- NA_real_
    
    migration_errors_m[gvt_id, 5] <- 0.0
    velocities_df_list[[gvt_id]]$vxy_across_migration_error95_lower[ids_snowcover_proc] <- migration_errors_m[gvt_id, 5]
    
    migration_errors_m[gvt_id, 6] <- 0.0
    velocities_df_list[[gvt_id]]$vxy_across_migration_error95_lower[ids_nosnowcover_proc] <- migration_errors_m[gvt_id, 6]
    
    migration_errors_m[gvt_id, 7] <- 0.0
    velocities_df_list[[gvt_id]]$vxy_across_migration_error95_upper[ids_snowcover_proc] <- migration_errors_m[gvt_id, 7]
    
    migration_errors_m[gvt_id, 8] <- 0.0
    velocities_df_list[[gvt_id]]$vxy_across_migration_error95_upper[ids_nosnowcover_proc] <- migration_errors_m[gvt_id, 8]
    
    
    
    # Calculation for vz --------------------------------------------------------------------------
    velocities_df_list[[gvt_id]]$vz_migration_error95_lower                  <- NA_real_
    velocities_df_list[[gvt_id]]$vz_migration_error95_upper                  <- NA_real_
    
    migration_errors_m[gvt_id, 9] <- 0.0
    velocities_df_list[[gvt_id]]$vz_migration_error95_lower[ids_snowcover_proc] <- migration_errors_m[gvt_id, 9]
    
    migration_errors_m[gvt_id, 10] <- 0.0
    velocities_df_list[[gvt_id]]$vz_migration_error95_lower[ids_nosnowcover_proc] <- migration_errors_m[gvt_id, 10]
    
    migration_errors_m[gvt_id, 11] <- 0.0
    velocities_df_list[[gvt_id]]$vz_migration_error95_upper[ids_snowcover_proc] <- migration_errors_m[gvt_id, 11]
    
    migration_errors_m[gvt_id, 12] <- 0.003 # Maybe the tripod was 0.3 cm/d higher, if it slid forward (hence down on a 7° surface) during the day.
    velocities_df_list[[gvt_id]]$vz_migration_error95_upper[ids_nosnowcover_proc] <- migration_errors_m[gvt_id, 12]
    
  }
  
  return(velocities_df_list)
  
}
