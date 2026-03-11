# This function extends the remotely-sensed snow free days
# by a given duration, in order to make a "safe" selection
# of snow covered days (i.e., far from the TSL passing or early
# snowfall). This is useful to better define the periods of good tripod stability.
func_find_snow_good_ids <- function(velocities_df_list,
                                    param,
                                    gvt_id) {
  
  
  ids_snowcover_raw   <- which(velocities_df_list[[gvt_id]]$date_to %in% param$snow_cover_dates_list[[gvt_id]]$date)
  ids_nosnowcover_raw <- setdiff(1:nrow(velocities_df_list[[gvt_id]]), ids_snowcover_raw)
  ids_nosnowcover_proc <- unique(
    pmin(nrow(velocities_df_list[[gvt_id]]),
         pmax(1,
              as.numeric(sapply(ids_nosnowcover_raw, `+`, (-param$tilt_sigma_extend_snowfree_days_n:param$tilt_sigma_extend_snowfree_days_n))))))
  ids_snowcover_proc <- setdiff(1:nrow(velocities_df_list[[gvt_id]]), ids_nosnowcover_proc)
  
  return(ids_nosnowcover_proc)
  
}
