# This function calls the data loading, velocity computation and plotting.
func_do_analysis <- function() {
  
  # Set parameters for the loading and processing.
  param <- func_set_params()
  
  
  
  #### Data loading ---------------------------------------------------------------------------------
  # Load meteo data, for some plots.
  dat_Tair_daily <- read.csv("meteo.csv",
                             colClasses = c("Date", "numeric"))
  dat_Tair_daily$timestamp <- as.POSIXct(dat_Tair_daily$timestamp, tz = "UTC")
  
  # Generate time series of dates.
  dates_blueprint <- seq.Date(param$date_start,
                              param$date_end,
                              "1 day")
  
  # Load DEM. We use it to correct for downhill motion of our sensors along the glacier.
  dem_ras         <- rast(param$dem_ras_p)
  
  
  # Load all GVT location data.
  loc_all_list         <- func_load_gvt_data(dates_blueprint,
                                             dem_ras,
                                             param)
  loc_df_list          <- loc_all_list$loc_df_list
  df_id_firstlast_meas <- loc_all_list$df_id_firstlast_meas
  
  
  
  #### Compute daily velocities -------------------------------------------------------------------
  # These are in m/day! Only at plotting time we convert them.
  velocities_and_dt_list <- func_compute_daily_velocities(loc_df_list,
                                                          df_id_firstlast_meas,
                                                          dates_blueprint,
                                                          param)
  velocities_df_list <- velocities_and_dt_list$velocities_df_list
  vel_dt_list <- velocities_and_dt_list$vel_dt_list
  
  
  
  #### Postprocess daily velocities ---------------------------------------------------------------
  velocities_df_list <- func_postprocess_daily_velocities(loc_df_list,
                                                          df_id_firstlast_meas,
                                                          velocities_df_list,
                                                          vel_dt_list,
                                                          param)
  
  
  
  #### Compute multi-day velocity means -----------------------------------------------------------
  velocities_df_list <- func_compute_multiday_velocities(velocities_df_list,
                                                         param)
  
  
  
  #### Compute mean monthly velocities ------------------------------------------------------------
  velocities_monthly_df_list <- func_compute_monthly_velocities(velocities_df_list,
                                                                param)

  
  #### Generate plots -------------------------------------------------------------------------------
  cat("Generating the plots...\n")
  for (gvt_id in 1:param$gvt_n) {
    
    outfile_p <- paste0("../static/plots_gvt", gvt_id, ".pdf")
    func_generate_plots_individual(gvt_id,
                                   loc_df_list,
                                   velocities_df_list,
                                   velocities_monthly_df_list,
                                   outfile_p,
                                   param,
                                   dat_Tair_daily)
    
    
  }
  
  
  
}
