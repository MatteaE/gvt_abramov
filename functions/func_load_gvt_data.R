# This function loads all the location data
# and returns the loc_df_list data structure
# (list with one data.frame per GVT unit).
func_load_gvt_data <- function(dates_blueprint,
                               dem_ras,
                               param) {
  
  days_n          <- length(dates_blueprint)
  gvt_n           <- param$gvt_n
  
  # Generate empty data frame to preallocate the list with the data.
  loc_df_empty <- data.frame(day_id  = 1:days_n,
                             date    = dates_blueprint,
                             type    = "measured", # Options (set later): "measured", "na_inner" (inner NAs) and "na_outer" (leading/trailing NAs).
                             x_utm   = NA_real_,
                             y_utm   = NA_real_,
                             z       = NA_real_,
                             x_sigma = NA_real_,
                             y_sigma = NA_real_,
                             z_sigma = NA_real_,
                             z_dem   = NA_real_,
                             z_corr1 = NA_real_,  # Altitude corrected for downslope flow using the DEM - 1st version: by sampling the DEM at increasing distances from the location on day 1.
                             z_corr2 = NA_real_,  # Same as previous one, but 2nd version: by sampling the DEM always close to the initial location of day 1 (since the glacier surface is also traveling downslope).
                             xm      = NA_real_,  # ECEF values: XYZ, their sigmas, their correlations.
                             ym      = NA_real_,
                             zm      = NA_real_,
                             xs      = NA_real_,
                             ys      = NA_real_,
                             zs      = NA_real_,
                             corxy   = NA_real_,
                             corxz   = NA_real_,
                             coryz   = NA_real_)
  
  
  #### Prepare empty data structures ----------------------------------------------------------------
  # list of location data frames (one per GVT unit),
  # matrix with indices of each day of dates_blueprint within each unit's time series (with NA on the days where the unit has no data).
  # integer vector of the id of the first measurement for each unit.
  # integer vector of the id of the last measurement for each unit.
  loc_df_list    <- list()
  dates_id_match <- matrix(data = NA_integer_,
                           ncol = gvt_n,
                           nrow = days_n)
  id_first_meas <- rep(NA_integer_, gvt_n)
  id_last_meas  <- rep(NA_integer_, gvt_n)
  
  #### Loop on the GVT units ------------------------------------------------------------------------
  # This also interpolates position on missing days
  # and computes altitude corrected for downslope flow.
  for (gvt_id in 1:gvt_n) {
    
    cat("\n=== Unit", gvt_id, "===\n")
    
    # Initialize empty data frames for the current GVT unit.
    loc_df_list[[gvt_id]]  <- loc_df_empty
    
    # Find out which days are available for the current unit,
    # sort them and match them to the full days time series.
    target_dir <- paste0("../static/", gvt_id, "/GVT_", gvt_id, "_2022_07-2024_07_static/")
    ld <- list.dirs(target_dir, full.names = FALSE, recursive = FALSE)
    
    dates_found <- NULL
    ld_n <- length(ld)
    for (d_id in 1:ld_n) {
      
      cat("\rRetrieving actual date:", d_id, "/", ld_n)
      sumfile_cur <- list.files(file.path(target_dir, ld[d_id]), pattern = "\\.sum$")
      dat_raw <- readLines(file.path(target_dir, ld[d_id], sumfile_cur))
      
      
      # Extract date of current folder.
      # We don't trust file names, because they have a duplication on Feb 29
      # (they are off by one before 2024/02/29, and correct afterwards).
      day_raw1 <- grep("BEG", dat_raw, value = TRUE)
      if (length(day_raw1) != 1) {
        stop("Problem finding the line of the start of logging (BEG), please check SUM file.")
      }
      day_raw2 <- regmatches(day_raw1,
                             regexec("BEG *([0-9]{4}-[0-9]{2}-[0-9]{2})",
                                     day_raw1))[[1]][2]
      if (length(day_raw2) != 1) {
        stop("Problem extracting the date from the line of the start of logging (BEG), please check SUM file.")
      }
      
      dates_found <- append(dates_found, base::as.Date(day_raw2, format = "%Y-%m-%d"))
      
    }
    
    # Sort found dates (only needed in case the directory naming went really wrong!)
    # Possibly useful on 29 Feb.
    cat("\n")
    dates_sorted_l <- sort.int(as.integer(dates_found), index.return = TRUE) # In case folders have some strange prefix and their names are not sorted.
    dates_sorted <- dates_found[dates_sorted_l$ix]
    ld_sorted <- ld[dates_sorted_l$ix] # The list of daily data directories, sorted by ascending actual measurement date, regardless of their name.
    
    # Find correspondences to insert data in the empy data structures.
    dates_id_match[,gvt_id]   <- match(dates_blueprint, dates_sorted)
    ids_not_measured          <- which(is.na(dates_id_match[,gvt_id]))
    loc_df_list[[gvt_id]]$type[ids_not_measured] <- "na_inner" # This is corrected a few lines below with a "na_outer" category for the leading/trailing NAs.
    
    # Find which data are available.
    ids_measured <- which(loc_df_list[[gvt_id]]$type == "measured")
    id_first_meas[gvt_id] <- ids_measured[1]
    id_last_meas[gvt_id]  <- ids_measured[length(ids_measured)]
    
    ids_na_outer <- which((ids_not_measured < id_first_meas[gvt_id]) | (ids_not_measured > id_last_meas[gvt_id]))
    if (length(ids_na_outer) > 0) {
      loc_df_list[[gvt_id]]$type[ids_not_measured[ids_na_outer]] <- "na_outer"
    }
    
    
    #### . Load data (loop on the days of year for the current unit) --------------------------------
    # Load the data into the data frame.
    for (day_id in 1:days_n) {
      
      cat("\r", day_id, "/", days_n, paste0("(", dates_blueprint[day_id], ")"))
      
      if (loc_df_list[[gvt_id]]$type[day_id] == "measured") {
        
        dir_cur     <- file.path(target_dir, ld_sorted[dates_id_match[day_id,gvt_id]]) # We use the indices of matched (sorted) dates to select the directories, since we have sorted them by the same criterion (ascending date).
        
        
        sumfile_cur <- list.files(dir_cur, pattern = "\\.sum$")
        pos_cur     <- func_extract_static_pos(file.path(dir_cur, sumfile_cur)) # Extract all data from .sum file.
        loc_df_list[[gvt_id]][day_id, c(7:9, 13:21)]   <- pos_cur # NOTE: z_sigma in loc_df_list is called hgt_sigma while loading, it is the sigma of altitude (not of ECEF z).
        
        
      } else {
        cat("\nUnit", paste0(gvt_id, ": day"), day_id, paste0("(", dates_blueprint[day_id], ")"), "was not measured!\n")
      }
      
      # End for day_id in 1:days_n
    }
    cat("\n")
    
    
    # Project ECEF to UTM.
    utm <- sf_project(from = "EPSG:9378",
                      to   = "EPSG:32642",
                      pts  = loc_df_list[[gvt_id]][ids_measured, c("xm", "ym", "zm")])
    loc_df_list[[gvt_id]][ids_measured, c("x_utm", "y_utm", "z")] <- utm
    
    
    
    
    #### . Compute altitude corrected for downslope flow --------------------------------------------
    ## 1st version: compute DEM altitude at all the XY locations,
    # subtract the (negative) cumulative change from measured height.
    # I.e., consider the glacier slope as constant in time as the GVT
    # unit travels along the glacier surface.
    loc_df_list[[gvt_id]]$z_dem <- terra::extract(dem_ras,
                                                  loc_df_list[[gvt_id]][,c("x_utm", "y_utm")],
                                                  method = "bilinear",
                                                  ID = FALSE)[,1]
    
    # We linearly interpolate the z_dem, since vertical corrections are expressed as cumsum().
    # Anyway the only points which are plotted are the ones which do have an altitude measurement,
    # thus no interpolated value is actually used (when some days are skipped, only the total
    # correction is applied, sum of the (linearly split/interpolated) daily corrections).
    loc_df_list[[gvt_id]]$z_dem <- na.approx(loc_df_list[[gvt_id]]$z_dem, na.rm = F)
    
    # Here we compute the altitude difference (on the DEM) between each pair of consecutive points.
    dz1 <- diff(loc_df_list[[gvt_id]]$z_dem)
    
    # This filters out instances where DEM height jumps by more than 0.1 m following the daily XY movement.
    # They correspond to days when we straightened or relocated the tripods (especially unit #2).
    dz1[which(abs(dz1) > param$dem_dz_thresh)] <- NA_real_
    
    # We use na.fill() to replace replaces leading NAs with zeros (so that the later cumsum() starts
    # at zero on the first valid day).
    # The cumsum() of the altitude difference is the correction offset for our measured Z values.
    z_corr_offset1 <- cumsum(c(0, na.fill(na.approx(dz1, na.rm = F), list(0, NA, NA))))
    loc_df_list[[gvt_id]]$z_corr1 <- loc_df_list[[gvt_id]]$z - z_corr_offset1
    
    
    ## 2nd version of corrected altitude - by always relocating to the
    # initial point and moving away from it by each daily displacement
    # (i.e., assuming local slope around the initial point is preserved).
    # We linearly interpolate the xy offsets (i.e., assume constant XY velocity
    # between points further apart than 1 day), because in this version we are
    # relocating every day to the initial point, in order to use the local slope,
    # thus we must have an XY position for every day (otherwise we would be using
    # an inconsistent choice of surface slope every time that some XY data are missing).
    xy_offsets <- data.frame(x = c(0, na.fill(diff(na.approx(loc_df_list[[gvt_id]]["x_utm"][,1], na.rm = F)), list(0, NA, NA))),
                             y = c(0, na.fill(diff(na.approx(loc_df_list[[gvt_id]]["y_utm"][,1], na.rm = F)), list(0, NA, NA))))
    xy_coords_extract <- data.frame(x = xy_offsets$x + loc_df_list[[gvt_id]][id_first_meas[gvt_id], "x_utm"],
                                    y = xy_offsets$y + loc_df_list[[gvt_id]][id_first_meas[gvt_id], "y_utm"])
    z_dem_with_replacement <- terra::extract(dem_ras,
                                             xy_coords_extract,
                                             method = "bilinear",
                                             ID = FALSE)[,1]
    
    # As with dz1, we filter out big jumps.
    dz2 <- z_dem_with_replacement - z_dem_with_replacement[1]
    dz2[which(abs(dz2) > param$dem_dz_thresh)] <- NA_real_
    z_corr_offset2 <- cumsum(na.approx(dz2, na.rm = F))
    loc_df_list[[gvt_id]]$z_corr2 <- loc_df_list[[gvt_id]]$z - z_corr_offset2
    
  } # End for gvt_id in 1:gvt_n 
  
  df_id_firstlast_meas <- data.frame(id_first_meas = id_first_meas,
                                     id_last_meas = id_last_meas)
  
  loc_all_list <- list(loc_df_list          = loc_df_list,
                       df_id_firstlast_meas = df_id_firstlast_meas)
  
  return(loc_all_list)
  
}
