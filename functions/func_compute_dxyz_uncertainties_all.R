# This function computes the 95 % confidence intervals of XY and Z displacements
# for all points in loc_df.
# loc_df is expected to have (among others) the following columns: day_id, xm, ym, zm, xs, yz, zs, corxy, corxz, coryz.
# <xyz>m   are the EPSG:9378 (ECEF XYZ) coordinates of each point
# <xyz>s   are their 95 % sigmas
# cor<xyz> are their correlations.
# The columns of loc_df can have NAs (leading, trailing, internal):
# it is up to the calling code (within func_compute_daily_velocities())
# to convert confidence intervals of displacements (possibly multi-day ones)
# into intervals of velocities.
# The function works by generating an ensemble of random points with the specified
# XYZ sigmas and correlations, then analyzing the distribution of the
# corresponding displacements.
# The function saves time by not generating the ensemble of each point
# twice (rather, the ensemble is recycled in the calculation
# of the two displacement ensembles where the point appears).
# NOTE: we also pass vel_df because we also compute the along/across track 95 % intervals,
#       and we need the reference direction (ex_ref_along and ey_ref_along) for that.
#       The code expects that loc_df and vel_df cover the same days.
#       loc_df has one extra row, because it has the days (vel_df has the intervals).
func_compute_dxyz_uncertainties_all <- function(loc_df,
                                                vel_df,
                                                param) {
  
  # Find which indices of point locations are valid,
  # we will compute one ensemble for each point.
  ids_valid <- which(!is.na(loc_df$xm))
  valid_n   <- length(ids_valid)
  
  
  # Extract velocity df matching the number of valid-location days,
  # so that we can multiply the ex_ref_along and ey_ref_along with the same index.
  # We use date_from (and not date_to) because later in the calculation of dxy_along
  # we also use id_id_from.
  # So like this we match the dxyz intervals with the respective velocities.
  vel_sel_df <- vel_df[which(vel_df$date_from %in% loc_df$date[ids_valid]),]
  
  
  # We will fill this df, which includes only valid days.
  # day_from_id and day_to_id are mostly useless.
  df_displ_uncertainties <- data.frame(
    day_from_id  = 1:(valid_n-1),
    day_to_id    = 2:valid_n,
    dx_lower       = NA_real_,
    dx_upper       = NA_real_,
    dy_lower       = NA_real_,
    dy_upper       = NA_real_,
    dz_lower       = NA_real_,
    dz_upper       = NA_real_,
    dxy_along_lower  = NA_real_,
    dxy_along_upper  = NA_real_,
    dxy_across_lower = NA_real_,
    dxy_across_upper = NA_real_
    )
  
  
  # Prepare input matrices from df, more readable.
  xyz_m   <- as.matrix(loc_df[ids_valid, c("xm", "ym", "zm")])
  xyz_s   <- as.matrix(loc_df[ids_valid, c("xs", "ys", "zs")])
  xyz_cor <- as.matrix(loc_df[ids_valid, c("corxy", "corxz", "coryz")])
  
  
  # Generate ensemble for the first point, outside the loop.
  # The index 1 here means "first *valid* location".
  xyz_sim1_32642 <- func_generate_points_32642(xyz_m[1,],
                                               xyz_s[1,],
                                               xyz_cor[1,],
                                               param$montecarlo_points_n)
  
  
  # Loop generating only one ensemble for each iteration.
  # id_id_from and id_id_to go from 1 to the number of valid days.
  for (id_id_from in 1:(valid_n-1)) {
    
    id_id_to <- id_id_from + 1
    
    cat("\rMontecarlo velocity uncertainty of day", ids_valid[id_id_from], "to", ids_valid[id_id_to])
    
    # Generate second point of the pair.
    xyz_sim2_32642 <- func_generate_points_32642(xyz_m[id_id_to,],
                                                 xyz_s[id_id_to,],
                                                 xyz_cor[id_id_to,],
                                                 param$montecarlo_points_n)
    
    # Compute ensemble of displacements and 95 % confidence
    # intervals (i.e., 2.5 % and 97.5 % quantiles).
    dx <- xyz_sim2_32642[,1] - xyz_sim1_32642[,1]
    dy <- xyz_sim2_32642[,2] - xyz_sim1_32642[,2]
    dz <- xyz_sim2_32642[,3] - xyz_sim1_32642[,3]
    
    dxy_along <- cbind(dx, dy) %*% rbind(vel_sel_df$ex_ref_along[id_id_from], vel_sel_df$ey_ref_along[id_id_from])
    dxy_across <- cbind(dx, dy) %*% rbind(-vel_sel_df$ey_ref_along[id_id_from], vel_sel_df$ex_ref_along[id_id_from])
    
    
    dx_q <- quantile(dx, c(0.025, 0.975), names = FALSE)
    dy_q <- quantile(dy, c(0.025, 0.975), names = FALSE)
    dz_q <- quantile(dz, c(0.025, 0.975), names = FALSE)
    
    dxy_along_q  <- quantile(dxy_along, c(0.025, 0.975), names = FALSE)
    dxy_across_q <- quantile(dxy_across, c(0.025, 0.975), names = FALSE)
    
    
    df_displ_uncertainties$dx_lower[id_id_from]          <- dx_q[1]
    df_displ_uncertainties$dx_upper[id_id_from]          <- dx_q[2]
    
    df_displ_uncertainties$dy_lower[id_id_from]          <- dy_q[1]
    df_displ_uncertainties$dy_upper[id_id_from]          <- dy_q[2]
    
    df_displ_uncertainties$dz_lower[id_id_from]          <- dz_q[1]
    df_displ_uncertainties$dz_upper[id_id_from]          <- dz_q[2]
    
    df_displ_uncertainties$dxy_along_lower[id_id_from]   <- dxy_along_q[1]
    df_displ_uncertainties$dxy_along_upper[id_id_from]   <- dxy_along_q[2]
    
    df_displ_uncertainties$dxy_across_lower[id_id_from]  <- dxy_across_q[1]
    df_displ_uncertainties$dxy_across_upper[id_id_from]  <- dxy_across_q[2]
    
    
    # Prepare next iteration.
    xyz_sim1_32642 <- xyz_sim2_32642
    
  }
  
  cat("\n")
  return(df_displ_uncertainties)
  
}


# This function generates the required number of ECEF XYZ points
# with the given statistical characteristics, then reprojects
# them to EPSG:32642.
func_generate_points_32642 <- function(xyz, sigmas95, corr,
                                       montecarlo_points_n) {
  
  # CSRS-PPP reports 95 % confidence, we generate
  # distributions using 1 sigma --> division by 2.
  sigmas68 <- sigmas95 / 2
  
  corxy <- corr[1]
  corxz <- corr[2]
  coryz <- corr[3]
  
  # Generate montecarlo_points_n points with normal distribution
  # and given mean, sigma and XYZ correlations.
  xyz_sim <- rnorm_multi(n = montecarlo_points_n,
                         mu = xyz,
                         sd = sigmas68,
                         r = c(1, corxy, corxz, 
                               corxy, 1, coryz, 
                               corxz, coryz, 1),
                         varnames = c("x","y","z"),
                         empirical = FALSE,
                         as.matrix = TRUE)
  
  return(sf_project(from = "EPSG:9378",
                    to   = "EPSG:32642",
                    pts  = xyz_sim))
}
