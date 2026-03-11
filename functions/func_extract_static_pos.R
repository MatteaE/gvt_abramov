# This function extracts XYZ information from a static PPP solution file.
# Output: c(lon_sigma, lat_sigma, hgt_sigma,
#           ecef_x, ecef_y, ecef_z,
#           ecef_lon_sigma, ecef_lat_sigma, ecef_z_sigma,
#           ecef_xy_corr, ecef_xz_corr, ecef_yz_corr)
# NOTE: we don't do reprojection to UTM here, as it is
#       expensive - we do it vectorized, outside the loop.
func_extract_static_pos <- function(filepath) {
  
  dat_raw <- readLines(filepath)
  
  
  # Extract XYZ coordinates, their sigmas and their correlations.
  x_raw1 <- grep("POS   X", dat_raw, value = TRUE)
  if (length(x_raw1) != 1) {
    stop("Problem finding the line of the X coordinate, please check file.")
  }
  x_raw2 <- regmatches(x_raw1,
                       regexec("POS *X *[A-Za-z]{3}[0-9]{2} *[0-9]{2}\\:[0-9]{3}\\:[0-9]{5} *[0-9]{7}\\.[0-9]* *([0-9]{7}\\.[0-9]*) *-?[0-9]+\\.[0-9]+ *([0-9]+\\.[0-9]*)",
                               x_raw1))[[1]]
  if (length(x_raw2) != 3) {
    stop("Problem extracting the X coordinate and/or its sigma from the POS X line, please check it.")
  }
  x <- as.numeric(x_raw2[2])
  x_sigma <- as.numeric(x_raw2[3])
  
  y_raw1 <- grep("POS   Y", dat_raw, value = TRUE)
  if (length(y_raw1) != 1) {
    stop("Problem finding the line of the Y coordinate, please check file.")
  }
  y_raw2 <- regmatches(y_raw1,
                       regexec("POS *Y *[A-Za-z]{3}[0-9]{2} *[0-9]{2}\\:[0-9]{3}\\:[0-9]{5} *[0-9]{7}\\.[0-9]* *([0-9]{7}\\.[0-9]*) *-?[0-9]+\\.[0-9]+ *([0-9]+\\.[0-9]*) *(-?0{1}\\.[0-9]*)",
                               y_raw1))[[1]]
  if (length(y_raw2) != 4) {
    stop("Problem extracting the Y coordinate and/or its sigma and/or the XY correlation from the POS Y line, please check it.")
  }
  y <- as.numeric(y_raw2[2])
  y_sigma <- as.numeric(y_raw2[3])
  corxy <- as.numeric(y_raw2[4])
  
  z_raw1 <- grep("POS   Z", dat_raw, value = TRUE)
  if (length(z_raw1) != 1) {
    stop("Problem finding the line of the Z coordinate, please check file.")
  }
  z_raw2 <- regmatches(z_raw1,
                       regexec("POS *Z *[A-Za-z]{3}[0-9]{2} *[0-9]{2}\\:[0-9]{3}\\:[0-9]{5} *[0-9]{7}\\.[0-9]* *([0-9]{7}\\.[0-9]*) *-?[0-9]+\\.[0-9]+ *([0-9]+\\.[0-9]*) *(-?0{1}\\.[0-9]*) *(-?0{1}\\.[0-9]*)",
                               z_raw1))[[1]]
  if (length(z_raw2) != 5) {
    stop("Problem extracting the Z coordinate and/or its sigma and/or the XZ or YZ correlations from the POS Z line, please check it.")
  }
  z <- as.numeric(z_raw2[2])
  z_sigma <- as.numeric(z_raw2[3])
  corxz <- as.numeric(z_raw2[4])
  coryz <- as.numeric(z_raw2[5])
  # End extraction of XYZ coordinates.
  
  
  # Extract altitude and uncertainty.
  hgt_raw1 <- grep("HGT", dat_raw, value = TRUE)
  if (length(hgt_raw1) != 1) {
    stop("Problem finding the line of the computed height, please check file.")
  }
  hgt_raw2 <- regmatches(hgt_raw1,
                         regexec("POS *HGT *[A-Za-z]{3}[0-9]{2} *[0-9]{2}\\:[0-9]{3}\\:[0-9]{5} *[0-9]{4}\\.[0-9]* *([0-9]{4}\\.[0-9]*) *-?[0-9]{1,3}\\.[0-9]* *([0-9]{1,3}\\.[0-9]*)",
                                 hgt_raw1))[[1]]
  if (length(hgt_raw2) != 3) {
    stop("Problem extracting the height (and/or its sigma) from the HGT line, please check it.")
  }
  hgt_sigma <- as.numeric(hgt_raw2[3])
  
  
  # Extract longitudinal 95 % uncertainty.
  lon_sigma_raw1 <- grep("POS *LON", dat_raw, value = TRUE)
  if (length(lon_sigma_raw1) != 1) {
    stop("Problem finding the line of the longitudinal uncertainty (POS LON), please check file.")
  }
  lon_sigma_raw2 <- regmatches(lon_sigma_raw1,
                             regexec("POS *LON *[A-Za-z]{3}[0-9]{2} *[0-9]{2}\\:[0-9]{3}\\:[0-9]{5} *(?:[0-9]{2} *[0-9]{2} *[0-9]{1,2}\\.[0-9]* *){2}-?[0-9]{1,3}\\.[0-9]* *([0-9]{1,3}\\.[0-9]*)",
                                     lon_sigma_raw1))[[1]]
  if (length(lon_sigma_raw2) != 2) {
    stop("Problem extracting the longitude sigma from the POS LON line, please check it.")
  }
  lon_sigma <- as.numeric(lon_sigma_raw2[2])
  
  
  # Extract latitudinal 95 % uncertainty.
  lat_sigma_raw1 <- grep("POS *LAT", dat_raw, value = TRUE)
  if (length(lat_sigma_raw1) != 1) {
    stop("Problem finding the line of the latitudinal uncertainty (POS LAT), please check file.")
  }
  lat_sigma_raw2 <- regmatches(lat_sigma_raw1,
                             regexec("POS *LAT *[A-Za-z]{3}[0-9]{2} *[0-9]{2}\\:[0-9]{3}\\:[0-9]{5} *(?:[0-9]{2} *[0-9]{2} *[0-9]{1,2}\\.[0-9]* *){2}-?[0-9]{1,3}\\.[0-9]* *([0-9]{1,3}\\.[0-9]*)",
                                     lat_sigma_raw1))[[1]]
  if (length(lat_sigma_raw2) != 2) {
    stop("Problem extracting the longitude sigma from the POS LAT line, please check it.")
  }
  lat_sigma <- as.numeric(lat_sigma_raw2[2])
  
  return(c(lon_sigma, lat_sigma, hgt_sigma,
           x, y, z,
           x_sigma, y_sigma, z_sigma,
           corxy, corxz, coryz))
  
}
