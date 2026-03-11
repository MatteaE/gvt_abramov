# This interactive script does a preliminary analysis of the PPP output,
# checking for errors, inconsistencies and problems which may lead
# to the rejection of some days of position data.

target_p <- normalizePath("../static/")

gvt_n <- 4


#### 1st check: static vs kinematic processing ----------------------------------------------------
for (gvt_id in 1:gvt_n) {
  
  gvt_p <- file.path(target_p, gvt_id, list.files(file.path(target_p, gvt_id), pattern = "^GVT_"))
  gvt_lf <- list.dirs(path = gvt_p,
                      recursive = FALSE)
  
  gvt_days_n <- length(gvt_lf)
  
  gvt_days_wrong_mode <- character(0)
  dir_rejected_p <- file.path(target_p, gvt_id, "data_rejected", "kinematic")
  dir.create(dir_rejected_p, recursive = TRUE)
  
  for (gvt_day_id in 1:gvt_days_n) {
    
    gvt_day_str <- substr(basename(gvt_lf[gvt_day_id]), 11, 18)
    gvt_sum_p <- file.path(gvt_lf[gvt_day_id], list.files(gvt_lf[gvt_day_id], pattern = "\\.sum$"))
    
    if (length(gvt_sum_p) != 1) {
      stop("Problem finding the SUM file of day: ", basename(gvt_lf[gvt_day_id]))
    }
    
    gvt_sum_txt <- readLines(gvt_sum_p)
    gvt_sum_mode <- gvt_sum_txt[grep("MOD ", gvt_sum_txt)]
    
    if (length(gvt_sum_mode) == 0) {
      stop("Problem finding the processing mode within the SUM file of day: ", basename(gvt_lf[gvt_day_id]))
    }
    
    if (gvt_sum_mode != "MOD STATIC") {
      message("Found processing mode = ", gvt_sum_mode, " for day: ", basename(gvt_lf[gvt_day_id]))
      gvt_days_wrong_mode <- append(gvt_days_wrong_mode, gvt_day_str)
      
      # . Automatically move to rejected folder ----
      # file.rename(gvt_lf[gvt_day_id],
      #             file.path(dir_rejected_p, basename(gvt_lf[gvt_day_id])))
    }
    
  }
  
  if (length(gvt_days_wrong_mode) > 0) {
    message("** List of all days of GVT ", gvt_id, " with wrong processing mode:")
    cat(paste0(sort(gvt_days_wrong_mode), collapse = "\n"))
  }
}



#### 2nd check: threshold on location accuracy ----------------------------------------------------
sigma_thresholds <- c(0.1, 0.1, 0.4) # Thresholds for excluding days based on longitude, latitude and altitude sigmas [m].

for (gvt_id in 1:gvt_n) {
  
  cat("\n\n\n     =====     GVT", gvt_id, "    =====\n")
  
  gvt_p <- file.path(target_p, gvt_id, list.files(file.path(target_p, gvt_id), pattern = "^GVT_"))
  gvt_lf <- list.dirs(path = gvt_p,
                      recursive = FALSE)
  
  gvt_days_n <- length(gvt_lf)
  
  
  gvt_days_high_sigma <- character(0)
  dir_rejected_p <- file.path(target_p, gvt_id, "data_rejected", "sigma95_threshold")
  dir.create(dir_rejected_p)
  
  for (gvt_day_id in 1:gvt_days_n) {
    
    gvt_day_str <- substr(basename(gvt_lf[gvt_day_id]), 11, 18)
    gvt_sum_p <- file.path(gvt_lf[gvt_day_id], list.files(gvt_lf[gvt_day_id], pattern = "\\.sum$"))
    
    if (length(gvt_sum_p) != 1) {
      stop("Problem finding the SUM file of day: ", basename(gvt_lf[gvt_day_id]))
    }
    
    dat_raw <- readLines(gvt_sum_p)
    
    # Extract altitude 95 % uncertainty.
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
    
    sigmas <- c(lon_sigma, lat_sigma, hgt_sigma)
    
    
    if (any(sigmas > sigma_thresholds)) {
      message("Found high sigma = ", paste0(signif(sigmas, 2), collapse = " "), " for day: ", basename(gvt_lf[gvt_day_id]))
      gvt_days_high_sigma <- append(gvt_days_high_sigma, gvt_day_str)
      
      # . Automatically move to rejected folder ----
      # file.rename(gvt_lf[gvt_day_id],
      #             file.path(dir_rejected_p, basename(gvt_lf[gvt_day_id])))
    }
    
  }
  
  if (length(gvt_days_high_sigma) > 0) {
    message("\n** Found ", length(gvt_days_high_sigma), " days of GVT ", gvt_id, " with high sigma!\n")
    # message("** List of all ", length(gvt_days_high_sigma), " days of GVT ", gvt_id, " with high sigma:")
    # cat(paste0(sort(gvt_days_high_sigma), collapse = "\n"))
    # cat("\n")
  } else {
    cat("No days with high sigma. Great!\n")
  }
}
