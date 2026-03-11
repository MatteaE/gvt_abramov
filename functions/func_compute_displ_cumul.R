# This function computes cumulative displacement from daily velocities.
func_compute_displ_cumul <- function(loc_df_list,
                                     velocities_df_list,
                                     param) {
  
  for (gvt_id in 1:param$gvt_n) {
   
    loc_df_list[[gvt_id]]$displ_cumul <- NA_real_ 
    vxy_noNA <- velocities_df_list[[gvt_id]]$vxy
    vxy_noNA[which(is.na(vxy_noNA))] <- 0
    loc_df_list[[gvt_id]]$displ_cumul <- c(0.0, cumsum(vxy_noNA))
    
  }
  
  return(loc_df_list)
  
}
