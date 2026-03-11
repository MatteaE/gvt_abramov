# This function simply extracts the change in a variable
# (e.g. altitude) between given dates,
# for all gvt_n units.

func_extract_var_diff_at_dates <- function(loc_all_list,
                                           day1_id,
                                           day2_id,
                                           var_name) {
  
  var_ts_l <- lapply(loc_all_list$loc_df_list, `[[`, var_name)
  var_day1 <- sapply(var_ts_l, `[`, day1_id)
  var_day2 <- sapply(var_ts_l, `[`, day2_id)
  var_diff <- var_day2 - var_day1
  
  return(var_diff)
  
}
