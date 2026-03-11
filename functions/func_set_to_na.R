# This helper function sets to NA values in the specified columns and rows of a data.frame.
# We use it to declutter the outlier rejection code.
func_set_to_na <- function(df,
                           col_names,
                           row_indices) {
  
  for (col_name in col_names) {
    df[[col_name]][row_indices] <- NA_real_
  }
  
  return(df)
  
}
