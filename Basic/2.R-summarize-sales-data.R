create_sale_summary_report <- function(df_data) {
  library(dplyr)

  df_summarized <- df_data %>%
    group_by(Region, Representative) %>%
    summarise(Total_sales = sum(Total_sales), .groups = 'drop')

  df_result <- df_summarized %>%
    group_by(Region) %>%
    slice_max(order_by = Total_sales, n = 1) %>%
    ungroup()

  df_result <- df_result %>%
    select(Region, Representative, Total_sales)

  return(df_result)
}
