library(dplyr)
library(tidyr)

pivot_data_by_years_and_months <- function(df_orders) {
  df_processed <- df_orders %>%
    mutate(
      date_obj = as.Date(date),
      Year = format(date_obj, "%Y"),
      Month = format(date_obj, "%b")
    )

  full_month_order <- c("Jan", "Feb", "Mar", "Apr", "May", "Jun", 
                        "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")
  
  present_months <- full_month_order[full_month_order %in% unique(df_processed$Month)]

  df_agg <- df_processed %>%
    group_by(Year, Month) %>%
    summarise(revenue = sum(revenue), .groups = 'drop')

  df_pivot <- df_agg %>%
    mutate(Month = factor(Month, levels = present_months)) %>% 
    pivot_wider(names_from = Month, values_from = revenue, values_fill = 0) %>%
    select(Year, all_of(present_months)) %>%
    arrange(Year)

  df_mean <- df_pivot %>%
    summarise(across(-Year, mean)) %>%
    mutate(Year = "Mean")

  result <- bind_rows(df_pivot, df_mean) %>%
    mutate(across(-Year, ~ as.integer(round(.))))

  return(result)
}
