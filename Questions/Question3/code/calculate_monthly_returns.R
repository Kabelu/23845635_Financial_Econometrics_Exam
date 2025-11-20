calculate_monthly_returns <- function(data, date_col, ticker_col, return_col, sector_col, group_col) {

    data %>%
        mutate(YM = format({{date_col}}, "%Y-%m")) %>%

        group_by({{ticker_col}}, YM) %>%

        summarise(
            date = last({{date_col}}), # Use the last date of the month

            # Geometric linking of daily returns
            Monthly_Ret = prod(1 + {{return_col}}, na.rm = TRUE) - 1,

            # Using {{ }} to dynamically select the metadata columns to carry forward
            Sector = last({{sector_col}}),
            Group = last({{group_col}}),

            .groups = "drop"
        ) %>%

        arrange({{ticker_col}}, date) %>%
        filter(!is.na(Monthly_Ret) & Monthly_Ret != 0) # Filter valid data
}