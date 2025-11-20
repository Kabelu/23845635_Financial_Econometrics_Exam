analyze_volatility_by_group <- function(data, ticker_col, group_col, year_col, return_col,
                                        title_text = "Volatility Distribution by Market Cap Size",
                                        subtitle_text = "Are smaller stocks more volatile? (Annualized SD)") {

    # 1. Calculate Annualized Volatility per Stock per Year
    vol_stats <- data %>%
        group_by({{ticker_col}}, {{group_col}}, {{year_col}}) %>%
        summarise(Annual_Vol = sd({{return_col}}) * sqrt(252), .groups = "drop")

    # 2. Visualization: Volatility Distribution by Size
    vol_stats %>% ggplot(aes(x = {{group_col}}, y = Annual_Vol, fill = {{group_col}})) +

        geom_boxplot(alpha = 0.7, outlier.colour = "red", outlier.size = 1) +

        labs(title = title_text,
             subtitle = subtitle_text,
             x = "", y = "Annualized Volatility",
             caption = "Red dots indicate outliers") +

        theme_fmx() +
        #scale_y_continuous(labels = scales::percent) +
        scale_fill_brewer(palette = "Blues")
}