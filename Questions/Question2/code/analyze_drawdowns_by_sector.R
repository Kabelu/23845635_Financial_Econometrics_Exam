analyze_drawdowns_by_sector <- function(data, ticker_col, group_col, sector_col, year_col, return_col,
                                        title_text = "Peak-to-Trough Movements (Max Drawdown)",
                                        subtitle_text = "Comparison across Sectors and Size Groups over the last decade") {

    # 1. Calculation: Peak to Trough variations in a year
    drawdown_stats <- data %>%
        group_by({{ticker_col}}, {{group_col}}, {{sector_col}}, {{year_col}}) %>%
        summarise(Max_Drawdown = PerformanceAnalytics::maxDrawdown({{return_col}}),
                  .groups = "drop")

    # 2. Visualization: Drawdowns by Sector and Size over time
    drawdown_stats %>% ggplot(aes(x = {{year_col}}, y = Max_Drawdown, fill = {{group_col}})) +

        geom_boxplot(outlier.shape = NA) + # Hide outliers to keep chart clean

        # using vars() is the robust way to facet with dynamic column inputs
        facet_wrap(vars({{sector_col}}), scales = "free_y") +

        labs(title = title_text,
             subtitle = subtitle_text,
             y = "Maximum Drawdown (Depth of Fall)", x = "") +

        theme_fmx() +
        theme(axis.text.x = element_text(angle = 90, hjust = 1)) +

        scale_y_continuous(labels = scales::percent) +
        scale_fill_brewer(palette = "Set2")
}