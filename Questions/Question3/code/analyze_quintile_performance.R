analyze_quintile_performance <- function(data, date_col, signal_col, return_col,
                                         buckets = 5,
                                         title_text = "Momentum Quintile Performance (Log Scale)") {

    # 1. Group stocks into N portfolios based on rank
    quintile_perf <- data %>%
        group_by({{date_col}}) %>%

        # Dynamic ranking based on the signal column and number of buckets
        mutate(Quintile = ntile({{signal_col}}, buckets)) %>% # Highest bucket = Winners

        group_by({{date_col}}, Quintile) %>%
        summarise(Avg_Ret = mean({{return_col}}, na.rm = T), .groups = "drop") %>%

        arrange({{date_col}}) %>%
        group_by(Quintile) %>%

        # Calculate Cumulative Wealth Index
        mutate(Cum_Ret = cumprod(1 + Avg_Ret)) %>%
        ungroup() %>%
        mutate(Quintile = as.factor(Quintile))

    # 2. Plot Cumulative Performance
    quintile_perf %>%
        ggplot(aes(x = {{date_col}}, y = Cum_Ret, color = Quintile)) +

        geom_line(linewidth = 0.8) +

        scale_y_log10() + # Log scale helps visualize long-term compounding

        # Red-Yellow-Green palette is ideal for "Bad to Good" rankings
        scale_color_brewer(palette = "RdYlGn") +

        labs(title = title_text,
             subtitle = paste0("Bucket ", buckets, " (High) vs Bucket 1 (Low)"),
             y = "Cumulative Wealth Index") +

        theme_fmx()
}