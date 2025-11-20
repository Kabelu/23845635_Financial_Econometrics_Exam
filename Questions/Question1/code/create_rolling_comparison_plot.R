create_rolling_comparison_plot <- function(active_mgr_data, fund_data, benchmark_data,
                                           active_col,
                                           title_text = "Comparative Rolling 3-year returns:",
                                           subtitle_text = "ABC Fund vs Mean Active Manager return",
                                           y_label = "3-year rolling return") {

    # 1. Calculate Average Active Manager Returns
    # We group by date and calculate the mean of the dynamic column
    Avg_AM_Roll <- active_mgr_data %>% group_by(date) %>%
        summarise(active_roll_mean = mean({{active_col}}))

    # 2. Combine Data for Plotting
    # We join the fund, average active, and benchmark data, then pivot to long format
    Main_Roll <- fund_data %>%
        left_join(Avg_AM_Roll, by = "date") %>% select(-Y) %>%
        left_join(benchmark_data, by = "date") %>% select(-Y) %>%
        pivot_longer(cols = -date, names_to = "Fund",
                     values_to = "Roll_Returns") %>%
        arrange(date)

    # 3. Create the Plot
    Main_Roll %>% ggplot() +
        geom_line(aes(x = date, y = Roll_Returns, col = Fund), linewidth = 1) +
        fmx_cols() +
        labs(title = title_text,
             subtitle = subtitle_text,
             x = "", y = y_label) + # Mapped your second label to 'y' for correctness

        theme(legend.position = "bottom",
              panel.grid.major = element_blank()
        ) +

        theme_fmx(title.size = ggpts(30), subtitle.size = ggpts(25),
                  caption.size = ggpts(25), CustomCaption = F)
}
