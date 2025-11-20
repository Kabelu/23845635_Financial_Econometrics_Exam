analyze_information_coefficient <- function(data, date_col, signal_col, forward_ret_col,
                                            min_breadth = 20,
                                            smooth_window = 12,
                                            title_text = "Momentum Information Coefficient (Rolling 12M Avg)") {

    # 1. Calculation: Rank correlation between Signal(t) and Return(t+k)
    ic_ts <- data %>%
        group_by({{date_col}}) %>%

        # Ensure enough breadth (number of stocks) to calculate a valid correlation
        filter(sum(!is.na({{forward_ret_col}})) > min_breadth) %>%

        summarise(IC = cor({{signal_col}}, {{forward_ret_col}},
                           method = "spearman", use = "pairwise.complete.obs")) %>%

        # 2. Smoothing: Apply rolling mean to the raw IC
        mutate(Smooth_IC = zoo::rollapply(IC, width = smooth_window, FUN = mean, fill = NA, align = "right"))

    # 3. Plotting
    ic_ts %>%
        ggplot(aes(x = {{date_col}}, y = Smooth_IC)) +

        geom_line(color = "steelblue", linewidth = 1) +

        geom_hline(yintercept = 0, linetype = "dashed", color = "red") +

        labs(title = title_text,
             subtitle = paste0("Predictive power of Signal on Forward Returns (Smoothed ", smooth_window, " periods)"),
             y = "Rank Correlation (IC)", x = "") +

        theme_fmx()
}