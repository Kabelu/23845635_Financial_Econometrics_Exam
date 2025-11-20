analyze_tail_risk <- function(data, group_col, return_col,
                              title_text = "The Shape of Risk: Higher Moments & Pain",
                              subtitle_text = "Comparing Skewness (Crash Risk), Kurtosis (Fat Tails), and Pain Index") {

    # 1. Calculate Skewness and Kurtosis
    tail_risk_stats <- data %>%
        group_by({{group_col}}) %>%
        summarise(
            Skewness = skewness({{return_col}}),
            Kurtosis = kurtosis({{return_col}}),
            .groups = "drop"
        ) %>%
        pivot_longer(cols = -{{group_col}}, names_to = "Metric", values_to = "Value")

    # 2. Visualization
    tail_risk_stats %>%
        ggplot(aes(x = {{group_col}}, y = Value, fill = {{group_col}})) +

        geom_bar(stat = "identity", color = "black", alpha = 0.8) +

        facet_wrap(~Metric, scales = "free_y") +

        labs(title = title_text,
             subtitle = subtitle_text,
             y = "Value", x = "") +

        theme_fmx()
}