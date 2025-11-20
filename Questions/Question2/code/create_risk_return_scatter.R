create_risk_return_scatter <- function(data, group_col, year_col, return_col,
                                       title_text = "Yearly Risk-Return Tradeoff by Size",
                                       subtitle_text = "Scatter of Annualized Return vs Volatility") {

    # 1. Calculate Risk and Return Metrics per Year
    risk_return_yearly <- data %>%
        group_by({{group_col}}, {{year_col}}) %>%
        summarise(
            Ann_Return = mean({{return_col}}, na.rm = TRUE) * 252,
            Ann_Vol = sd({{return_col}}, na.rm = TRUE) * sqrt(252),
            .groups = "drop"
        )

    # 2. Visualization
    risk_return_yearly %>%
        ggplot(aes(x = Ann_Vol, y = Ann_Return, color = {{group_col}})) +

        geom_point(size = 4, alpha = 0.8) +

        # Using {{ }} for the label to ensure the year column is selected correctly
        geom_text(aes(label = {{year_col}}), color = "black", size = 3,
                  vjust = -1.2, check_overlap = TRUE) +

        labs(title = title_text,
             subtitle = subtitle_text,
             x = "Annualized Volatility (Risk)",
             y = "Annualized Return") +

        theme_fmx() +
        scale_x_continuous(labels = scales::percent) +
        scale_y_continuous(labels = scales::percent) +

        # Add quadrants or reference lines for visual aid
        geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +

        # We calculate the mean volatility from the local summary table for the vertical line
        geom_vline(xintercept = mean(risk_return_yearly$Ann_Vol),
                   linetype = "dashed", color = "gray50")
}